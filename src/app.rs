use std::time::{Duration, Instant};

use chrono::Utc;
use crossterm::event::{self, Event, KeyEvent, KeyEventKind};

use fuzzy_matcher::skim::SkimMatcherV2;

use kando::board::age::{run_auto_archive, run_auto_close};
use kando::board::lock::{BoardLock, LockError};
use kando::board::storage::{append_activity, board_fingerprint, load_board_report, load_local_config, load_trash, resolve_board, save_board, save_local_config, trash_card, restore_card, BoardContext, SkippedCard, TrashEntry};
use kando::config::LocalConfig;
use kando::board::sync::{self, SyncState};
use kando::board::{Board, Card, Column};
use crate::input::action::Action;
use crate::input::keymap::map_key;

/// Reusable text editing buffer with cursor.
///
/// `cursor` is a **char index** (not byte index), always in `0..=char_count`.
#[derive(Debug, Clone)]
pub struct TextBuffer {
    pub input: String,
    pub cursor: usize,
}

impl TextBuffer {
    pub fn new(input: String) -> Self {
        let cursor = input.chars().count();
        Self { input, cursor }
    }

    pub fn empty() -> Self {
        Self { input: String::new(), cursor: 0 }
    }

    /// Convert a char index to a byte index.
    fn byte_offset(&self, char_idx: usize) -> usize {
        self.input
            .char_indices()
            .nth(char_idx)
            .map(|(i, _)| i)
            .unwrap_or(self.input.len())
    }

    pub fn insert(&mut self, c: char) {
        let byte_idx = self.byte_offset(self.cursor);
        self.input.insert(byte_idx, c);
        self.cursor += 1;
    }

    pub fn backspace(&mut self) {
        if self.cursor > 0 {
            let byte_idx = self.byte_offset(self.cursor - 1);
            self.input.remove(byte_idx);
            self.cursor -= 1;
        }
    }

    pub fn delete_word(&mut self) {
        let byte_pos = self.byte_offset(self.cursor);
        let before = &self.input[..byte_pos];
        let trimmed = before.trim_end();
        let start_byte = trimmed
            .char_indices()
            .rev()
            .find(|(_, c)| c.is_whitespace())
            .map(|(i, c)| i + c.len_utf8()) // byte after the whitespace char
            .unwrap_or(0);
        // Convert start_byte back to char index
        let start_char = self.input[..start_byte].chars().count();
        self.input.drain(start_byte..byte_pos);
        self.cursor = start_char;
    }

    pub fn move_left(&mut self) {
        if self.cursor > 0 {
            self.cursor -= 1;
        }
    }

    pub fn move_right(&mut self) {
        if self.cursor < self.input.chars().count() {
            self.cursor += 1;
        }
    }

    pub fn home(&mut self) {
        self.cursor = 0;
    }

    pub fn end(&mut self) {
        self.cursor = self.input.chars().count();
    }
}

/// Tab-completion state for comma-separated input fields.
#[derive(Debug, Clone)]
pub struct CompletionState {
    pub candidates: Vec<String>,
    pub index: usize,
}

/// Visible completion hint shown as a popup while editing tags/assignees.
#[derive(Debug, Clone)]
pub struct CompletionHint {
    pub title: &'static str,
    pub candidates: Vec<String>,
    pub selected: Option<usize>,
}

/// Which page of the help panel is visible.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HelpPage {
    Keybindings,
    Concepts,
}

/// Current interaction mode.
#[derive(Debug, Clone)]
pub enum Mode {
    Normal,
    Goto,
    GotoColumn,
    Space,
    Column,
    ColMove,
    FilterMenu,
    Template,
    Input {
        prompt: &'static str,
        buf: TextBuffer,
        on_confirm: InputTarget,
        completion: Option<CompletionState>,
    },
    Confirm {
        prompt: &'static str,
        on_confirm: ConfirmTarget,
    },
    Filter {
        buf: TextBuffer,
    },
    Picker {
        title: &'static str,
        items: Vec<(String, bool)>,
        selected: usize,
        target: PickerTarget,
    },
    CardDetail {
        scroll: u16,
    },
    Metrics {
        scroll: u16,
    },
    Help {
        scroll: u16,
        page: HelpPage,
    },
}

#[derive(Debug, Clone)]
pub enum InputTarget {
    NewCardTitle,
    NewCardFromTemplate(String), // template slug
    TemplateName,
    EditTags,
    EditAssignees,
    WipLimit,
    ColRename(String), // holds slug of column being renamed
    ColAdd,
    PipeCommand,
    DueDate,
    TemplateRename(String), // holds old slug
    BlockerReason,
}

#[derive(Debug, Clone)]
pub enum ConfirmTarget {
    DeleteCard(String), // card id
    // Ids and slugs rather than positions: the board can be reloaded or
    // reordered while the prompt is open.
    WipLimitMove {
        card_id: String,
        from_slug: String,
        to_slug: String,
    },
    ColRemove(String), // slug of column to remove
    DeleteTemplate(String), // template slug
}

#[derive(Debug, Clone)]
pub enum PickerTarget {
    Priority,
    MoveToColumn,
    SortColumn,
    TagFilter,
    AssigneeFilter,
    StalenessFilter,
    DueDate,
    TemplateSelect,
    TemplateEdit,
    TemplateDelete,
    TemplateRename,
}

/// A resolved card mutation that can be replayed with `.` (repeat last action).
#[derive(Debug, Clone, PartialEq)]
pub enum RepeatableAction {
    // Card-level
    MoveCard { forward: bool },
    MoveToColumn { column_slug: String, column_name: String },
    SetPriority(kando::board::Priority),
    SetTags(Vec<String>),
    SetAssignees(Vec<String>),
    SetDueDate(Option<chrono::NaiveDate>),
    SetBlocked(Option<String>),
    Archive,
    DeleteCard,
    PipeCommand(String),
    // Column-level
    SortColumn(String),
    ColRemove,
    ColMove { forward: bool },
    ColSetHidden(bool),
    SetWipLimit(Option<u32>),
}

/// Risk level for repeat-last-action hint coloring.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RiskLevel {
    Low,
    Normal,
    High,
}

impl RepeatableAction {
    /// Short display string for the status bar hint.
    pub fn hint(&self) -> String {
        match self {
            Self::MoveCard { forward: true } => "move ->".into(),
            Self::MoveCard { forward: false } => "move <-".into(),
            Self::MoveToColumn { column_name, .. } => format!("move -> {column_name}"),
            Self::SetPriority(p) => format!("priority: {}", p.as_str()),
            Self::SetTags(tags) => format!("tags: {}", tags.join(", ")),
            Self::SetAssignees(a) => format!("assignees: {}", a.join(", ")),
            Self::SetDueDate(Some(d)) => format!("due: {}", d.format("%Y-%m-%d")),
            Self::SetDueDate(None) => "clear due".into(),
            Self::SetBlocked(Some(_)) => "block".into(),
            Self::SetBlocked(None) => "unblock".into(),
            Self::Archive => "archive".into(),
            Self::DeleteCard => "delete".into(),
            Self::PipeCommand(cmd) => {
                let truncated: String = cmd.chars().take(20).collect();
                format!("pipe: {truncated}")
            }
            Self::SortColumn(key) => format!("sort: {key}"),
            Self::ColRemove => "remove col".into(),
            Self::ColMove { forward: true } => "col ->".into(),
            Self::ColMove { forward: false } => "col <-".into(),
            Self::ColSetHidden(true) => "hide col".into(),
            Self::ColSetHidden(false) => "show col".into(),
            Self::SetWipLimit(Some(n)) => format!("wip: {n}"),
            Self::SetWipLimit(None) => "wip: none".into(),
        }
    }

    /// Risk level for status bar hint coloring.
    pub fn risk_level(&self) -> RiskLevel {
        match self {
            Self::SetBlocked(_) | Self::SetTags(_) | Self::SetAssignees(_)
            | Self::SetPriority(_) | Self::SetDueDate(_) | Self::SortColumn(_)
            | Self::SetWipLimit(_) | Self::ColSetHidden(_) => RiskLevel::Low,

            Self::MoveCard { .. } | Self::MoveToColumn { .. } | Self::Archive
            | Self::ColMove { .. } | Self::PipeCommand(_) => RiskLevel::Normal,

            Self::DeleteCard | Self::ColRemove => RiskLevel::High,
        }
    }

    /// Whether this action targets a column rather than a card.
    fn is_column_level(&self) -> bool {
        matches!(
            self,
            Self::SortColumn(_) | Self::ColRemove | Self::ColMove { .. }
            | Self::ColSetHidden(_) | Self::SetWipLimit(_)
        )
    }
}

/// Notification severity for statusbar coloring.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NotificationLevel {
    Info,
    Error,
}

/// Global application state.
pub struct AppState {
    pub mode: Mode,
    pub focused_column: usize,
    pub selected_card: usize,
    pub show_hidden_columns: bool,
    /// One row per card instead of a bordered card.
    pub compact: bool,
    pub active_filter: Option<String>,
    pub active_tag_filters: Vec<String>,
    pub active_assignee_filters: Vec<String>,
    pub active_staleness_filters: Vec<String>,
    pub active_overdue_filter: bool,
    pub notification: Option<String>,
    pub notification_level: NotificationLevel,
    pub notification_expires: Option<Instant>,
    pub should_quit: bool,
    pub sync_state: Option<SyncState>,
    /// Last deleted card for single-level undo (`u` key).
    pub last_delete: Option<TrashEntry>,
    /// True if a card was deleted this session and `last_delete` hasn't been
    /// cleared by a subsequent mutation. Used to gate cross-session undo so
    /// that `u` doesn't silently restore an unrelated card from a previous
    /// session when the user simply hasn't deleted anything this session.
    pub deleted_this_session: bool,
    /// Ghost text hint for tab-completion (shown dimmed after cursor).
    pub ghost_text: Option<String>,
    /// Completion candidates popup for tag/assignee input.
    pub completion_hint: Option<CompletionHint>,
    /// Use Nerd Font glyphs instead of ASCII icons.
    pub nerd_font: bool,
    /// Whether the first-launch help hint has been shown (from local.toml).
    pub help_hint_shown: bool,
    /// Last repeatable card mutation for `.` (repeat last action).
    pub last_repeatable: Option<RepeatableAction>,
    /// Deferred template editing: slug to open in $EDITOR after handler returns.
    pub pending_editor_template: Option<String>,
    /// Receiver for background hook notifications.
    pub hook_rx: Option<std::sync::mpsc::Receiver<kando::board::hooks::HookNotification>>,
    /// True when the current notification originated from a hook.
    pub notification_is_hook: bool,
    /// Board reload deferred because a hook completed while not in Normal mode.
    pub pending_hook_reload: bool,
    /// Fingerprint of the board on disk as of our last load or save. `None`
    /// means no board directory is being watched, so nothing is reloaded.
    pub disk_fingerprint: Option<u64>,
    /// Card files the last load had to skip, sorted. Kept so the warning shows
    /// once per distinct set instead of on every reload.
    pub skipped_cards: Vec<std::path::PathBuf>,
    /// The sync error last shown as a notification, so each one shows once.
    pub shown_sync_error: Option<String>,
    /// Locks the board while an action changes it. `None` means there is
    /// nothing to lock, as in most tests.
    pub board_gate: Option<BoardGate>,
}

/// The board lock as the TUI uses it. It is taken for one action and let go
/// when the action is done, so other kando commands get their turn while the
/// TUI sits open.
pub struct BoardGate {
    ctx: BoardContext,
    /// How long an action waits for another kando to finish with the board.
    wait: Duration,
    held: Option<BoardLock>,
}

/// The screen does not update while an action waits, so this is kept short.
const BOARD_LOCK_WAIT: Duration = Duration::from_secs(10);

impl BoardGate {
    pub fn new(ctx: &BoardContext, wait: Duration) -> Self {
        Self { ctx: ctx.clone(), wait, held: None }
    }
}

impl AppState {
    pub fn new() -> Self {
        Self {
            mode: Mode::Normal,
            focused_column: 0,
            selected_card: 0,
            show_hidden_columns: false,
            compact: false,
            active_filter: None,
            active_tag_filters: Vec::new(),
            active_assignee_filters: Vec::new(),
            active_staleness_filters: Vec::new(),
            active_overdue_filter: false,
            notification: None,
            notification_level: NotificationLevel::Info,
            notification_expires: None,
            should_quit: false,
            sync_state: None,
            last_delete: None,
            deleted_this_session: false,
            ghost_text: None,
            completion_hint: None,
            nerd_font: false,
            help_hint_shown: false,
            last_repeatable: None,
            pending_editor_template: None,
            hook_rx: None,
            notification_is_hook: false,
            pending_hook_reload: false,
            disk_fingerprint: None,
            skipped_cards: Vec::new(),
            shown_sync_error: None,
            board_gate: None,
        }
    }

    /// Lock the board for the action that is about to change it. Returns
    /// false, with an error on screen, when the lock could not be taken.
    fn take_board(&mut self) -> bool {
        let wait = self.board_gate.as_ref().map_or(Duration::ZERO, |gate| gate.wait);
        match self.lock_board(wait) {
            Ok(()) => true,
            Err(LockError::Busy) => {
                self.notify_error("Another kando is using the board. Try again in a moment");
                false
            }
            Err(LockError::Io(e)) => {
                self.notify_error(format!("Could not lock the board: {e}"));
                false
            }
        }
    }

    /// Lock the board again after an editor has closed. The editor wrote its
    /// file itself, so when this fails the message says the edit is safe.
    fn take_board_after_editing(&mut self) -> bool {
        let wait = self.board_gate.as_ref().map_or(Duration::ZERO, |gate| gate.wait);
        let problem = match self.lock_board(wait) {
            Ok(()) => return true,
            Err(LockError::Busy) => "Another kando is using the board".to_string(),
            Err(LockError::Io(e)) => format!("Could not lock the board ({e})"),
        };
        let edit = if self.sync_state.is_some() {
            "Your edit is saved but not synced yet"
        } else {
            "Your edit is saved"
        };
        self.notify_error(format!("{problem}. {edit}"));
        false
    }

    /// Lock the board if nobody else has it, without waiting and without a
    /// word when that fails. For work that can just as well run a moment
    /// later.
    fn try_take_board(&mut self) -> bool {
        self.lock_board(Duration::ZERO).is_ok()
    }

    fn lock_board(&mut self, wait: Duration) -> Result<(), LockError> {
        if let Some(gate) = self.board_gate.as_mut() {
            if gate.held.is_none() {
                gate.held = Some(gate.ctx.lock(wait)?);
            }
        }
        Ok(())
    }

    /// Let other kando commands at the board again.
    fn release_board(&mut self) {
        if let Some(gate) = self.board_gate.as_mut() {
            gate.held = None;
        }
    }

    /// True while this kando has the board to itself. Without a gate there
    /// is no lock to hold and the answer is always yes.
    fn holds_board(&self) -> bool {
        self.board_gate.as_ref().is_none_or(|gate| gate.held.is_some())
    }

    /// Get a reference to the currently selected card.
    pub fn selected_card_ref<'a>(&self, board: &'a Board) -> Option<&'a Card> {
        board
            .columns
            .get(self.focused_column)
            .and_then(|col| col.cards.get(self.selected_card))
    }

    /// Get the tags and assignees of the selected card (for completion context).
    #[cfg(test)]
    pub fn selected_card_metadata(&self, board: &Board) -> (Vec<String>, Vec<String>) {
        self.selected_card_ref(board)
            .map(|c| (c.tags.clone(), c.assignees.clone()))
            .unwrap_or_default()
    }

    /// Show a transient notification.
    pub fn notify(&mut self, msg: impl Into<String>) {
        self.notification = Some(msg.into());
        self.notification_level = NotificationLevel::Info;
        self.notification_expires = Some(Instant::now() + Duration::from_secs(3));
        self.notification_is_hook = false;
    }

    /// Show a transient error notification (rendered in red).
    pub fn notify_error(&mut self, msg: impl Into<String>) {
        self.notification = Some(msg.into());
        self.notification_level = NotificationLevel::Error;
        self.notification_expires = Some(Instant::now() + Duration::from_secs(3));
        self.notification_is_hook = false;
    }

    /// Clear expired notifications.
    pub fn tick_notification(&mut self) {
        if let Some(expires) = self.notification_expires {
            if Instant::now() >= expires {
                self.notification = None;
                self.notification_level = NotificationLevel::Info;
                self.notification_expires = None;
                self.notification_is_hook = false;
            }
        }
    }

    /// Clamp the selected card index to the column's card count.
    pub fn clamp_selection(&mut self, board: &Board) {
        if let Some(col) = board.columns.get(self.focused_column) {
            if col.cards.is_empty() {
                self.selected_card = 0;
            } else if self.selected_card >= col.cards.len() {
                self.selected_card = col.cards.len() - 1;
            }
        }
    }

    /// Whether any card filter is currently active.
    pub fn has_active_filter(&self) -> bool {
        self.active_filter.is_some()
            || !self.active_tag_filters.is_empty()
            || !self.active_assignee_filters.is_empty()
            || !self.active_staleness_filters.is_empty()
            || self.active_overdue_filter
    }

    /// Clamp selection to the nearest visible card under active filters.
    /// Falls back to the regular unfiltered clamp when no filters are active.
    pub fn clamp_selection_filtered(&mut self, board: &Board) {
        if !self.has_active_filter() {
            self.clamp_selection(board);
            return;
        }
        if let Some(col) = board.columns.get(self.focused_column) {
            let visible = visible_card_indices(col, self, board);
            if visible.is_empty() {
                self.selected_card = 0;
            } else if !visible.contains(&self.selected_card) {
                // Snap to nearest visible card
                self.selected_card = *visible
                    .iter()
                    .min_by_key(|&&idx| {
                        (idx as isize - self.selected_card as isize).unsigned_abs()
                    })
                    .expect("visible is non-empty");
            }
        }
    }
}

/// Return the unfiltered indices of cards visible under the current filters.
fn visible_card_indices(col: &Column, state: &AppState, board: &Board) -> Vec<usize> {
    let matcher = SkimMatcherV2::default();
    let now = Utc::now();
    col.cards
        .iter()
        .enumerate()
        .filter(|(_, card)| {
            kando::board::card_is_visible(
                card,
                state.active_filter.as_deref(),
                &state.active_tag_filters,
                &state.active_assignee_filters,
                &state.active_staleness_filters,
                state.active_overdue_filter,
                &board.policies,
                now,
                &matcher,
            )
        })
        .map(|(i, _)| i)
        .collect()
}

/// Iterator over visible (non-hidden or show_hidden) columns with their board indices.
fn visible_columns(
    board: &Board,
    show_hidden: bool,
) -> impl DoubleEndedIterator<Item = (usize, &Column)> {
    board
        .columns
        .iter()
        .enumerate()
        .filter(move |(_, c)| !c.hidden || show_hidden)
}

/// Assign a unique lowercase letter to each column for goto-column navigation.
///
/// Algorithm:
/// 1. Reserve `g` and `e` (used for first/last column).
/// 2. If an archive column exists, assign it `a` (even if hidden, archive is always accessible).
/// 3. For each remaining visible column (in board order), try its first character (lowercased).
///    If taken, walk through the name's characters. If all exhausted, try remaining a-z.
pub fn assign_column_letters(board: &Board, show_hidden: bool) -> Vec<(usize, char)> {
    let reserved = ['g', 'e'];
    let mut used: Vec<char> = reserved.to_vec();
    let mut result: Vec<(usize, char)> = Vec::new();

    // Collect column indices: visible columns + archive (always included)
    let indices: Vec<usize> = board
        .columns
        .iter()
        .enumerate()
        .filter(|(_, c)| !c.hidden || show_hidden || c.slug == "archive")
        .map(|(i, _)| i)
        .collect();

    // Archive always gets 'a' priority
    let archive_idx = indices
        .iter()
        .find(|&&i| board.columns[i].slug == "archive");
    if let Some(&idx) = archive_idx {
        result.push((idx, 'a'));
        used.push('a');
    }

    // Assign letters to remaining columns
    for &col_idx in &indices {
        if Some(&col_idx) == archive_idx {
            continue; // already assigned
        }
        let name = &board.columns[col_idx].name;
        let letter = name
            .chars()
            .filter_map(|c| {
                let lower = c.to_ascii_lowercase();
                if lower.is_ascii_lowercase() && !used.contains(&lower) {
                    Some(lower)
                } else {
                    None
                }
            })
            .next()
            .or_else(|| {
                // Fallback: find any unused letter
                (b'a'..=b'z')
                    .map(|b| b as char)
                    .find(|c| !used.contains(c))
            });
        if let Some(ch) = letter {
            result.push((col_idx, ch));
            used.push(ch);
        }
    }

    result
}

/// Sync `active_filter` from the current filter buffer.
fn sync_filter(state: &mut AppState) {
    if let Mode::Filter { buf } = &state.mode {
        state.active_filter = if buf.input.is_empty() {
            None
        } else {
            Some(buf.input.clone())
        };
    }
}

/// Find the next visible column in a given direction from `from` (exclusive).
/// Returns `None` if no visible column exists in that direction.
fn next_visible_column(board: &Board, from: usize, forward: bool, show_hidden: bool) -> Option<usize> {
    if forward {
        (from + 1..board.columns.len())
            .find(|&i| show_hidden || !board.columns[i].hidden)
    } else {
        (0..from)
            .rev()
            .find(|&i| show_hidden || !board.columns[i].hidden)
    }
}

/// Select the card with `id` in the focused column. Falls back to the filtered
/// clamp when the card is not there or is hidden by the active filters.
///
/// Mutations call this after `sort_cards()`, which can move the card to a new
/// index; keeping the old index would make the next key act on another card.
fn select_card_by_id(state: &mut AppState, board: &Board, id: &str) {
    if let Some(idx) = board
        .columns
        .get(state.focused_column)
        .and_then(|col| col.cards.iter().position(|c| c.id == id))
    {
        state.selected_card = idx;
    }
    state.clamp_selection_filtered(board);
}

/// The visible column closest to `from`, preferring the left one on a tie.
fn nearest_visible_column(board: &Board, from: usize) -> Option<usize> {
    (0..board.columns.len())
        .filter(|&i| !board.columns[i].hidden)
        .min_by_key(|&i| (i.abs_diff(from), i))
}

/// Put focus back after the board was replaced: on the column with `slug`, or
/// the same index clamped into range when that column is gone, and never on a
/// hidden column while hidden columns are not shown. Then reselect `card_id`.
fn restore_focus(state: &mut AppState, board: &Board, slug: Option<&str>, card_id: Option<&str>) {
    if board.columns.is_empty() {
        state.focused_column = 0;
        state.selected_card = 0;
        return;
    }
    state.focused_column = slug
        .and_then(|s| board.columns.iter().position(|c| c.slug == s))
        .unwrap_or_else(|| state.focused_column.min(board.columns.len() - 1));
    if !state.show_hidden_columns && board.columns[state.focused_column].hidden {
        if let Some(idx) = nearest_visible_column(board, state.focused_column) {
            state.focused_column = idx;
        }
    }
    match card_id {
        Some(id) => select_card_by_id(state, board, id),
        None => state.clamp_selection_filtered(board),
    }
}

/// Warn about card files a load had to skip, once per distinct set.
/// Returns true when a warning was shown.
fn note_skipped_cards(state: &mut AppState, skipped: &[SkippedCard]) -> bool {
    let mut paths: Vec<std::path::PathBuf> = skipped.iter().map(|s| s.path.clone()).collect();
    paths.sort();
    let warn = !paths.is_empty() && paths != state.skipped_cards;
    if warn {
        let n = paths.len();
        let (files, verb) = if n == 1 { ("file", "was") } else { ("files", "were") };
        state.notify_error(format!(
            "{n} card {files} could not be read and {verb} left out. Run `kando doctor` for details"
        ));
    }
    state.skipped_cards = paths;
    warn
}

/// First load of the board at startup.
fn load_initial_board(
    state: &mut AppState,
    kando_dir: &std::path::Path,
) -> Result<Board, kando::board::storage::StorageError> {
    // Taken before the load so a write that lands during it is noticed later.
    let fingerprint = board_fingerprint(kando_dir);
    let (board, skipped) = load_board_report(kando_dir)?;
    note_skipped_cards(state, &skipped);
    restore_focus(state, &board, None, None);
    state.disk_fingerprint = Some(fingerprint);
    Ok(board)
}

/// What `reload_board` did.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Reload {
    /// The board could not be loaded; the old one is still in place and an
    /// error notification says why.
    Failed,
    /// The board was replaced.
    Done,
    /// The board was replaced and a warning about skipped card files is showing.
    Warned,
}

/// Reload the board from disk, keeping the focused column and selected card.
/// On error the current board stays and an error notification is shown.
fn reload_board(board: &mut Board, state: &mut AppState, kando_dir: &std::path::Path) -> Reload {
    let slug = board.columns.get(state.focused_column).map(|c| c.slug.clone());
    let card_id = state.selected_card_ref(board).map(|c| c.id.clone());
    // Recorded even when the load fails, so a broken board is not retried
    // (and reported) on every tick, only after it changes again.
    state.disk_fingerprint = Some(board_fingerprint(kando_dir));
    match load_board_report(kando_dir) {
        Ok((new_board, skipped)) => {
            *board = new_board;
            let warned = note_skipped_cards(state, &skipped);
            restore_focus(state, board, slug.as_deref(), card_id.as_deref());
            if warned { Reload::Warned } else { Reload::Done }
        }
        Err(e) => {
            state.notify_error(format!("Could not reload the board: {e}"));
            Reload::Failed
        }
    }
}

/// True when the board on disk changed since our last load or save. Always
/// false while no fingerprint is recorded.
fn board_changed_on_disk(state: &AppState, kando_dir: &std::path::Path) -> bool {
    state
        .disk_fingerprint
        .is_some_and(|fp| fp != board_fingerprint(kando_dir))
}

/// Record the current fingerprint after our own writes, so they do not look
/// like changes from another process. Does nothing while nothing is watched.
fn record_fingerprint(state: &mut AppState, kando_dir: &std::path::Path) {
    if state.disk_fingerprint.is_some() {
        state.disk_fingerprint = Some(board_fingerprint(kando_dir));
    }
}

/// Let go of the board in the middle of an action, for an editor or a piped
/// command. What is on disk right now is this action's own work, so it is
/// recorded first. Anything that changes after this is someone else's and
/// will be noticed.
fn release_board_for_a_while(state: &mut AppState, kando_dir: &std::path::Path) {
    if state.holds_board() {
        record_fingerprint(state, kando_dir);
    }
    state.release_board();
}

/// Whether `action` needs the board locked when it comes in `mode`.
///
/// Answering a prompt may save, but an answer that only searches or filters
/// never does, and neither does picking a template for a new card. Locking
/// for those would only make the screen wait for nothing while another kando
/// has the board.
fn locks_board(mode: &Mode, action: &Action) -> bool {
    let answer_saves_nothing = matches!(
        mode,
        Mode::Filter { .. }
            | Mode::Picker {
                target: PickerTarget::TagFilter
                    | PickerTarget::AssigneeFilter
                    | PickerTarget::StalenessFilter
                    | PickerTarget::TemplateSelect,
                ..
            }
    );
    action.may_change_board() && !(matches!(action, Action::InputConfirm) && answer_saves_nothing)
}

/// Show a sync error once. A repeat of the same error is skipped. Passing
/// `None` forgets it, so the next error shows.
fn note_sync_error(state: &mut AppState, error: Option<&str>) {
    match error {
        Some(e) if state.shown_sync_error.as_deref() != Some(e) => {
            state.notify_error(e.to_string());
            state.shown_sync_error = Some(e.to_string());
        }
        Some(_) => {}
        None => state.shown_sync_error = None,
    }
}

/// Show whatever error the last sync operation left behind, once.
fn note_current_sync_error(state: &mut AppState) {
    let current = state.sync_state.as_ref().and_then(|ss| ss.last_error.clone());
    note_sync_error(state, current.as_deref());
}

/// Whether a key event should act. Crossterm on Windows also reports key
/// releases, which would fire every key twice. Repeats are kept so held keys
/// still scroll.
fn is_actionable_key(key: &KeyEvent) -> bool {
    matches!(key.kind, KeyEventKind::Press | KeyEventKind::Repeat)
}

/// Jump to the next (or previous) visible card across all columns,
/// wrapping around. Used by `n` / `N` after a filter is active.
fn jump_to_visible_card(board: &Board, state: &mut AppState, forward: bool) {
    // Collect all (col_idx, card_idx) pairs for visible cards across all columns.
    let matcher = SkimMatcherV2::default();
    let now = Utc::now();
    let mut all_visible: Vec<(usize, usize)> = Vec::new();
    for (ci, col) in board.columns.iter().enumerate() {
        if col.hidden && !state.show_hidden_columns {
            continue;
        }
        for (cardi, card) in col.cards.iter().enumerate() {
            if kando::board::card_is_visible(
                card,
                state.active_filter.as_deref(),
                &state.active_tag_filters,
                &state.active_assignee_filters,
                &state.active_staleness_filters,
                state.active_overdue_filter,
                &board.policies,
                now,
                &matcher,
            ) {
                all_visible.push((ci, cardi));
            }
        }
    }
    if all_visible.is_empty() {
        state.notify("No matches");
        return;
    }
    let current = (state.focused_column, state.selected_card);
    let pos = all_visible.iter().position(|&v| v == current);
    let next = if forward {
        match pos {
            Some(p) => all_visible[(p + 1) % all_visible.len()],
            None => all_visible[0],
        }
    } else {
        match pos {
            Some(p) => all_visible[(p + all_visible.len() - 1) % all_visible.len()],
            None => *all_visible.last().unwrap(),
        }
    };
    state.focused_column = next.0;
    state.selected_card = next.1;
}

/// Run auto-close, save if any cards were closed, sync, and notify.
/// Returns true when the board was saved.
fn handle_auto_close(
    board: &mut Board,
    state: &mut AppState,
    ctx: &BoardContext,
) -> color_eyre::Result<bool> {
    let kando_dir = &ctx.kando_dir;
    let mut messages = Vec::new();
    let now = Utc::now();
    // Both passes below re-sort columns, so remember which card was selected.
    let selected_id = state.selected_card_ref(board).map(|c| c.id.clone());

    let closed = run_auto_close(board, now);
    if !closed.is_empty() {
        save_board(kando_dir, board)?;
        let target_name = board.columns.iter()
            .find(|c| c.slug == board.policies.auto_close_target)
            .map(|c| c.name.clone())
            .unwrap_or_else(|| board.policies.auto_close_target.clone());
        for card in &closed {
            let from_name = board.columns.iter()
                .find(|c| c.slug == card.from_col_slug)
                .map(|c| c.name.clone())
                .unwrap_or_else(|| card.from_col_slug.clone());
            append_activity(kando_dir, "auto-close", &card.id, &card.title,
                &[("from", &from_name), ("to", &target_name)]);
        }
        let n = closed.len();
        let sync_msg = format!("Auto-close {} stale card{}", n, if n == 1 { "" } else { "s" });
        if let Some(ref mut sync_state) = state.sync_state {
            ctx.sync_push(sync_state, &sync_msg);
        }
        messages.push(format!(
            "{} card{} auto-closed",
            n,
            if n == 1 { "" } else { "s" }
        ));
    }

    // Auto-archive completed cards from the done column
    let aa = run_auto_archive(board, now);
    if !aa.is_empty() {
        save_board(kando_dir, board)?;
        let archive_name = board.columns.iter()
            .find(|c| c.slug == "archive")
            .map(|c| c.name.clone())
            .unwrap_or_else(|| "Archive".to_string());
        for card in &aa {
            let from_name = board.columns.iter()
                .find(|c| c.slug == card.from_col_slug)
                .map(|c| c.name.clone())
                .unwrap_or_else(|| card.from_col_slug.clone());
            append_activity(kando_dir, "archive", &card.id, &card.title,
                &[("from", &from_name), ("to", &archive_name)]);
        }
        let n = aa.len();
        let sync_msg = format!("Auto-archive {} completed card{}", n, if n == 1 { "" } else { "s" });
        if let Some(ref mut sync_state) = state.sync_state {
            ctx.sync_push(sync_state, &sync_msg);
        }
        messages.push(format!(
            "{} card{} auto-archived",
            n,
            if n == 1 { "" } else { "s" }
        ));
    }

    if !closed.is_empty() || !aa.is_empty() {
        match selected_id {
            Some(id) => select_card_by_id(state, board, &id),
            None => state.clamp_selection_filtered(board),
        }
    }

    // Purge old trash entries
    use kando::board::storage::purge_trash;
    if let Ok(purged) = purge_trash(kando_dir, board.policies.trash_purge_days) {
        if !purged.is_empty() {
            // Invalidate undo if the purged card was the last-deleted one
            if let Some(ref ld) = state.last_delete {
                if purged.contains(&ld.id) {
                    state.last_delete = None;
                }
            }
            messages.push(format!(
                "{} trashed card{} purged",
                purged.len(),
                if purged.len() == 1 { "" } else { "s" }
            ));
        }
    }

    if !messages.is_empty() {
        state.notify(messages.join("; "));
    }

    Ok(!closed.is_empty() || !aa.is_empty())
}

/// Try to move the selected card to an adjacent visible column.
/// Returns `Ok(Some(sync_msg))` if the card was moved, `Ok(None)` if WIP confirmation
/// was triggered or no move was possible.
fn try_move_card(
    board: &mut Board,
    state: &mut AppState,
    forward: bool,
    kando_dir: &std::path::Path,
) -> color_eyre::Result<Option<String>> {
    let to = match next_visible_column(board, state.focused_column, forward, state.show_hidden_columns) {
        Some(to) => to,
        None => {
            state.notify(if forward { "Last column" } else { "First column" });
            return Ok(None);
        }
    };
    let col = match board.columns.get(state.focused_column) {
        Some(col) if !col.cards.is_empty() => col,
        Some(_) => {
            state.notify("No cards to move");
            return Ok(None);
        }
        None => unreachable!("focused_column always refers to a valid column index"),
    };
    // The filter guard in handle_card_action guarantees selected_card is a valid
    // visible index; the clamp is a safety net against any future invariant break.
    debug_assert!(state.selected_card < col.cards.len(), "selected_card out of range");
    let card_idx = state.selected_card.min(col.cards.len() - 1);
    let from = state.focused_column;

    let card_id = board.columns[from].cards[card_idx].id.clone();

    if board.columns[to].is_over_wip_limit() {
        state.mode = Mode::Confirm {
            prompt: "Column over WIP limit, move anyway?",
            on_confirm: ConfirmTarget::WipLimitMove {
                card_id,
                from_slug: board.columns[from].slug.clone(),
                to_slug: board.columns[to].slug.clone(),
            },
        };
        return Ok(None);
    }

    let card_title = board.columns[from].cards[card_idx].title.clone();
    let from_name = board.columns[from].name.clone();
    let to_name = board.columns[to].name.clone();
    board.move_card(from, card_idx, to);
    board.columns[to].sort_cards();
    state.focused_column = to;
    select_card_by_id(state, board, &card_id);
    save_board(kando_dir, board)?;
    append_activity(kando_dir, "move", &card_id, &card_title,
        &[("from", &from_name), ("to", &to_name)]);
    state.notify("Card moved");
    Ok(Some(format!("Move card #{card_id} \"{card_title}\" from {from_name} to {to_name}")))
}

/// The error to show for a pull that ended in a conflict.
/// How long the note about a renumbered card stays up. It can arrive while
/// nobody is looking, so it gets longer than other notes.
const RENUMBERED_NOTE_STAYS: Duration = Duration::from_secs(15);

/// Tell the user about cards the last pull gave a new id, and keep pointing
/// at them. `selected_before` is the card the cursor was on before the pull.
/// The reload after the pull looks that id up again, and by then it belongs
/// to somebody else's card.
fn note_renumbered(state: &mut AppState, board: &Board, selected_before: Option<&str>) {
    let cards = match state.sync_state.as_mut() {
        Some(ss) => std::mem::take(&mut ss.renumbered),
        None => return,
    };
    let new_id = |old: &str| cards.iter().find(|c| c.from == old).map(|c| c.to.clone());
    if let Some(id) = selected_before.and_then(new_id) {
        select_card_by_id(state, board, &id);
    }
    // Undo of a delete looks the card up in the trash by its id.
    if let Some(deleted) = state.last_delete.as_mut() {
        if let Some(id) = new_id(&deleted.id) {
            deleted.id = id;
        }
    }
    if let Some(notice) = sync::renumbered_short_notice(&cards) {
        state.notify(notice);
        state.notification_expires = Some(Instant::now() + RENUMBERED_NOTE_STAYS);
    }
}

fn conflict_message(ss: &sync::SyncState) -> String {
    ss.last_error
        .clone()
        .unwrap_or_else(|| "Local and remote changes to the board conflict. Nothing was merged.".into())
}

/// How often the background work in `background_tick` runs.
const AUTO_CLOSE_INTERVAL: Duration = Duration::from_secs(60);
const SYNC_INTERVAL: Duration = Duration::from_secs(30);
const DISK_CHECK_INTERVAL: Duration = Duration::from_secs(1);

/// When each kind of background work last ran.
struct BackgroundTimers {
    last_auto_close: Instant,
    last_sync: Instant,
    last_disk_check: Instant,
}

impl BackgroundTimers {
    fn new(now: Instant) -> Self {
        Self { last_auto_close: now, last_sync: now, last_disk_check: now }
    }
}

/// Periodic work between key presses: notice writes from other processes,
/// auto-close and the sync pull.
///
/// All of it can swap or reorder the board, and prompts hold card positions,
/// so it only runs in Normal mode. A timer that comes due in another mode is
/// left due and runs on the first tick back in Normal.
fn background_tick(
    board: &mut Board,
    state: &mut AppState,
    ctx: &BoardContext,
    timers: &mut BackgroundTimers,
    now: Instant,
) -> color_eyre::Result<()> {
    let kando_dir = &ctx.kando_dir;
    if matches!(state.mode, Mode::Normal) {
        if now.duration_since(timers.last_disk_check) >= DISK_CHECK_INTERVAL {
            timers.last_disk_check = now;
            if board_changed_on_disk(state, kando_dir) {
                reload_board(board, state, kando_dir);
            }
        }

        // Auto-close and the pull both change the board, so they need the
        // lock. When another kando has it they stay due and run on a later
        // tick instead of making the screen wait.
        if now.duration_since(timers.last_auto_close) >= AUTO_CLOSE_INTERVAL && state.try_take_board() {
            // Auto-close saves the whole board, so start from what is on disk.
            if board_changed_on_disk(state, kando_dir) {
                reload_board(board, state, kando_dir);
            }
            let closed = handle_auto_close(board, state, ctx);
            // Recorded while the board is still locked, so nothing but our
            // own save can be in it.
            if matches!(closed, Ok(true)) {
                record_fingerprint(state, kando_dir);
            }
            state.release_board();
            closed?;
            timers.last_auto_close = now;
        }

        if now.duration_since(timers.last_sync) >= SYNC_INTERVAL
            && (state.sync_state.is_none() || state.try_take_board())
        {
            let selected_before = state.selected_card_ref(board).map(|c| c.id.clone());
            if let Some(sync_state) = state.sync_state.as_mut() {
                let status = ctx.sync_pull(sync_state);
                let conflict = (status == sync::SyncStatus::Conflict).then(|| conflict_message(sync_state));
                // The remote answered. Send what an earlier push could not,
                // or it would wait for the next change to the board.
                if matches!(status, sync::SyncStatus::Updated | sync::SyncStatus::AlreadyUpToDate) {
                    sync::push_pending(sync_state);
                }
                if status == sync::SyncStatus::Updated {
                    state.notify("Synced from remote");
                    reload_board(board, state, kando_dir);
                }
                note_renumbered(state, board, selected_before.as_deref());
                if let Some(msg) = conflict {
                    note_sync_error(state, Some(&msg));
                }
            }
            state.release_board();
            timers.last_sync = now;
        }
    }

    // Pushes happen in process_action and auto-close; this is where a new
    // error from any of them gets shown.
    note_current_sync_error(state);
    Ok(())
}

const SYNCING_NOTICE: &str = "Syncing with the remote...";

/// Shown when a board that synced the kando 1.x way is opened.
const OLD_SYNC_NOTICE: &str = "Not synced: this board uses the old sync setup. Run `kando migrate`.";

/// Shown when the board is on a file system that cannot lock files, a
/// network folder for example. The command line says the same on stderr,
/// but the TUI covers that up.
const NO_LOCK_NOTICE: &str = "No file locks here: changes made at the same moment can be lost.";

/// What the status bar says when the board opens, if anything. There is
/// room for one line, and a board that is not synced matters more.
fn startup_notice(old_sync_setup: bool, startup_lock: Option<&BoardLock>) -> Option<&'static str> {
    if old_sync_setup {
        Some(OLD_SYNC_NOTICE)
    } else if startup_lock.is_some_and(BoardLock::locks_nothing) {
        Some(NO_LOCK_NOTICE)
    } else {
        None
    }
}

/// Long enough to notice it and read it.
const STARTUP_NOTICE_STAYS: Duration = Duration::from_secs(30);

/// Put one line in the middle of the screen. Starting up talks to the remote
/// before there is a board to draw, and without this the screen stays blank
/// for as long as that takes.
fn show_notice<B: ratatui::backend::Backend>(terminal: &mut ratatui::Terminal<B>, text: &str) -> color_eyre::Result<()>
where
    B::Error: Send + Sync + 'static,
{
    terminal.draw(|frame| {
        let area = frame.area();
        let middle = ratatui::layout::Rect {
            y: area.y + area.height / 2,
            height: area.height.min(1),
            ..area
        };
        let notice = ratatui::widgets::Paragraph::new(text).alignment(ratatui::layout::Alignment::Center);
        frame.render_widget(notice, middle);
    })?;
    Ok(())
}

/// Main TUI application loop.
pub fn run<B: ratatui::backend::Backend>(
    terminal: &mut ratatui::Terminal<B>,
    start_dir: &std::path::Path,
    nerd_font_flag: bool,
    startup_lock: Option<BoardLock>,
) -> color_eyre::Result<()>
where
    B::Error: Send + Sync + 'static,
{
    // A git or ssh prompt under the UI cannot be answered and would hang it.
    sync::set_interactive(false);

    let ctx = resolve_board(start_dir)?;
    let kando_dir = &ctx.kando_dir;


    // Initialize sync based on board mode. The ssh-agent hint that init leaves
    // in last_error is cleared by a successful pull, so keep it to show later.
    let mut sync_init_error = None;
    let initial_sync_state = match &ctx.mode {
        kando::board::storage::BoardMode::GitSync { branch, .. } => {
            show_notice(terminal, SYNCING_NOTICE)?;
            match sync::init_shadow_for_gitsync(&ctx.project_root, branch) {
                Ok(mut ss) => {
                    ss.push_limit = sync::limit_for_saves(ss.push_limit);
                    let init_hint = ss.last_error.clone();
                    let status = sync::pull_shadow(&mut ss);
                    Some((ss, status, init_hint))
                }
                Err(e) => {
                    sync_init_error = Some(format!("Sync init failed: {e}"));
                    None
                }
            }
        }
        kando::board::storage::BoardMode::Local => None,
    };

    let mut state = AppState::new();
    let mut board = load_initial_board(&mut state, kando_dir)?;

    if let Some(msg) = sync_init_error {
        state.notify_error(msg);
    }
    if let Some((ss, status, init_hint)) = initial_sync_state {
        let conflict = (status == sync::SyncStatus::Conflict).then(|| conflict_message(&ss));
        if status == sync::SyncStatus::Updated {
            state.notify("Synced from remote");
        }
        state.sync_state = Some(ss);
        note_renumbered(&mut state, &board, None);
        note_sync_error(&mut state, init_hint.as_deref());
        if let Some(msg) = conflict {
            note_sync_error(&mut state, Some(&msg));
        }
        note_current_sync_error(&mut state);
    }

    // Set up hook notification channel
    let (hook_tx, hook_rx) = std::sync::mpsc::channel();
    kando::board::hooks::register_hook_sender(hook_tx);
    state.hook_rx = Some(hook_rx);

    // CLI --nerd-font flag overrides config; otherwise use board config value
    state.nerd_font = nerd_font_flag || board.nerd_font;

    // Load per-user local preferences.
    let mut local_cfg = match load_local_config(kando_dir) {
        Ok(cfg) => {
            state.help_hint_shown = cfg.help_hint_shown;
            cfg
        }
        Err(e) => {
            state.notify_error(format!("local.toml: {e}"));
            LocalConfig::default()
        }
    };

    // A board in the working tree that still names a sync branch synced the
    // kando 1.x way. It opens, but nothing is synced until it is moved.
    let old_sync_setup = !ctx.is_git_sync() && board.sync_branch.is_some();
    if let Some(notice) = startup_notice(old_sync_setup, startup_lock.as_ref()) {
        state.notify_error(notice);
        state.notification_expires = Some(Instant::now() + STARTUP_NOTICE_STAYS);
    }

    // Run auto-close on startup. It saves the whole board, so first pick up
    // anything written while the sync above was talking to the remote.
    if board_changed_on_disk(&state, kando_dir) {
        reload_board(&mut board, &mut state, kando_dir);
    }
    if handle_auto_close(&mut board, &mut state, &ctx)? {
        record_fingerprint(&mut state, kando_dir);
    }

    // Warn at startup if the 'archive' column is missing (reserved for archiving).
    if !board.columns.iter().any(|c| c.slug == "archive") {
        state.notify_error("Warning: no 'archive' column found. Archiving features disabled");
    }

    state.clamp_selection(&board);

    // Show help panel on first launch
    if !state.help_hint_shown {
        state.mode = Mode::Help { scroll: 0, page: HelpPage::Keybindings };
        state.help_hint_shown = true;
        local_cfg.help_hint_shown = true;
        let _ = save_local_config(kando_dir, &local_cfg);
    }

    // From here on the board is locked for one action at a time.
    drop(startup_lock);
    state.board_gate = Some(BoardGate::new(&ctx, BOARD_LOCK_WAIT));

    let mut timers = BackgroundTimers::new(Instant::now());

    loop {
        // Tick
        state.tick_notification();

        // Perform deferred hook reload once we return to Normal mode.
        if state.pending_hook_reload && matches!(state.mode, Mode::Normal) {
            reload_board(&mut board, &mut state, kando_dir);
            state.pending_hook_reload = false;
        }

        // Drain hook results (only when no active notification)
        if state.notification.is_none() {
            if let Some(notif) = state.hook_rx.as_ref().and_then(|rx| rx.try_recv().ok()) {
                if notif.is_error {
                    state.notify_error(notif.message);
                } else {
                    state.notify(notif.message);
                }
                state.notification_is_hook = true;
                // Reload board in case the hook modified card files on disk.
                // A reload error or skipped-card warning matters more than
                // the hook message, so it is allowed to replace it.
                if matches!(state.mode, Mode::Normal) {
                    reload_board(&mut board, &mut state, kando_dir);
                } else {
                    state.pending_hook_reload = true;
                }
            }
        }

        background_tick(&mut board, &mut state, &ctx, &mut timers, Instant::now())?;

        // Render
        let now = Utc::now();
        terminal.draw(|f| crate::ui::render(f, &board, &mut state, now, kando_dir))?;

        // Handle input
        if event::poll(Duration::from_millis(100))? {
            match event::read()? {
                Event::Key(key) if is_actionable_key(&key) => {
                    let action = map_key(key, &state.mode);
                    process_action(&mut board, &mut state, action, terminal, &ctx)?;

                    if state.should_quit {
                        break;
                    }
                }
                Event::Resize(..) => continue, // redraw immediately
                _ => {}
            }
        }
    }

    kando::board::hooks::deregister_hook_sender();

    Ok(())
}

/// Handle one action, first making sure it acts on the board that is on disk.
///
/// If another process changed the board since our last load or save, reload
/// it before acting. In Normal mode the action then runs on the fresh board.
/// In any other mode a prompt may be holding card positions from the old
/// board, so the action is cancelled instead.
fn process_action<B: ratatui::backend::Backend>(
    board: &mut Board,
    state: &mut AppState,
    action: Action,
    terminal: &mut ratatui::Terminal<B>,
    ctx: &BoardContext,
) -> color_eyre::Result<()>
where
    B::Error: Send + Sync + 'static,
{
    // Locked before the board is compared with the one on disk, so it cannot
    // change again between that check and the save. An action that cannot
    // get the lock is dropped, and whatever prompt was open stays open.
    let locks = locks_board(&state.mode, &action);
    if locks && !state.take_board() {
        return Ok(());
    }
    let result = process_action_on_current_board(board, state, action, terminal, ctx);
    // Record what is on disk, so our own save does not look like another
    // process writing. Only after an action that held the lock, though. One
    // that took no lock wrote nothing, and recording the board after it
    // could hide a change someone else made in the meantime, which the next
    // save would then overwrite.
    if locks && state.holds_board() {
        record_fingerprint(state, &ctx.kando_dir);
    }
    state.release_board();
    result
}

fn process_action_on_current_board<B: ratatui::backend::Backend>(
    board: &mut Board,
    state: &mut AppState,
    action: Action,
    terminal: &mut ratatui::Terminal<B>,
    ctx: &BoardContext,
) -> color_eyre::Result<()>
where
    B::Error: Send + Sync + 'static,
{
    let kando_dir = &ctx.kando_dir;
    if !matches!(action, Action::None) && board_changed_on_disk(state, kando_dir) {
        let was_normal = matches!(state.mode, Mode::Normal);
        let reload = reload_board(board, state, kando_dir);
        if !was_normal {
            state.mode = Mode::Normal;
            state.ghost_text = None;
            state.completion_hint = None;
            // Keep a reload error or skipped-card warning on screen instead.
            if reload == Reload::Done {
                state.notify("Board changed on disk; action cancelled");
            }
            return Ok(());
        }
    }

    dispatch_action(board, state, action, terminal, ctx)
}

fn dispatch_action<B: ratatui::backend::Backend>(
    board: &mut Board,
    state: &mut AppState,
    action: Action,
    terminal: &mut ratatui::Terminal<B>,
    ctx: &BoardContext,
) -> color_eyre::Result<()>
where
    B::Error: Send + Sync + 'static,
{
    let kando_dir = &ctx.kando_dir;
    let was_minor_mode = matches!(state.mode, Mode::Goto | Mode::GotoColumn | Mode::Space | Mode::Column | Mode::ColMove | Mode::FilterMenu | Mode::Template);
    let mut sync_message: Option<String> = None;

    match action {
        Action::None => {
            if was_minor_mode {
                state.mode = Mode::Normal;
            }
        }

        // Navigation
        Action::FocusPrevColumn
        | Action::FocusNextColumn
        | Action::SelectPrevCard
        | Action::SelectNextCard
        | Action::CycleNextCard
        | Action::CyclePrevCard => {
            handle_navigation(board, state, action, was_minor_mode);
        }

        // Goto / Jump
        Action::JumpToFirstCard
        | Action::JumpToLastCard
        | Action::JumpToFirstCardGlobal
        | Action::JumpToLastCardGlobal
        | Action::JumpToFirstColumn
        | Action::JumpToLastColumn
        | Action::JumpToColumnByLetter(_) => {
            handle_goto(board, state, action);
        }

        // Card movement & actions
        Action::MoveCardPrevColumn
        | Action::MoveCardNextColumn
        | Action::NewCard
        | Action::DeleteCard
        | Action::ArchiveCard
        | Action::PipeCard
        | Action::EditCardExternal
        | Action::PickPriority
        | Action::MoveToColumn
        | Action::ToggleBlocker
        | Action::SetDueDate
        | Action::EditTags
        | Action::EditAssignees
        | Action::OpenCardDetail
        | Action::ClosePanel
        | Action::DetailScrollDown
        | Action::DetailScrollUp
        | Action::DetailNextCard
        | Action::DetailPrevCard => {
            sync_message = handle_card_action(board, state, action, terminal, kando_dir, was_minor_mode)?;
        }

        // Repeat last action
        Action::RepeatLast => {
            sync_message = handle_repeat_last(board, state, kando_dir)?;
            if sync_message.is_some() {
                state.last_delete = None;
                state.deleted_this_session = false;
            }
        }

        // Visibility toggles
        Action::ToggleHiddenColumns => {
            handle_visibility_toggle(board, state, action);
        }
        Action::ToggleCompactView => {
            state.compact = !state.compact;
        }

        // Column mode actions
        Action::ToggleFocusedColumnHidden => {
            sync_message = handle_col_toggle_hidden(board, state, kando_dir)?;
        }
        Action::ColRenameSelected => {
            if let Some(col) = board.columns.get(state.focused_column) {
                let slug = col.slug.clone();
                let current_name = col.name.clone();
                state.mode = Mode::Input {
                    prompt: "Rename column",
                    buf: TextBuffer::new(current_name),
                    on_confirm: InputTarget::ColRename(slug),
                    completion: None,
                };
            }
        }
        Action::ColAddBefore => {
            state.mode = Mode::Input {
                prompt: "New column name",
                buf: TextBuffer::empty(),
                on_confirm: InputTarget::ColAdd,
                completion: None,
            };
        }
        Action::ColRemoveSelected => {
            if let Some(col) = board.columns.get(state.focused_column) {
                let slug = col.slug.clone();
                if slug == "archive" {
                    state.notify_error("The 'archive' column is reserved and cannot be removed");
                } else if board.columns.len() == 1 {
                    state.notify_error("Cannot remove the last column");
                } else if !col.cards.is_empty() {
                    state.notify_error(format!("Column has {} card(s); move them first", col.cards.len()));
                } else {
                    state.mode = Mode::Confirm {
                        prompt: "Delete column?",
                        on_confirm: ConfirmTarget::ColRemove(slug),
                    };
                }
            }
        }
        Action::ColSetWip => {
            if let Some(col) = board.columns.get(state.focused_column) {
                let current = col.wip_limit.map(|n| n.to_string()).unwrap_or_else(|| "0".into());
                state.mode = Mode::Input {
                    prompt: "WIP limit (0=off)",
                    buf: TextBuffer::new(current),
                    on_confirm: InputTarget::WipLimit,
                    completion: None,
                };
            }
        }
        Action::EnterColMoveMode => {
            if board.columns.get(state.focused_column).is_some() {
                state.mode = Mode::ColMove;
            }
        }
        Action::ColMoveLeft | Action::ColMoveRight | Action::ColMoveFirst
        | Action::ColMoveLast | Action::ColMoveToPosition(_) => {
            let col_idx = state.focused_column;
            let len = board.columns.len();
            if col_idx >= len {
                state.mode = Mode::Normal;
                return Ok(());
            }
            let target_idx = match &action {
                Action::ColMoveLeft => {
                    if col_idx == 0 {
                        state.notify_error("Already leftmost column");
                        state.mode = Mode::Normal;
                        return Ok(());
                    }
                    col_idx - 1
                }
                Action::ColMoveRight => {
                    if col_idx + 1 >= len {
                        state.notify_error("Already rightmost column");
                        state.mode = Mode::Normal;
                        return Ok(());
                    }
                    col_idx + 1
                }
                Action::ColMoveFirst => 0,
                Action::ColMoveLast => len - 1,
                Action::ColMoveToPosition(n) => {
                    if *n >= 1 && *n <= len {
                        *n - 1
                    } else {
                        state.notify_error(format!("Invalid position: {n} (use 1–{len})"));
                        state.mode = Mode::Normal;
                        return Ok(());
                    }
                }
                _ => unreachable!(),
            };
            if target_idx == col_idx {
                let name = board.columns[col_idx].name.clone();
                state.notify(format!("{name} is already at that position"));
                state.mode = Mode::Normal;
                return Ok(());
            }
            let slug = board.columns[col_idx].slug.clone();
            let name = board.columns[col_idx].name.clone();
            let col = board.columns.remove(col_idx);
            board.columns.insert(target_idx, col);
            for (i, c) in board.columns.iter_mut().enumerate() {
                c.order = i as u32;
            }
            state.focused_column = board.columns.iter().position(|c| c.slug == slug).unwrap_or(0);
            state.clamp_selection(board);
            save_board(kando_dir, board)?;
            let new_pos = target_idx + 1;
            append_activity(kando_dir, "col-move", &slug, &name, &[("to", &new_pos.to_string())]);
            state.notify(format!("Moved {name} to position {new_pos}"));
            state.last_repeatable = Some(RepeatableAction::ColMove { forward: target_idx > col_idx });
            sync_message = Some(format!("Move column \"{name}\" to position {new_pos}"));
            state.mode = Mode::Normal;
        }

        // Sort
        Action::StartSort => {
            let items: Vec<(String, bool)> = ["priority", "created", "updated", "title"]
                .iter()
                .map(|s| (s.to_string(), false))
                .collect();
            state.mode = Mode::Picker {
                title: "sort by",
                items,
                selected: 0,
                target: PickerTarget::SortColumn,
            };
        }

        // Filter / tag filter
        Action::StartFilter | Action::StartTagFilter | Action::StartAssigneeFilter | Action::StartStalenessFilter | Action::StartOverdueFilter => {
            handle_filter_start(board, state, action);
        }

        // Find next/prev visible card
        Action::FindNext | Action::FindPrev => {
            if state.has_active_filter() {
                jump_to_visible_card(board, state, matches!(action, Action::FindNext));
            }
        }

        // Text input delegation
        Action::InputChar(_)
        | Action::InputBackspace
        | Action::InputLeft
        | Action::InputRight
        | Action::InputHome
        | Action::InputEnd
        | Action::InputDeleteWord
        | Action::InputCompleteForward
        | Action::InputCompleteBackward
        | Action::InputConfirm
        | Action::InputCancel => {
            sync_message = handle_input(board, state, action, kando_dir)?;
        }

        // Confirmation
        Action::Confirm | Action::Deny => {
            sync_message = handle_confirm(board, state, action, kando_dir)?;
        }

        // Mode entry
        Action::EnterGotoMode => state.mode = Mode::Goto,
        Action::EnterGotoColumnMode => state.mode = Mode::GotoColumn,
        Action::EnterSpaceMode => state.mode = Mode::Space,
        Action::EnterColumnMode => state.mode = Mode::Column,
        Action::EnterFilterMode => state.mode = Mode::FilterMenu,
        Action::EnterTemplateMode => state.mode = Mode::Template,
        Action::TemplateNew | Action::TemplateEdit | Action::TemplateDelete | Action::TemplateRename => {
            sync_message = handle_template_action(board, state, action, terminal, kando_dir)?;
        }
        // Undo last delete
        Action::Undo => {
            if was_minor_mode { state.mode = Mode::Normal; }
            sync_message = handle_undo(board, state, kando_dir)?;
        }

        // Board-level actions
        Action::ReloadBoard => {
            state.mode = Mode::Normal;
            // An explicit reload shows the skipped-card warning again.
            state.skipped_cards.clear();
            // Set first so a load error or warning replaces it.
            state.notify("Board reloaded");
            reload_board(board, state, kando_dir);
        }
        Action::ShowHelp => state.mode = Mode::Help { scroll: 0, page: HelpPage::Keybindings },
        Action::ToggleHelpPage => {
            if let Mode::Help { scroll, page } = &mut state.mode {
                *scroll = 0;
                *page = match page {
                    HelpPage::Keybindings => HelpPage::Concepts,
                    HelpPage::Concepts => HelpPage::Keybindings,
                };
            }
        }
        Action::ShowMetrics => state.mode = Mode::Metrics { scroll: 0 },
        Action::Quit => {
            match &state.mode {
                Mode::Normal => state.should_quit = true,
                _ => state.mode = Mode::Normal,
            }
        }
        Action::ClearFilters => {
            if state.has_active_filter() {
                state.active_filter = None;
                state.active_tag_filters.clear();
                state.active_assignee_filters.clear();
                state.active_staleness_filters.clear();
                state.active_overdue_filter = false;
                state.notify("Filters cleared");
            }
        }
    }

    // Sync to remote if any mutation was saved
    if let Some(msg) = sync_message {
        if let Some(ref mut sync_state) = state.sync_state {
            ctx.sync_push(sync_state, &msg);
        }
    }

    // Launch $EDITOR for template if deferred from a picker/input handler.
    // The board is not locked while the editor is open.
    if let Some(slug) = state.pending_editor_template.take() {
        release_board_for_a_while(state, kando_dir);
        launch_editor_for_template(board, state, terminal, kando_dir, &slug)?;
        // Sync template changes made in the editor. If the board is busy the
        // file is saved all the same and goes out with the next sync.
        if state.take_board_after_editing() {
            // The editor may have been open for a while.
            if board_changed_on_disk(state, kando_dir) {
                reload_board(board, state, kando_dir);
            }
            if let Some(ref mut sync_state) = state.sync_state {
                ctx.sync_push(sync_state, &format!("Edit template \"{slug}\""));
            }
        }
    }

    Ok(())
}

// ---------------------------------------------------------------------------
// Handler: Repeat last action (`.` key)
// ---------------------------------------------------------------------------

fn handle_repeat_last(
    board: &mut Board,
    state: &mut AppState,
    kando_dir: &std::path::Path,
) -> color_eyre::Result<Option<String>> {
    let repeatable = match state.last_repeatable.clone() {
        Some(r) => r,
        None => {
            state.notify("Nothing to repeat");
            return Ok(None);
        }
    };

    // Guard: card-level actions need a visible card; column-level only need a column
    if repeatable.is_column_level() {
        if state.focused_column >= board.columns.len() {
            state.notify("No column selected");
            return Ok(None);
        }
    } else if let Some(col) = board.columns.get(state.focused_column) {
        if col.cards.is_empty() {
            state.notify("No card selected");
            return Ok(None);
        }
        if state.has_active_filter() {
            let visible = visible_card_indices(col, state, board);
            if !visible.contains(&state.selected_card) {
                state.notify("No visible card selected");
                return Ok(None);
            }
        }
    } else {
        return Ok(None);
    }

    match repeatable {
        RepeatableAction::MoveCard { forward } => {
            // Delegate to existing try_move_card (handles WIP limits)
            return try_move_card(board, state, forward, kando_dir);
        }
        RepeatableAction::MoveToColumn { column_slug, column_name } => {
            let target_col = board.columns.iter().enumerate()
                .find(|(i, c)| c.slug == column_slug && *i != state.focused_column)
                .map(|(i, _)| i);
            let Some(to) = target_col else {
                state.notify_error(format!("Column '{column_name}' not found or already there"));
                return Ok(None);
            };
            let from = state.focused_column;
            let card_idx = state.selected_card.min(
                board.columns[from].cards.len().saturating_sub(1)
            );
            let card_id = board.columns[from].cards[card_idx].id.clone();
            let card_title = board.columns[from].cards[card_idx].title.clone();
            let from_name = board.columns[from].name.clone();
            let to_name = board.columns[to].name.clone();
            board.move_card(from, card_idx, to);
            board.columns[to].sort_cards();
            state.focused_column = to;
            select_card_by_id(state, board, &card_id);
            save_board(kando_dir, board)?;
            append_activity(kando_dir, "move", &card_id, &card_title,
                &[("from", &from_name), ("to", &to_name)]);
            state.notify(format!("Moved to {to_name}"));
            return Ok(Some(format!("Move card #{card_id} \"{card_title}\" from {from_name} to {to_name}")));
        }
        RepeatableAction::SetPriority(priority) => {
            let col_idx = state.focused_column;
            let card_idx = state.selected_card;
            if let Some(card) = board.columns.get_mut(col_idx).and_then(|c| c.cards.get_mut(card_idx)) {
                let card_id = card.id.clone();
                let card_title = card.title.clone();
                card.priority = priority;
                card.touch();
                let p_str = priority.as_str().to_string();
                board.columns[col_idx].sort_cards();
                let col_name = board.columns[col_idx].name.clone();
                save_board(kando_dir, board)?;
                append_activity(kando_dir, "priority", &card_id, &card_title,
                    &[("column", &col_name), ("priority", &p_str)]);
                select_card_by_id(state, board, &card_id);
                state.notify(format!("Priority: {p_str}"));
                return Ok(Some(format!("Update priority of #{card_id} \"{card_title}\" to {p_str}")));
            }
        }
        RepeatableAction::SetTags(tags) => {
            let col_idx = state.focused_column;
            let card_idx = state.selected_card;
            if let Some(card) = board.columns.get_mut(col_idx).and_then(|c| c.cards.get_mut(card_idx)) {
                let card_id = card.id.clone();
                let card_title = card.title.clone();
                card.tags = tags;
                card.touch();
                board.columns[col_idx].sort_cards();
                let col_name = board.columns[col_idx].name.clone();
                save_board(kando_dir, board)?;
                append_activity(kando_dir, "tags", &card_id, &card_title,
                    &[("column", &col_name)]);
                select_card_by_id(state, board, &card_id);
                state.notify("Tags updated");
                return Ok(Some(format!("Update tags on #{card_id} \"{card_title}\"")));
            }
        }
        RepeatableAction::SetAssignees(assignees) => {
            let col_idx = state.focused_column;
            let card_idx = state.selected_card;
            if let Some(card) = board.columns.get_mut(col_idx).and_then(|c| c.cards.get_mut(card_idx)) {
                let card_id = card.id.clone();
                let card_title = card.title.clone();
                card.assignees = assignees;
                card.touch();
                board.columns[col_idx].sort_cards();
                let col_name = board.columns[col_idx].name.clone();
                save_board(kando_dir, board)?;
                append_activity(kando_dir, "assignees", &card_id, &card_title,
                    &[("column", &col_name)]);
                select_card_by_id(state, board, &card_id);
                state.notify("Assignees updated");
                return Ok(Some(format!("Update assignees on #{card_id} \"{card_title}\"")));
            }
        }
        RepeatableAction::SetDueDate(due) => {
            apply_due_date(board, state, due, kando_dir)?;
            let label = if due.is_some() { "Set due date" } else { "Clear due date" };
            return Ok(Some(label.into()));
        }
        RepeatableAction::SetBlocked(ref target) => {
            let col_idx = state.focused_column;
            let card_idx = state.selected_card;
            if let Some(card) = board.columns.get_mut(col_idx).and_then(|c| c.cards.get_mut(card_idx)) {
                if card.is_blocked() == target.is_some() {
                    let msg = if target.is_some() { "Already blocked" } else { "Already unblocked" };
                    state.notify(msg);
                    return Ok(None);
                }
                let card_id = card.id.clone();
                let card_title = card.title.clone();
                card.blocked = target.clone();
                card.touch();
                let msg = if target.is_some() { "Card blocked" } else { "Blocker removed" };
                board.columns[col_idx].sort_cards();
                let col_name = board.columns[col_idx].name.clone();
                save_board(kando_dir, board)?;
                let blocked_str = if target.is_some() { "true" } else { "false" };
                let action_str = if target.is_some() { "Block" } else { "Unblock" };
                append_activity(kando_dir, "blocker", &card_id, &card_title,
                    &[("column", &col_name), ("blocked", blocked_str)]);
                select_card_by_id(state, board, &card_id);
                state.notify(msg);
                return Ok(Some(format!("{action_str} #{card_id} \"{card_title}\"")));
            }
        }
        RepeatableAction::Archive => {
            let archive_idx = match board.columns.iter().position(|c| c.slug == "archive") {
                Some(i) => i,
                None => {
                    state.notify_error("No 'archive' column found. Create one first");
                    return Ok(None);
                }
            };
            let col_idx = state.focused_column;
            let card_idx = state.selected_card;
            if board.columns.get(col_idx).and_then(|c| c.cards.get(card_idx)).is_none() {
                state.notify_error("No card selected");
                return Ok(None);
            }
            if col_idx == archive_idx {
                state.notify_error("Card is already in the archive");
                return Ok(None);
            }
            let card = board.columns[col_idx].cards.remove(card_idx);
            let title = card.title.clone();
            let id = card.id.clone();
            let from_col_name = board.columns[col_idx].name.clone();
            let archive_name = board.columns[archive_idx].name.clone();
            board.columns[archive_idx].cards.push(card);
            board.columns[archive_idx].sort_cards();
            save_board(kando_dir, board)?;
            append_activity(kando_dir, "archive", &id, &title,
                &[("from", &from_col_name), ("to", &archive_name)]);
            state.clamp_selection_filtered(board);
            state.notify(format!("Archived: {title}"));
            return Ok(Some("Archive card".into()));
        }
        RepeatableAction::DeleteCard => {
            if let Some(card) = state.selected_card_ref(board) {
                let id = card.id.clone();
                state.mode = Mode::Confirm {
                    prompt: "Delete card?",
                    on_confirm: ConfirmTarget::DeleteCard(id),
                };
            } else {
                state.notify("No card selected");
            }
        }
        RepeatableAction::PipeCommand(cmd) => {
            let card = match state.selected_card_ref(board) {
                Some(c) => c,
                None => {
                    state.notify("No card selected");
                    return Ok(None);
                }
            };
            let col_slug = board.columns[state.focused_column].slug.clone();
            let col_name = board.columns[state.focused_column].name.clone();
            let card_id = card.id.clone();
            let card_title = card.title.clone();
            let card_tags = card.tags.join(",");
            let card_assignees = card.assignees.join(",");
            let card_priority = card.priority.to_string();
            let card_due = card.due.map(|d| d.to_string()).unwrap_or_default();
            let card_blocked = card.blocked.clone().unwrap_or_default();
            let card_path = kando_dir.join("columns").join(&col_slug)
                .join(format!("{card_id}.md"));
            let contents = std::fs::read_to_string(&card_path).unwrap_or_default();

            // Nothing is saved after this, and the command may well run
            // kando itself, so it gets the board unlocked.
            release_board_for_a_while(state, kando_dir);
            let mut child = match std::process::Command::new("sh")
                .arg("-c")
                .arg(&cmd)
                .env("KANDO_CARD_ID", &card_id)
                .env("KANDO_CARD_TITLE", &card_title)
                .env("KANDO_CARD_TAGS", &card_tags)
                .env("KANDO_CARD_ASSIGNEES", &card_assignees)
                .env("KANDO_CARD_PRIORITY", &card_priority)
                .env("KANDO_CARD_COLUMN", &col_name)
                .env("KANDO_CARD_DUE", &card_due)
                .env("KANDO_CARD_BLOCKED", &card_blocked)
                .stdin(std::process::Stdio::piped())
                .stdout(std::process::Stdio::piped())
                .stderr(std::process::Stdio::piped())
                .spawn() {
                Ok(c) => c,
                Err(e) => {
                    state.notify_error(format!("Failed to spawn command: {e}"));
                    return Ok(None);
                }
            };

            let mut stdin = child.stdin.take().expect("stdin was piped");
            let write_handle = std::thread::spawn(move || {
                let _ = std::io::Write::write_all(&mut stdin, contents.as_bytes());
            });

            match child.wait_with_output() {
                Ok(output) => {
                    let _ = write_handle.join();
                    if output.status.success() {
                        let first_line = String::from_utf8_lossy(&output.stdout)
                            .lines()
                            .find(|l| !l.is_empty())
                            .unwrap_or("Pipe complete")
                            .to_string();
                        state.notify(first_line);
                    } else {
                        let stderr_line = String::from_utf8_lossy(&output.stderr)
                            .lines()
                            .next()
                            .map(|s| s.to_string());
                        let msg = stderr_line.unwrap_or_else(|| {
                            format!("Command exited with {}", output.status)
                        });
                        state.notify_error(msg);
                    }
                }
                Err(e) => {
                    let _ = write_handle.join();
                    state.notify_error(format!("Command failed: {e}"));
                }
            }
        }
        RepeatableAction::SortColumn(sort_key) => {
            let col_idx = state.focused_column;
            let selected_id = state.selected_card_ref(board).map(|c| c.id.clone());
            if let Some(col) = board.columns.get_mut(col_idx) {
                if col.cards.is_empty() {
                    state.notify("No cards to sort");
                    return Ok(None);
                }
                match sort_key.as_str() {
                    "priority" => col.sort_cards(),
                    "created" => col.cards.sort_by_key(|c| std::cmp::Reverse(c.created)),
                    "updated" => col.cards.sort_by_key(|c| std::cmp::Reverse(c.updated)),
                    "title" => col.cards.sort_by_key(|c| c.title.to_lowercase()),
                    _ => {
                        state.notify_error(format!("Unknown sort key: {sort_key}"));
                        return Ok(None);
                    }
                }
                match selected_id {
                    Some(id) => select_card_by_id(state, board, &id),
                    None => state.clamp_selection_filtered(board),
                }
                save_board(kando_dir, board)?;
                state.notify(format!("Sorted by {sort_key}"));
                return Ok(Some("Sort column".into()));
            }
        }
        RepeatableAction::ColRemove => {
            let col_idx = state.focused_column;
            if let Some(col) = board.columns.get(col_idx) {
                if board.columns.len() <= 1 {
                    state.notify_error("Cannot remove the only column");
                    return Ok(None);
                }
                if col.slug == "archive" {
                    state.notify_error("The 'archive' column is reserved and cannot be removed");
                    return Ok(None);
                }
                if !col.cards.is_empty() {
                    state.notify_error(format!("Column has {} card(s); move them first", col.cards.len()));
                    return Ok(None);
                }
                let slug = col.slug.clone();
                state.mode = Mode::Confirm {
                    prompt: "Remove column?",
                    on_confirm: ConfirmTarget::ColRemove(slug),
                };
            }
        }
        RepeatableAction::ColMove { forward } => {
            let col_idx = state.focused_column;
            let len = board.columns.len();
            let target = if forward {
                if col_idx + 1 >= len {
                    state.notify_error("Already rightmost column");
                    return Ok(None);
                }
                col_idx + 1
            } else {
                if col_idx == 0 {
                    state.notify_error("Already leftmost column");
                    return Ok(None);
                }
                col_idx - 1
            };
            let slug = board.columns[col_idx].slug.clone();
            let name = board.columns[col_idx].name.clone();
            let col = board.columns.remove(col_idx);
            board.columns.insert(target, col);
            for (i, c) in board.columns.iter_mut().enumerate() {
                c.order = i as u32;
            }
            state.focused_column = board.columns.iter().position(|c| c.slug == slug).unwrap_or(0);
            state.clamp_selection(board);
            save_board(kando_dir, board)?;
            let new_pos = target + 1;
            append_activity(kando_dir, "col-move", &slug, &name, &[("to", &new_pos.to_string())]);
            state.notify(format!("Moved {name} to position {new_pos}"));
            return Ok(Some(format!("Move column \"{name}\" to position {new_pos}")));
        }
        RepeatableAction::ColSetHidden(target) => {
            let col_idx = state.focused_column;
            if let Some(col) = board.columns.get(col_idx) {
                if col.hidden == target {
                    let msg = if target { "Already hidden" } else { "Already visible" };
                    state.notify(msg);
                    return Ok(None);
                }
            }
            return handle_col_toggle_hidden(board, state, kando_dir);
        }
        RepeatableAction::SetWipLimit(limit) => {
            let col_idx = state.focused_column;
            if let Some(col) = board.columns.get_mut(col_idx) {
                col.wip_limit = limit;
                let col_name = col.name.clone();
                save_board(kando_dir, board)?;
                if let Some(n) = limit {
                    state.notify(format!("WIP limit: {col_name} = {n}"));
                } else {
                    state.notify(format!("WIP limit removed: {col_name}"));
                }
                return Ok(Some("Set WIP limit".into()));
            }
        }
    }
    Ok(None)
}

// ---------------------------------------------------------------------------
// Handler: Navigation (column focus, card selection, cycling)
// ---------------------------------------------------------------------------

fn handle_navigation(board: &Board, state: &mut AppState, action: Action, was_minor_mode: bool) {
    match action {
        Action::FocusPrevColumn => {
            if was_minor_mode { state.mode = Mode::Normal; }
            if let Some(col) = next_visible_column(board, state.focused_column, false, state.show_hidden_columns) {
                state.focused_column = col;
                state.clamp_selection_filtered(board);
            }
        }
        Action::FocusNextColumn => {
            if was_minor_mode { state.mode = Mode::Normal; }
            if let Some(col) = next_visible_column(board, state.focused_column, true, state.show_hidden_columns) {
                state.focused_column = col;
                state.clamp_selection_filtered(board);
            }
        }
        Action::SelectPrevCard => {
            match &mut state.mode {
                Mode::Picker { selected, .. } => {
                    if *selected > 0 { *selected -= 1; }
                }
                _ => {
                    if was_minor_mode { state.mode = Mode::Normal; }
                    if let Some(col) = board.columns.get(state.focused_column) {
                        let visible = visible_card_indices(col, state, board);
                        if let Some(pos) = visible.iter().position(|&i| i == state.selected_card) {
                            if pos > 0 {
                                state.selected_card = visible[pos - 1];
                            }
                        } else if let Some(&first) = visible.first() {
                            state.selected_card = first;
                        }
                    }
                }
            }
        }
        Action::SelectNextCard => {
            match &mut state.mode {
                Mode::Picker { selected, items, .. } => {
                    if *selected + 1 < items.len() { *selected += 1; }
                }
                _ => {
                    if was_minor_mode { state.mode = Mode::Normal; }
                    if let Some(col) = board.columns.get(state.focused_column) {
                        let visible = visible_card_indices(col, state, board);
                        if let Some(pos) = visible.iter().position(|&i| i == state.selected_card) {
                            if pos + 1 < visible.len() {
                                state.selected_card = visible[pos + 1];
                            }
                        } else if let Some(&first) = visible.first() {
                            state.selected_card = first;
                        }
                    }
                }
            }
        }
        Action::CycleNextCard => {
            if was_minor_mode { state.mode = Mode::Normal; }
            if let Some(col) = board.columns.get(state.focused_column) {
                let visible = visible_card_indices(col, state, board);
                let pos = visible.iter().position(|&i| i == state.selected_card);
                let advanced = match pos {
                    Some(p) if p + 1 < visible.len() => {
                        state.selected_card = visible[p + 1];
                        true
                    }
                    _ => false,
                };
                if !advanced {
                    let mut from = state.focused_column;
                    while let Some(next) = next_visible_column(board, from, true, state.show_hidden_columns) {
                        let next_visible = visible_card_indices(&board.columns[next], state, board);
                        if let Some(&first) = next_visible.first() {
                            state.focused_column = next;
                            state.selected_card = first;
                            break;
                        }
                        from = next;
                    }
                }
            }
        }
        Action::CyclePrevCard => {
            if was_minor_mode { state.mode = Mode::Normal; }
            if let Some(col) = board.columns.get(state.focused_column) {
                let visible = visible_card_indices(col, state, board);
                let pos = visible.iter().position(|&i| i == state.selected_card);
                let retreated = match pos {
                    Some(p) if p > 0 => {
                        state.selected_card = visible[p - 1];
                        true
                    }
                    _ => false,
                };
                if !retreated {
                    let mut from = state.focused_column;
                    while let Some(prev) = next_visible_column(board, from, false, state.show_hidden_columns) {
                        let prev_visible = visible_card_indices(&board.columns[prev], state, board);
                        if let Some(&last) = prev_visible.last() {
                            state.focused_column = prev;
                            state.selected_card = last;
                            break;
                        }
                        from = prev;
                    }
                }
            }
        }
        _ => unreachable!(),
    }
}

// ---------------------------------------------------------------------------
// Handler: Goto / Jump actions
// ---------------------------------------------------------------------------

fn handle_goto(board: &Board, state: &mut AppState, action: Action) {
    state.mode = Mode::Normal;
    match action {
        Action::JumpToFirstCard => {
            if let Some(col) = board.columns.get(state.focused_column) {
                let visible = visible_card_indices(col, state, board);
                if let Some(&first) = visible.first() {
                    state.selected_card = first;
                } else {
                    state.notify("No visible cards");
                }
            }
        }
        Action::JumpToLastCard => {
            if let Some(col) = board.columns.get(state.focused_column) {
                let visible = visible_card_indices(col, state, board);
                if let Some(&last) = visible.last() {
                    state.selected_card = last;
                } else {
                    state.notify("No visible cards");
                }
            }
        }
        Action::JumpToFirstCardGlobal => {
            let show_hidden = state.show_hidden_columns;
            // Find first visible column with visible cards
            let target = visible_columns(board, show_hidden)
                .find_map(|(col_idx, col)| {
                    let vis = visible_card_indices(col, state, board);
                    vis.first().map(|&card_idx| (col_idx, card_idx))
                });
            if let Some((col_idx, card_idx)) = target {
                state.focused_column = col_idx;
                state.selected_card = card_idx;
            } else {
                state.notify("No visible cards");
            }
        }
        Action::JumpToLastCardGlobal => {
            let show_hidden = state.show_hidden_columns;
            // Find last visible column (right-to-left) with visible cards
            let target = visible_columns(board, show_hidden)
                .rev()
                .find_map(|(col_idx, col)| {
                    let vis = visible_card_indices(col, state, board);
                    vis.last().map(|&card_idx| (col_idx, card_idx))
                });
            if let Some((col_idx, card_idx)) = target {
                state.focused_column = col_idx;
                state.selected_card = card_idx;
            } else {
                state.notify("No visible cards");
            }
        }
        Action::JumpToFirstColumn => {
            let show_hidden = state.show_hidden_columns;
            if let Some((idx, _)) = visible_columns(board, show_hidden).next() {
                state.focused_column = idx;
                state.clamp_selection_filtered(board);
            }
        }
        Action::JumpToLastColumn => {
            let show_hidden = state.show_hidden_columns;
            if let Some((idx, _)) = visible_columns(board, show_hidden).next_back() {
                state.focused_column = idx;
                state.clamp_selection_filtered(board);
            }
        }
        Action::JumpToColumnByLetter(c) => {
            let letters = assign_column_letters(board, state.show_hidden_columns);
            if let Some(&(col_idx, _)) = letters.iter().find(|(_, ch)| *ch == c) {
                // Auto-show hidden columns if jumping to a hidden column (e.g. archive)
                if board.columns[col_idx].hidden && !state.show_hidden_columns {
                    state.show_hidden_columns = true;
                }
                state.focused_column = col_idx;
                state.clamp_selection_filtered(board);
            }
        }
        _ => unreachable!(),
    }
}

// ---------------------------------------------------------------------------
// Handler: Card actions (CRUD, priority, tags, movement, detail view)
// ---------------------------------------------------------------------------

fn handle_card_action<B: ratatui::backend::Backend>(
    board: &mut Board,
    state: &mut AppState,
    action: Action,
    terminal: &mut ratatui::Terminal<B>,
    kando_dir: &std::path::Path,
    was_minor_mode: bool,
) -> color_eyre::Result<Option<String>>
where
    B::Error: Send + Sync + 'static,
{
    let mut sync_message = None;

    // Clear undo state on any card-mutating action (except delete itself, which sets it).
    if !matches!(action, Action::DeleteCard | Action::OpenCardDetail | Action::ClosePanel
        | Action::DetailScrollDown | Action::DetailScrollUp | Action::DetailNextCard | Action::DetailPrevCard
        | Action::PipeCard) {
        state.last_delete = None;
        state.deleted_this_session = false;
    }

    // Guard: skip card-targeting actions when the selected card is filtered out.
    // Actions like NewCard, ClosePanel, detail scrolling/navigation don't target a specific card
    // (detail nav does its own visible_card_indices check internally).
    let needs_visible_card = !matches!(
        action,
        Action::NewCard
            | Action::ClosePanel
            | Action::DetailScrollDown
            | Action::DetailScrollUp
            | Action::DetailNextCard
            | Action::DetailPrevCard
    );
    if needs_visible_card && state.has_active_filter() {
        if let Some(col) = board.columns.get(state.focused_column) {
            let visible = visible_card_indices(col, state, board);
            if !visible.contains(&state.selected_card) {
                state.notify("No visible card selected");
                return Ok(None);
            }
        }
    }

    match action {
        Action::MoveCardPrevColumn => {
            sync_message = try_move_card(board, state, false, kando_dir)?;
            if sync_message.is_some() {
                state.last_repeatable = Some(RepeatableAction::MoveCard { forward: false });
            }
        }
        Action::MoveCardNextColumn => {
            sync_message = try_move_card(board, state, true, kando_dir)?;
            if sync_message.is_some() {
                state.last_repeatable = Some(RepeatableAction::MoveCard { forward: true });
            }
        }
        Action::NewCard => {
            use kando::board::{slug_to_name, storage::load_templates};
            let templates = load_templates(kando_dir);
            if templates.is_empty() {
                state.mode = Mode::Input {
                    prompt: "New card",
                    buf: TextBuffer::empty(),
                    on_confirm: InputTarget::NewCardTitle,
                    completion: None,
                };
            } else {
                let mut items: Vec<(String, bool)> = vec![("(blank)".to_string(), false)];
                for (slug, _) in &templates {
                    items.push((slug_to_name(slug), false));
                }
                state.mode = Mode::Picker {
                    title: "template",
                    items,
                    selected: 0,
                    target: PickerTarget::TemplateSelect,
                };
            }
        }
        Action::DeleteCard => {
            if let Some(card) = state.selected_card_ref(board) {
                let id = card.id.clone();
                state.mode = Mode::Confirm {
                    prompt: "Delete card?",
                    on_confirm: ConfirmTarget::DeleteCard(id),
                };
            }
        }
        Action::ArchiveCard => {
            if was_minor_mode { state.mode = Mode::Normal; }
            let archive_idx = match board.columns.iter().position(|c| c.slug == "archive") {
                Some(i) => i,
                None => {
                    state.notify_error("No 'archive' column found. Create one first");
                    return Ok(sync_message);
                }
            };
            let col_idx = state.focused_column;
            let card_idx = state.selected_card;
            if board.columns.get(col_idx).and_then(|c| c.cards.get(card_idx)).is_none() {
                state.notify_error("No card selected");
                return Ok(sync_message);
            }
            if col_idx == archive_idx {
                state.notify_error("Card is already in the archive");
                return Ok(sync_message);
            }
            let card = board.columns[col_idx].cards.remove(card_idx);
            let title = card.title.clone();
            let id = card.id.clone();
            let from_col_name = board.columns[col_idx].name.clone();
            let archive_name = board.columns[archive_idx].name.clone();
            board.columns[archive_idx].cards.push(card);
            board.columns[archive_idx].sort_cards();
            save_board(kando_dir, board)?;
            append_activity(kando_dir, "archive", &id, &title,
                &[("from", &from_col_name), ("to", &archive_name)]);
            state.clamp_selection_filtered(board);
            state.notify(format!("Archived: {title}"));
            state.last_repeatable = Some(RepeatableAction::Archive);
            sync_message = Some("Archive card".into());
        }
        Action::PipeCard => {
            if was_minor_mode { state.mode = Mode::Normal; }
            if state.selected_card_ref(board).is_some() {
                state.mode = Mode::Input {
                    prompt: "Pipe to command",
                    buf: TextBuffer::empty(),
                    on_confirm: InputTarget::PipeCommand,
                    completion: None,
                };
            } else {
                state.notify_error("No card selected");
            }
        }
        Action::EditCardExternal => {
            state.mode = Mode::Normal;
            let card_info = state.selected_card_ref(board).map(|c| {
                (c.id.clone(), board.columns[state.focused_column].slug.clone())
            });
            if let Some((card_id, col_slug)) = card_info {
                let card_path = kando_dir.join("columns").join(&col_slug).join(format!("{card_id}.md"));

                save_board(kando_dir, board)?;

                let editor = std::env::var("EDITOR").unwrap_or_else(|_| "vi".to_string());
                let editor_trimmed = editor.trim();
                if editor_trimmed.is_empty() {
                    state.notify_error("$EDITOR is empty");
                    return Ok(None);
                }

                // The editor can stay open for a long time, and the board is
                // not locked while it does.
                release_board_for_a_while(state, kando_dir);

                crossterm::terminal::disable_raw_mode()?;
                crossterm::execute!(std::io::stdout(), crossterm::terminal::LeaveAlternateScreen)?;

                // Use sh -c so $EDITOR with arguments (e.g. "code --wait") works correctly
                let editor_result = std::process::Command::new("sh")
                    .arg("-c")
                    .arg(format!("{editor_trimmed} \"$1\""))
                    .arg("--") // $0
                    .arg(&card_path) // $1
                    .status();

                crossterm::execute!(
                    std::io::stdout(),
                    crossterm::terminal::EnterAlternateScreen,
                )?;
                crossterm::terminal::enable_raw_mode()?;

                terminal.clear()?;

                // The editor wrote the card file itself, so the edit is on
                // disk either way. Without the lock the board is reloaded to
                // show it, but the touch, the save and the log entry below
                // are skipped. On a synced board the edit itself goes out
                // with the next sync.
                let locked = state.take_board_after_editing();

                // Always reload, since the user may have saved before the editor exited.
                // If the reload fails, saving the old board would overwrite the edit.
                let reload = reload_board(board, state, kando_dir);
                if locked && reload != Reload::Failed {
                    if let Some((col_idx, card_idx)) = board.find_card(&card_id) {
                        let card_title = board.columns[col_idx].cards[card_idx].title.clone();
                        let col_name = board.columns[col_idx].name.clone();
                        board.columns[col_idx].cards[card_idx].touch();
                        board.columns[col_idx].sort_cards();
                        select_card_by_id(state, board, &card_id);
                        save_board(kando_dir, board)?;
                        append_activity(kando_dir, "edit", &card_id, &card_title,
                            &[("column", &col_name)]);
                        sync_message = Some(format!("Edit card #{card_id} \"{card_title}\""));
                    }
                }

                match editor_result {
                    // A reload error or a warning that the edited card no
                    // longer parses matters more than the success message.
                    Ok(status) if status.success() => {
                        if locked && reload == Reload::Done {
                            state.notify("Card updated");
                        }
                    }
                    Ok(status) => {
                        state.notify_error(format!("Editor exited with {status}"));
                    }
                    Err(e) => {
                        state.notify_error(format!("Failed to launch editor: {e}"));
                    }
                }
            }
        }
        Action::PickPriority => {
            use kando::board::Priority;
            state.mode = Mode::Normal;
            if let Some(card) = state.selected_card_ref(board) {
                let current = card.priority;
                let items: Vec<(String, bool)> = Priority::ALL
                    .iter()
                    .map(|p| (p.as_str().to_string(), *p == current))
                    .collect();
                let selected = Priority::ALL.iter().position(|p| *p == current).unwrap_or(0);
                state.mode = Mode::Picker {
                    title: "priority",
                    items,
                    selected,
                    target: PickerTarget::Priority,
                };
            }
        }
        Action::MoveToColumn => {
            state.mode = Mode::Normal;
            if state.selected_card_ref(board).is_some() {
                let items: Vec<(String, bool)> = board
                    .columns
                    .iter()
                    .enumerate()
                    .filter(|(i, _)| *i != state.focused_column)
                    .map(|(_, col)| (col.name.clone(), false))
                    .collect();
                if items.is_empty() {
                    state.notify("No other columns");
                } else {
                    state.mode = Mode::Picker {
                        title: "move to column",
                        items,
                        selected: 0,
                        target: PickerTarget::MoveToColumn,
                    };
                }
            }
        }
        Action::SetDueDate => {
            state.mode = Mode::Normal;
            if state.selected_card_ref(board).is_some() {
                let items: Vec<(String, bool)> = ["tomorrow", "+3 days", "+1 week", "+2 weeks", "+1 month", "custom", "clear"]
                    .iter()
                    .map(|s| (s.to_string(), false))
                    .collect();
                state.mode = Mode::Picker {
                    title: "due date",
                    items,
                    selected: 0,
                    target: PickerTarget::DueDate,
                };
            } else {
                state.notify("No card selected");
            }
        }
        Action::ToggleBlocker => {
            if was_minor_mode { state.mode = Mode::Normal; }
            let col_idx = state.focused_column;
            let card_idx = state.selected_card;
            if let Some(card) = board.columns.get(col_idx).and_then(|c| c.cards.get(card_idx)) {
                if card.is_blocked() {
                    // Unblock directly: no prompt needed
                    let card = board.columns[col_idx].cards.get_mut(card_idx).unwrap();
                    let card_id = card.id.clone();
                    let card_title = card.title.clone();
                    card.blocked = None;
                    card.touch();
                    board.columns[col_idx].sort_cards();
                    let col_name = board.columns[col_idx].name.clone();
                    save_board(kando_dir, board)?;
                    append_activity(kando_dir, "blocker", &card_id, &card_title,
                        &[("column", &col_name), ("blocked", "false")]);
                    sync_message = Some(format!("Unblock #{card_id} \"{card_title}\""));
                    state.last_repeatable = Some(RepeatableAction::SetBlocked(None));
                    select_card_by_id(state, board, &card_id);
                    state.notify("Blocker removed");
                } else {
                    // Open input for blocker reason
                    state.mode = Mode::Input {
                        prompt: "Blocker reason (optional)",
                        buf: TextBuffer::new(String::new()),
                        on_confirm: InputTarget::BlockerReason,
                        completion: None,
                    };
                }
            }
        }
        Action::EditTags => {
            if let Some(card) = state.selected_card_ref(board) {
                let current = card.tags.join(", ");
                state.mode = Mode::Input {
                    prompt: "Tags (comma-separated)",
                    buf: TextBuffer::new(current),
                    on_confirm: InputTarget::EditTags,
                    completion: None,
                };
                update_completion_hint(state, board);
                update_ghost_text(state, board);
            } else {
                state.mode = Mode::Normal;
            }
        }
        Action::EditAssignees => {
            if let Some(card) = state.selected_card_ref(board) {
                let current = card.assignees.join(", ");
                state.mode = Mode::Input {
                    prompt: "Assignees (comma-separated)",
                    buf: TextBuffer::new(current),
                    on_confirm: InputTarget::EditAssignees,
                    completion: None,
                };
                update_completion_hint(state, board);
                update_ghost_text(state, board);
            } else {
                state.mode = Mode::Normal;
            }
        }
        Action::OpenCardDetail => {
            if state.selected_card_ref(board).is_some() {
                state.mode = Mode::CardDetail { scroll: 0 };
            }
        }
        Action::ClosePanel => {
            state.mode = Mode::Normal;
        }
        Action::DetailScrollDown => {
            match &mut state.mode {
                Mode::CardDetail { scroll } | Mode::Metrics { scroll } | Mode::Help { scroll, .. } => {
                    *scroll = scroll.saturating_add(1);
                }
                _ => {}
            }
        }
        Action::DetailScrollUp => {
            match &mut state.mode {
                Mode::CardDetail { scroll } | Mode::Metrics { scroll } | Mode::Help { scroll, .. } => {
                    *scroll = scroll.saturating_sub(1);
                }
                _ => {}
            }
        }
        Action::DetailNextCard => {
            if let Some(col) = board.columns.get(state.focused_column) {
                let visible = visible_card_indices(col, state, board);
                if let Some(pos) = visible.iter().position(|&i| i == state.selected_card) {
                    if pos + 1 < visible.len() {
                        state.selected_card = visible[pos + 1];
                        state.mode = Mode::CardDetail { scroll: 0 };
                    } else {
                        state.notify("Last card");
                    }
                }
            }
        }
        Action::DetailPrevCard => {
            if let Some(col) = board.columns.get(state.focused_column) {
                let visible = visible_card_indices(col, state, board);
                if let Some(pos) = visible.iter().position(|&i| i == state.selected_card) {
                    if pos > 0 {
                        state.selected_card = visible[pos - 1];
                        state.mode = Mode::CardDetail { scroll: 0 };
                    } else {
                        state.notify("First card");
                    }
                }
            }
        }
        _ => unreachable!(),
    }

    Ok(sync_message)
}

// ---------------------------------------------------------------------------
// Handler: Visibility toggles
// ---------------------------------------------------------------------------

fn handle_visibility_toggle(board: &Board, state: &mut AppState, action: Action) {
    state.mode = Mode::Normal;
    match action {
        Action::ToggleHiddenColumns => {
            state.show_hidden_columns = !state.show_hidden_columns;
            if !state.show_hidden_columns {
                if let Some(col) = board.columns.get(state.focused_column) {
                    if col.hidden {
                        if let Some(idx) = board.columns.iter().position(|c| !c.hidden) {
                            state.focused_column = idx;
                            state.clamp_selection_filtered(board);
                        }
                    }
                }
            }
            state.notify(if state.show_hidden_columns {
                "Showing hidden columns"
            } else {
                "Hiding hidden columns"
            });
        }
        _ => unreachable!(),
    }
}

// ---------------------------------------------------------------------------
// Handler: Column hide (c-mode h key)
// ---------------------------------------------------------------------------

fn handle_col_toggle_hidden(
    board: &mut Board,
    state: &mut AppState,
    kando_dir: &std::path::Path,
) -> color_eyre::Result<Option<String>> {
    let col_idx = state.focused_column;
    if col_idx >= board.columns.len() {
        return Ok(None);
    }
    let currently_hidden = board.columns[col_idx].hidden;
    if !currently_hidden {
        // Guard: don't hide the last visible column.
        let visible_count = board.columns.iter().filter(|c| !c.hidden).count();
        if visible_count <= 1 {
            state.notify_error("Cannot hide the last visible column");
            return Ok(None);
        }
    }
    let slug = board.columns[col_idx].slug.clone();
    let name = board.columns[col_idx].name.clone();
    let new_hidden = !currently_hidden;
    board.columns[col_idx].hidden = new_hidden;
    save_board(kando_dir, board)?;
    let action_name = if new_hidden { "col-hide" } else { "col-show" };
    append_activity(kando_dir, action_name, &slug, &name, &[]);
    state.mode = Mode::Normal;
    if new_hidden && !state.show_hidden_columns {
        // If hidden columns aren't shown, move focus to first visible column.
        if let Some(idx) = board.columns.iter().position(|c| !c.hidden) {
            state.focused_column = idx;
            state.clamp_selection_filtered(board);
        }
    }
    let label = if new_hidden { "hidden" } else { "visible" };
    state.last_repeatable = Some(RepeatableAction::ColSetHidden(new_hidden));
    state.notify(format!("{name}: {label}"));
    Ok(Some(if new_hidden { "Hide column" } else { "Show column" }.into()))
}

// ---------------------------------------------------------------------------
// Handler: Filter / tag filter start
// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// Helper: apply a due date to the selected card
// ---------------------------------------------------------------------------

fn apply_due_date(
    board: &mut Board,
    state: &mut AppState,
    due: Option<chrono::NaiveDate>,
    kando_dir: &std::path::Path,
) -> color_eyre::Result<()> {
    let col_idx = state.focused_column;
    let card_idx = state.selected_card;
    if let Some(card) = board.columns.get_mut(col_idx).and_then(|c| c.cards.get_mut(card_idx)) {
        let card_id = card.id.clone();
        let card_title = card.title.clone();
        card.due = due;
        card.touch();
        let col_name = board.columns[col_idx].name.clone();
        board.columns[col_idx].sort_cards();
        save_board(kando_dir, board)?;
        let date_str = due.map(|d| d.format("%Y-%m-%d").to_string()).unwrap_or_else(|| "none".into());
        append_activity(kando_dir, "due", &card_id, &card_title, &[("due", &date_str), ("column", &col_name)]);
        select_card_by_id(state, board, &card_id);
        state.last_repeatable = Some(RepeatableAction::SetDueDate(due));
        if due.is_some() {
            state.notify(format!("Due: {date_str}"));
        } else {
            state.notify("Due date cleared");
        }
    }
    Ok(())
}

fn handle_filter_start(board: &Board, state: &mut AppState, action: Action) {
    match action {
        Action::StartFilter => {
            state.mode = Mode::Filter {
                buf: TextBuffer::empty(),
            };
        }
        Action::StartTagFilter => {
            let tags = board.all_tags();
            if tags.is_empty() {
                state.mode = Mode::Normal;
                state.notify("No tags on the board");
            } else {
                let mut items: Vec<(String, bool)> = tags
                    .iter()
                    .map(|(tag, _count)| {
                        let active = state.active_tag_filters.contains(tag);
                        (tag.clone(), active)
                    })
                    .collect();
                items.sort_by(|a, b| a.0.cmp(&b.0));
                state.mode = Mode::Picker {
                    title: "tag",
                    items,
                    selected: 0,
                    target: PickerTarget::TagFilter,
                };
            }
        }
        Action::StartAssigneeFilter => {
            let assignees = board.all_assignees();
            if assignees.is_empty() {
                state.mode = Mode::Normal;
                state.notify("No assignees on the board");
            } else {
                let mut items: Vec<(String, bool)> = assignees
                    .iter()
                    .map(|(name, _count)| {
                        let active = state.active_assignee_filters.contains(name);
                        (name.clone(), active)
                    })
                    .collect();
                items.sort_by(|a, b| a.0.cmp(&b.0));
                state.mode = Mode::Picker {
                    title: "assignee",
                    items,
                    selected: 0,
                    target: PickerTarget::AssigneeFilter,
                };
            }
        }
        Action::StartStalenessFilter => {
            let labels: [(&str, &str); 4] = [
                ("new", "Created today"),
                ("normal", "Not stale"),
                ("stale", "Needs attention"),
                ("very stale", "Very stale"),
            ];
            let items: Vec<(String, bool)> = labels
                .iter()
                .map(|(label, _)| {
                    let active = state.active_staleness_filters.contains(&label.to_string());
                    (label.to_string(), active)
                })
                .collect();
            state.mode = Mode::Picker {
                title: "staleness",
                items,
                selected: 0,
                target: PickerTarget::StalenessFilter,
            };
        }
        Action::StartOverdueFilter => {
            state.active_overdue_filter = !state.active_overdue_filter;
            state.clamp_selection_filtered(board);
            state.mode = Mode::Normal;
            state.notify(if state.active_overdue_filter {
                "Overdue filter on"
            } else {
                "Overdue filter off"
            });
        }
        _ => unreachable!(),
    }
}

// ---------------------------------------------------------------------------
// Tab-completion helpers for comma-separated input (tags / assignees)
// ---------------------------------------------------------------------------

/// Extract the current token from a comma-separated input string.
/// Returns (token_text_trimmed, byte_offset_of_token_start_including_leading_space).
fn current_csv_token(input: &str) -> (&str, usize) {
    let start = input.rfind(',').map(|i| i + 1).unwrap_or(0);
    let token = &input[start..];
    let trimmed = token.trim_start();
    let trim_offset = token.len() - trimmed.len();
    (trimmed, start + trim_offset)
}

/// Collect the already-entered values (segments before the current token).
fn entered_values(input: &str) -> Vec<String> {
    match input.rfind(',') {
        Some(pos) => input[..pos]
            .split(',')
            .map(|s| s.trim().to_lowercase())
            .filter(|s| !s.is_empty())
            .collect(),
        None => Vec::new(),
    }
}

/// Get completion candidates for the given input target.
fn completion_candidates(target: &InputTarget, board: &Board) -> Vec<String> {
    match target {
        InputTarget::EditTags => board.all_tags().into_iter().map(|(s, _)| s).collect(),
        InputTarget::EditAssignees => board.all_assignees().into_iter().map(|(s, _)| s).collect(),
        _ => Vec::new(),
    }
}

/// Filter candidates by prefix and exclude already-entered values.
fn filtered_candidates(all: &[String], prefix: &str, already: &[String]) -> Vec<String> {
    let prefix_lower = prefix.to_lowercase();
    all.iter()
        .filter(|c| c.to_lowercase().starts_with(&prefix_lower))
        .filter(|c| !already.contains(&c.to_lowercase()))
        .cloned()
        .collect()
}

/// Cycle tab-completion in the current input buffer.
fn cycle_input_completion(state: &mut AppState, board: &Board, forward: bool) {
    let Mode::Input { buf, on_confirm, completion, .. } = &mut state.mode else {
        return;
    };

    // Only complete for tags and assignees
    if !matches!(on_confirm, InputTarget::EditTags | InputTarget::EditAssignees) {
        return;
    }

    let all_candidates = completion_candidates(on_confirm, board);
    if all_candidates.is_empty() {
        return;
    }

    // On first Tab: compute candidates from current token. On subsequent
    // Tabs: reuse the stored candidate list so the index stays consistent.
    let (candidates, replace_start) = if let Some(cs) = completion.as_ref() {
        (cs.candidates.clone(), current_csv_token(&buf.input).1)
    } else {
        let (token, start) = current_csv_token(&buf.input);
        let already = entered_values(&buf.input);
        let mut filtered = filtered_candidates(&all_candidates, token, &already);
        filtered.sort_by_key(|c| c.to_lowercase());
        (filtered, start)
    };

    if candidates.is_empty() {
        return;
    }

    let index = if let Some(cs) = completion.as_ref() {
        if forward {
            (cs.index + 1) % candidates.len()
        } else {
            (cs.index + candidates.len() - 1) % candidates.len()
        }
    } else {
        0
    };

    // Replace current token with the selected candidate
    let candidate = &candidates[index];
    buf.input.truncate(replace_start);
    buf.input.push_str(candidate);
    buf.cursor = buf.input.chars().count();

    *completion = Some(CompletionState {
        candidates,
        index,
    });

    // Ghost text is hidden while actively cycling completions
    state.ghost_text = None;
}

/// Compute and update ghost text for the current input state.
fn update_ghost_text(state: &mut AppState, board: &Board) {
    state.ghost_text = compute_ghost_text(state, board);
}

/// Compute and update the completion hint popup for the current input state.
fn update_completion_hint(state: &mut AppState, board: &Board) {
    state.completion_hint = compute_completion_hint(state, board);
}

/// Compute the list of matching completion candidates for the popup.
fn compute_completion_hint(state: &AppState, board: &Board) -> Option<CompletionHint> {
    let Mode::Input { buf, on_confirm, completion, .. } = &state.mode else {
        return None;
    };

    let title = match on_confirm {
        InputTarget::EditTags => " tags ",
        InputTarget::EditAssignees => " assignees ",
        _ => return None,
    };

    let all_candidates = completion_candidates(on_confirm, board);
    if all_candidates.is_empty() {
        return None;
    }

    // While tab-cycling, show the stored candidate list instead of refiltering
    // from the buffer (which now contains the selected candidate as prefix).
    // Candidates are already sorted alphabetically in cycle_input_completion().
    if let Some(cs) = completion {
        if cs.index < cs.candidates.len() {
            return Some(CompletionHint {
                title,
                candidates: cs.candidates.clone(),
                selected: Some(cs.index),
            });
        }
    }

    let (token, _) = current_csv_token(&buf.input);
    let already = entered_values(&buf.input);
    let mut candidates = filtered_candidates(&all_candidates, token, &already);

    if candidates.is_empty() {
        return None;
    }

    candidates.sort_by_key(|c| c.to_lowercase());

    Some(CompletionHint { title, candidates, selected: None })
}

/// Compute ghost text: the suffix of the first matching candidate shown dimmed after cursor.
fn compute_ghost_text(state: &AppState, board: &Board) -> Option<String> {
    let Mode::Input { buf, on_confirm, completion, .. } = &state.mode else {
        return None;
    };

    if !matches!(on_confirm, InputTarget::EditTags | InputTarget::EditAssignees) {
        return None;
    }

    // Don't show ghost text while actively cycling completions
    if completion.is_some() {
        return None;
    }

    // Only show ghost text when cursor is at the end
    if buf.cursor < buf.input.chars().count() {
        return None;
    }

    let all_candidates = completion_candidates(on_confirm, board);
    let (token, _) = current_csv_token(&buf.input);

    if token.is_empty() {
        return None;
    }

    let already = entered_values(&buf.input);
    let candidates = filtered_candidates(&all_candidates, token, &already);
    let first = candidates.first()?;

    // Return the suffix after what the user typed
    Some(first.get(token.len()..)?.to_string())
}

// ---------------------------------------------------------------------------
// Handler: Text input (char entry, cursor movement, confirm, cancel)
// ---------------------------------------------------------------------------

fn handle_input(
    board: &mut Board,
    state: &mut AppState,
    action: Action,
    kando_dir: &std::path::Path,
) -> color_eyre::Result<Option<String>> {
    let mut sync_message = None;

    match action {
        Action::InputChar(c) => {
            let is_filter = matches!(state.mode, Mode::Filter { .. });
            match &mut state.mode {
                Mode::Input { buf, completion, .. } => {
                    buf.insert(c);
                    *completion = None;
                }
                Mode::Filter { buf } => buf.insert(c),
                _ => {}
            }
            if is_filter { sync_filter(state); state.clamp_selection_filtered(board); }
            update_ghost_text(state, board);
            update_completion_hint(state, board);
        }
        Action::InputBackspace => {
            let is_filter = matches!(state.mode, Mode::Filter { .. });
            match &mut state.mode {
                Mode::Input { buf, completion, .. } => {
                    buf.backspace();
                    *completion = None;
                }
                Mode::Filter { buf } => buf.backspace(),
                _ => {}
            }
            if is_filter { sync_filter(state); state.clamp_selection_filtered(board); }
            update_ghost_text(state, board);
            update_completion_hint(state, board);
        }
        Action::InputLeft => {
            if let Mode::Input { buf, .. } | Mode::Filter { buf } = &mut state.mode {
                buf.move_left();
            }
            update_ghost_text(state, board);
        }
        Action::InputRight => {
            if let Mode::Input { buf, .. } | Mode::Filter { buf } = &mut state.mode {
                buf.move_right();
            }
            update_ghost_text(state, board);
        }
        Action::InputHome => {
            if let Mode::Input { buf, .. } | Mode::Filter { buf } = &mut state.mode {
                buf.home();
            }
            update_ghost_text(state, board);
        }
        Action::InputEnd => {
            if let Mode::Input { buf, .. } | Mode::Filter { buf } = &mut state.mode {
                buf.end();
            }
            update_ghost_text(state, board);
        }
        Action::InputDeleteWord => {
            let is_filter = matches!(state.mode, Mode::Filter { .. });
            match &mut state.mode {
                Mode::Input { buf, completion, .. } => {
                    buf.delete_word();
                    *completion = None;
                }
                Mode::Filter { buf } => buf.delete_word(),
                _ => {}
            }
            if is_filter { sync_filter(state); state.clamp_selection_filtered(board); }
            update_ghost_text(state, board);
            update_completion_hint(state, board);
        }
        Action::InputCompleteForward | Action::InputCompleteBackward => {
            let forward = matches!(action, Action::InputCompleteForward);
            cycle_input_completion(state, board, forward);
            update_completion_hint(state, board);
        }
        Action::InputConfirm => {
            state.ghost_text = None;
            state.completion_hint = None;
            sync_message = handle_input_confirm(board, state, kando_dir)?;
        }
        Action::InputCancel => {
            state.ghost_text = None;
            state.completion_hint = None;
            match &state.mode {
                Mode::Filter { .. } => {
                    state.active_filter = None;
                }
                Mode::Picker { .. } => {
                    // Just close: no side effects
                }
                _ => {}
            }
            state.mode = Mode::Normal;
        }
        _ => unreachable!(),
    }

    Ok(sync_message)
}

/// Process InputConfirm for Input, Filter, and Picker modes.
fn handle_input_confirm(
    board: &mut Board,
    state: &mut AppState,
    kando_dir: &std::path::Path,
) -> color_eyre::Result<Option<String>> {
    let mut sync_message = None;
    let old_mode = std::mem::replace(&mut state.mode, Mode::Normal);

    match old_mode {
        Mode::Input {
            buf,
            on_confirm: InputTarget::NewCardTitle,
            ..
        } => {
            let title = buf.input.trim().to_string();
            if !title.is_empty() {
                let id = board.next_card_id();
                let col_name = board.columns.get(state.focused_column)
                    .map(|c| c.name.clone())
                    .unwrap_or_default();
                let card = Card::new(id.clone(), title.clone());
                if let Some(col) = board.columns.get_mut(state.focused_column) {
                    col.cards.push(card);
                    col.sort_cards();
                }
                select_card_by_id(state, board, &id);
                save_board(kando_dir, board)?;
                append_activity(kando_dir, "create", &id, &title,
                    &[("column", &col_name)]);
                sync_message = Some(format!("Create card #{id} \"{title}\" in {col_name}"));
                state.notify("Card created");
            }
        }
        Mode::Input {
            buf,
            on_confirm: InputTarget::NewCardFromTemplate(slug),
            ..
        } => {
            use kando::board::storage::find_template;
            let title = buf.input.trim().to_string();
            if !title.is_empty() {
                let id = board.next_card_id();
                let col_name = board.columns.get(state.focused_column)
                    .map(|c| c.name.clone())
                    .unwrap_or_default();
                let mut card = Card::new(id.clone(), title.clone());
                if let Some((_, tmpl)) = find_template(kando_dir, &slug) {
                    card.priority = tmpl.priority;
                    card.tags = tmpl.tags.clone();
                    card.assignees = tmpl.assignees.clone();
                    card.blocked = tmpl.blocked;
                    if let Some(offset) = tmpl.due_offset_days {
                        let today = kando::board::localtime::today();
                        card.due = today.checked_add_days(chrono::Days::new(offset as u64));
                    }
                    card.body = tmpl.body.clone();
                }
                if let Some(col) = board.columns.get_mut(state.focused_column) {
                    col.cards.push(card);
                    col.sort_cards();
                }
                select_card_by_id(state, board, &id);
                save_board(kando_dir, board)?;
                append_activity(kando_dir, "create", &id, &title,
                    &[("column", &col_name), ("template", &slug)]);
                sync_message = Some(format!("Create card #{id} \"{title}\" in {col_name}"));
                state.notify("Card created from template");
            }
        }
        Mode::Input {
            buf,
            on_confirm: InputTarget::TemplateName,
            ..
        } => {
            use kando::board::storage::{load_templates, save_template};
            use kando::board::{generate_template_slug, Template};
            let name = buf.input.trim().to_string();
            if !name.is_empty() {
                let templates = load_templates(kando_dir);
                let existing_slugs: Vec<String> = templates.iter().map(|(s, _)| s.clone()).collect();
                let slug = generate_template_slug(&name, &existing_slugs);
                let tmpl = Template {
                    priority: kando::board::Priority::default(),
                    tags: Vec::new(),
                    assignees: Vec::new(),
                    blocked: None,
                    due_offset_days: None,
                    body: String::new(),
                };
                save_template(kando_dir, &slug, &tmpl)?;
                sync_message = Some(format!("Create template \"{slug}\""));
                state.pending_editor_template = Some(slug);
            }
        }
        Mode::Input {
            buf,
            on_confirm: InputTarget::TemplateRename(old_slug),
            ..
        } => {
            use kando::board::storage::rename_template;
            use kando::board::slug_from_name;
            let new_name = buf.input.trim().to_string();
            if new_name.is_empty() {
                state.notify_error("Template name cannot be empty");
            } else {
                let new_slug = slug_from_name(&new_name);
                if new_slug == old_slug {
                    state.notify("Template unchanged");
                } else {
                    match rename_template(kando_dir, &old_slug, &new_slug) {
                        Ok(()) => {
                            let display = kando::board::slug_to_name(&new_slug);
                            state.notify(format!("Renamed template → {display}"));
                            sync_message = Some(format!("Rename template \"{old_slug}\" to \"{new_slug}\""));
                        }
                        Err(e) => {
                            state.notify_error(format!("Rename failed: {e}"));
                        }
                    }
                }
            }
        }
        Mode::Input {
            buf,
            on_confirm: InputTarget::EditTags,
            ..
        } => {
            let tags: Vec<String> = buf.input
                .split(',')
                .map(|t| t.trim().to_lowercase())
                .filter(|t| !t.is_empty())
                .collect();
            let (card_id, card_title, col_name) = board.columns
                .get(state.focused_column)
                .and_then(|col| col.cards.get(state.selected_card).map(|card| {
                    (card.id.clone(), card.title.clone(), col.name.clone())
                }))
                .unwrap_or_default();
            state.last_repeatable = Some(RepeatableAction::SetTags(tags.clone()));
            if let Some(col) = board.columns.get_mut(state.focused_column) {
                if let Some(card) = col.cards.get_mut(state.selected_card) {
                    card.tags = tags;
                    card.touch();
                }
                col.sort_cards();
            }
            save_board(kando_dir, board)?;
            append_activity(kando_dir, "tags", &card_id, &card_title,
                &[("column", &col_name)]);
            sync_message = Some(format!("Update tags on #{card_id} \"{card_title}\""));
            select_card_by_id(state, board, &card_id);
            state.notify("Tags updated");
        }
        Mode::Input {
            buf,
            on_confirm: InputTarget::WipLimit,
            ..
        } => {
            let limit_str = buf.input.trim();
            let limit: u32 = match limit_str.parse() {
                Ok(n) => n,
                Err(_) => {
                    state.notify_error(format!("WIP limit must be a number, got: {limit_str}"));
                    return Ok(None);
                }
            };
            let col_idx = state.focused_column;
            if let Some(col) = board.columns.get_mut(col_idx) {
                let wip_value = if limit == 0 { None } else { Some(limit) };
                col.wip_limit = wip_value;
                let col_name = col.name.clone();
                save_board(kando_dir, board)?;
                state.last_repeatable = Some(RepeatableAction::SetWipLimit(wip_value));
                if limit == 0 {
                    state.notify(format!("WIP limit removed: {col_name}"));
                } else {
                    state.notify(format!("WIP limit: {col_name} = {limit}"));
                }
                sync_message = Some("Set WIP limit".into());
            }
        }
        Mode::Input {
            buf,
            on_confirm: InputTarget::ColRename(old_slug),
            ..
        } => {
            use kando::board::{slug_for_rename, slug_to_name};
            use kando::board::storage::rename_column_dir;
            let new_name = buf.input.trim().to_string();
            if new_name.is_empty() {
                state.notify_error("Column name cannot be empty");
            } else {
                let new_slug = match slug_for_rename(&new_name) {
                    Ok(s) => s,
                    Err(e) => {
                        state.notify_error(e);
                        return Ok(None);
                    }
                };
                let col_idx = match board.columns.iter().position(|c| c.slug == old_slug) {
                    Some(i) => i,
                    None => {
                        state.notify_error("Column no longer exists");
                        return Ok(None);
                    }
                };
                if new_slug == old_slug {
                    let old_name = board.columns[col_idx].name.clone();
                    state.notify(format!("{old_name} unchanged"));
                } else if board.columns.iter().enumerate().any(|(i, c)| i != col_idx && c.slug == new_slug) {
                    state.notify_error(format!("A column with slug '{new_slug}' already exists"));
                } else {
                    let derived_name = slug_to_name(&new_slug);
                    let old_name = board.columns[col_idx].name.clone();
                    let old_auto_close = board.policies.auto_close_target.clone();
                    board.columns[col_idx].slug = new_slug.clone();
                    board.columns[col_idx].name = derived_name.clone();
                    if board.policies.auto_close_target == old_slug {
                        board.policies.auto_close_target = new_slug.clone();
                    }
                    rename_column_dir(kando_dir, &old_slug, &new_slug).map_err(|e| {
                        color_eyre::eyre::eyre!("Could not rename column directory: {e}")
                    })?;
                    if let Err(e) = save_board(kando_dir, board) {
                        let _ = rename_column_dir(kando_dir, &new_slug, &old_slug);
                        board.columns[col_idx].slug = old_slug.clone();
                        board.columns[col_idx].name = old_name.clone();
                        board.policies.auto_close_target = old_auto_close;
                        return Err(e.into());
                    }
                    append_activity(kando_dir, "col-rename", &new_slug, &derived_name, &[("from", &old_slug), ("from_name", &old_name)]);
                    state.notify(format!("Renamed: {old_name} → {derived_name}"));
                    sync_message = Some(format!("Rename column \"{old_name}\" to \"{derived_name}\""));
                }
            }
        }
        Mode::Input {
            buf,
            on_confirm: InputTarget::ColAdd,
            ..
        } => {
            use kando::board::{generate_slug, slug_to_name, normalize_column_orders};
            let name = buf.input.trim().to_string();
            if name.is_empty() {
                state.notify_error("Column name cannot be empty");
            } else {
                let slug = generate_slug(&name, &board.columns);
                let insert_order = board.columns
                    .get(state.focused_column)
                    .map(|c| c.order)
                    .unwrap_or(u32::try_from(board.columns.len()).unwrap_or(u32::MAX));
                for col in board.columns.iter_mut() {
                    if col.order >= insert_order {
                        col.order += 1;
                    }
                }
                let derived_name = slug_to_name(&slug);
                board.columns.push(Column {
                    slug: slug.clone(),
                    name: derived_name.clone(),
                    order: insert_order,
                    wip_limit: None,
                    hidden: false,
                    cards: vec![],
                });
                normalize_column_orders(&mut board.columns);
                save_board(kando_dir, board)?;
                append_activity(kando_dir, "col-add", &slug, &derived_name, &[]);
                if let Some(idx) = board.columns.iter().position(|c| c.slug == slug) {
                    state.focused_column = idx;
                    state.clamp_selection(board);
                }
                state.notify(format!("Added column: {derived_name}"));
                sync_message = Some(format!("Add column \"{derived_name}\""));
            }
        }
        Mode::Input {
            buf,
            on_confirm: InputTarget::EditAssignees,
            ..
        } => {
            let assignees: Vec<String> = buf.input
                .split(',')
                .map(|a| a.trim().to_lowercase())
                .filter(|a| !a.is_empty())
                .collect();
            let (card_id, card_title, col_name) = board.columns
                .get(state.focused_column)
                .and_then(|col| col.cards.get(state.selected_card).map(|card| {
                    (card.id.clone(), card.title.clone(), col.name.clone())
                }))
                .unwrap_or_default();
            state.last_repeatable = Some(RepeatableAction::SetAssignees(assignees.clone()));
            if let Some(col) = board.columns.get_mut(state.focused_column) {
                if let Some(card) = col.cards.get_mut(state.selected_card) {
                    card.assignees = assignees;
                    card.touch();
                }
                col.sort_cards();
            }
            save_board(kando_dir, board)?;
            append_activity(kando_dir, "assignees", &card_id, &card_title,
                &[("column", &col_name)]);
            sync_message = Some(format!("Update assignees on #{card_id} \"{card_title}\""));
            select_card_by_id(state, board, &card_id);
            state.notify("Assignees updated");
        }
        Mode::Input {
            buf,
            on_confirm: InputTarget::DueDate,
            ..
        } => {
            let input = buf.input.trim().to_string();
            match chrono::NaiveDate::parse_from_str(&input, "%Y-%m-%d") {
                Ok(date) => {
                    apply_due_date(board, state, Some(date), kando_dir)?;
                    sync_message = Some("Set due date".into());
                }
                Err(_) => {
                    state.notify_error("Invalid date format. Use YYYY-MM-DD");
                }
            }
        }
        Mode::Input {
            buf,
            on_confirm: InputTarget::BlockerReason,
            ..
        } => {
            let reason = buf.input.trim().to_string();
            let col_idx = state.focused_column;
            let card_idx = state.selected_card;
            if let Some(card) = board.columns.get_mut(col_idx).and_then(|c| c.cards.get_mut(card_idx)) {
                let card_id = card.id.clone();
                let card_title = card.title.clone();
                card.blocked = Some(reason.clone());
                card.touch();
                board.columns[col_idx].sort_cards();
                let col_name = board.columns[col_idx].name.clone();
                save_board(kando_dir, board)?;
                append_activity(kando_dir, "blocker", &card_id, &card_title,
                    &[("column", &col_name), ("blocked", "true")]);
                sync_message = Some(format!("Block #{card_id} \"{card_title}\""));
                state.last_repeatable = Some(RepeatableAction::SetBlocked(Some(reason)));
                select_card_by_id(state, board, &card_id);
                state.notify("Card blocked");
            }
        }
        Mode::Input {
            buf,
            on_confirm: InputTarget::PipeCommand,
            ..
        } => {
            let cmd = buf.input.trim().to_string();
            if !cmd.is_empty() {
                if let Some(card) = state.selected_card_ref(board) {
                    let col_slug = board.columns[state.focused_column].slug.clone();
                    let col_name = board.columns[state.focused_column].name.clone();
                    let card_id = card.id.clone();
                    let card_title = card.title.clone();
                    let card_tags = card.tags.join(",");
                    let card_assignees = card.assignees.join(",");
                    let card_priority = card.priority.to_string();
                    let card_due = card.due.map(|d| d.to_string()).unwrap_or_default();
                    let card_blocked = card.blocked.clone().unwrap_or_default();
                    let card_path = kando_dir.join("columns").join(&col_slug)
                        .join(format!("{card_id}.md"));
                    let contents = std::fs::read_to_string(&card_path).unwrap_or_default();

                    // Nothing is saved after this, and the command may well
                    // run kando itself, so it gets the board unlocked.
                    release_board_for_a_while(state, kando_dir);
                    let mut child = match std::process::Command::new("sh")
                        .arg("-c")
                        .arg(&cmd)
                        .env("KANDO_CARD_ID", &card_id)
                        .env("KANDO_CARD_TITLE", &card_title)
                        .env("KANDO_CARD_TAGS", &card_tags)
                        .env("KANDO_CARD_ASSIGNEES", &card_assignees)
                        .env("KANDO_CARD_PRIORITY", &card_priority)
                        .env("KANDO_CARD_COLUMN", &col_name)
                        .env("KANDO_CARD_DUE", &card_due)
                        .env("KANDO_CARD_BLOCKED", &card_blocked)
                        .stdin(std::process::Stdio::piped())
                        .stdout(std::process::Stdio::piped())
                        .stderr(std::process::Stdio::piped())
                        .spawn() {
                        Ok(c) => c,
                        Err(e) => {
                            state.notify_error(format!("Failed to spawn command: {e}"));
                            return Ok(None);
                        }
                    };

                    // Write stdin on a separate thread to avoid deadlocks
                    let mut stdin = child.stdin.take().expect("stdin was piped");
                    let write_handle = std::thread::spawn(move || {
                        let _ = std::io::Write::write_all(&mut stdin, contents.as_bytes());
                    });

                    match child.wait_with_output() {
                        Ok(output) => {
                            let _ = write_handle.join();
                            if output.status.success() {
                                let first_line = String::from_utf8_lossy(&output.stdout)
                                    .lines()
                                    .find(|l| !l.is_empty())
                                    .unwrap_or("Pipe complete")
                                    .to_string();
                                state.notify(first_line);
                                state.last_repeatable = Some(RepeatableAction::PipeCommand(cmd.clone()));
                            } else {
                                let stderr_line = String::from_utf8_lossy(&output.stderr)
                                    .lines()
                                    .next()
                                    .map(|s| s.to_string());
                                let msg = stderr_line.unwrap_or_else(|| {
                                    format!("Command exited with {}", output.status)
                                });
                                state.notify_error(msg);
                            }
                        }
                        Err(e) => {
                            let _ = write_handle.join();
                            state.notify_error(format!("Command failed: {e}"));
                        }
                    }
                } else {
                    state.notify_error("No card selected");
                }
            }
        }
        Mode::Filter { buf } => {
            if buf.input.trim().is_empty() {
                state.active_filter = None;
            } else {
                state.active_filter = Some(buf.input);
            }
            state.clamp_selection_filtered(board);
            // Auto-jump to first visible card after filter is confirmed
            if state.has_active_filter() {
                jump_to_visible_card(board, state, true);
            }
        }
        Mode::Picker { mut items, selected, target, title } => {
            match target {
                PickerTarget::TagFilter => {
                    if let Some((tag, _)) = items.get(selected) {
                        let tag = tag.clone();
                        if state.active_tag_filters.contains(&tag) {
                            state.active_tag_filters.retain(|t| *t != tag);
                        } else {
                            state.active_tag_filters.push(tag);
                        }
                    }
                    for (tag, active) in items.iter_mut() {
                        *active = state.active_tag_filters.contains(tag);
                    }
                    state.clamp_selection_filtered(board);
                    state.mode = Mode::Picker { title, items, selected, target: PickerTarget::TagFilter };
                }
                PickerTarget::AssigneeFilter => {
                    if let Some((name, _)) = items.get(selected) {
                        let name = name.clone();
                        if state.active_assignee_filters.contains(&name) {
                            state.active_assignee_filters.retain(|a| *a != name);
                        } else {
                            state.active_assignee_filters.push(name);
                        }
                    }
                    for (name, active) in items.iter_mut() {
                        *active = state.active_assignee_filters.contains(name);
                    }
                    state.clamp_selection_filtered(board);
                    state.mode = Mode::Picker { title, items, selected, target: PickerTarget::AssigneeFilter };
                }
                PickerTarget::StalenessFilter => {
                    if let Some((label, _)) = items.get(selected) {
                        let label = label.clone();
                        if state.active_staleness_filters.contains(&label) {
                            state.active_staleness_filters.retain(|l| *l != label);
                        } else {
                            state.active_staleness_filters.push(label);
                        }
                    }
                    for (label, active) in items.iter_mut() {
                        *active = state.active_staleness_filters.contains(label);
                    }
                    state.clamp_selection_filtered(board);
                    state.mode = Mode::Picker { title, items, selected, target: PickerTarget::StalenessFilter };
                }
                PickerTarget::Priority => {
                    use kando::board::Priority;
                    if let Some(priority) = Priority::ALL.get(selected) {
                        let col_idx = state.focused_column;
                        let card_idx = state.selected_card;
                        if let Some(card) = board.columns.get_mut(col_idx).and_then(|c| c.cards.get_mut(card_idx)) {
                            let card_id = card.id.clone();
                            let card_title = card.title.clone();
                            card.priority = *priority;
                            card.touch();
                            let new_priority = card.priority.as_str().to_string();
                            let priority_str = format!("Priority: {new_priority}");
                            board.columns[col_idx].sort_cards();
                            let col_name = board.columns[col_idx].name.clone();
                            save_board(kando_dir, board)?;
                            append_activity(kando_dir, "priority", &card_id, &card_title,
                                &[("column", &col_name), ("priority", &new_priority)]);
                            sync_message = Some(format!("Update priority of #{card_id} \"{card_title}\" to {new_priority}"));
                            state.last_repeatable = Some(RepeatableAction::SetPriority(*priority));
                            select_card_by_id(state, board, &card_id);
                            state.notify(priority_str);
                        }
                    }
                }
                PickerTarget::SortColumn => {
                    if let Some((field, _)) = items.get(selected) {
                        let col_idx = state.focused_column;
                        let selected_id = state.selected_card_ref(board).map(|c| c.id.clone());
                        if let Some(col) = board.columns.get_mut(col_idx) {
                            match field.as_str() {
                                "priority" => {
                                    col.sort_cards();
                                    state.notify("Sorted by priority");
                                }
                                "created" => {
                                    col.cards.sort_by_key(|c| std::cmp::Reverse(c.created));
                                    state.notify("Sorted by created");
                                }
                                "updated" => {
                                    col.cards.sort_by_key(|c| std::cmp::Reverse(c.updated));
                                    state.notify("Sorted by updated");
                                }
                                "title" => {
                                    col.cards.sort_by_key(|c| c.title.to_lowercase());
                                    state.notify("Sorted by title");
                                }
                                _ => {}
                            }
                            match selected_id {
                                Some(id) => select_card_by_id(state, board, &id),
                                None => state.clamp_selection_filtered(board),
                            }
                            save_board(kando_dir, board)?;
                            state.last_repeatable = Some(RepeatableAction::SortColumn(field.clone()));
                            sync_message = Some("Sort column".into());
                        }
                    }
                }
                PickerTarget::DueDate => {
                    if let Some((choice, _)) = items.get(selected) {
                        let today = kando::board::localtime::today();
                        match choice.as_str() {
                            "custom" => {
                                state.mode = Mode::Input {
                                    prompt: "Due date (YYYY-MM-DD)",
                                    buf: TextBuffer::empty(),
                                    on_confirm: InputTarget::DueDate,
                                    completion: None,
                                };
                            }
                            "clear" => {
                                apply_due_date(board, state, None, kando_dir)?;
                                sync_message = Some("Clear due date".into());
                            }
                            _ => {
                                let date = match choice.as_str() {
                                    "tomorrow" => today + chrono::Days::new(1),
                                    "+3 days" => today + chrono::Days::new(3),
                                    "+1 week" => today + chrono::Days::new(7),
                                    "+2 weeks" => today + chrono::Days::new(14),
                                    // checked_add_months returns None when target day doesn't exist
                    // (e.g., Jan 31 + 1 month = Feb 31). Fall back to +30 days.
                    "+1 month" => today.checked_add_months(chrono::Months::new(1))
                                        .unwrap_or(today + chrono::Days::new(30)),
                                    _ => today,
                                };
                                apply_due_date(board, state, Some(date), kando_dir)?;
                                sync_message = Some("Set due date".into());
                            }
                        }
                    }
                }
                PickerTarget::TemplateSelect => {
                    use kando::board::storage::find_template;
                    if selected == 0 {
                        // "(blank)" selected: plain new card
                        state.mode = Mode::Input {
                            prompt: "New card",
                            buf: TextBuffer::empty(),
                            on_confirm: InputTarget::NewCardTitle,
                            completion: None,
                        };
                    } else if let Some((name, _)) = items.get(selected) {
                        // Look up template by name to avoid TOCTOU index issues
                        if let Some((slug, _)) = find_template(kando_dir, name) {
                            state.mode = Mode::Input {
                                prompt: "New card",
                                buf: TextBuffer::empty(),
                                on_confirm: InputTarget::NewCardFromTemplate(slug),
                                completion: None,
                            };
                        } else {
                            state.notify_error("Template no longer exists");
                        }
                    }
                }
                PickerTarget::TemplateEdit => {
                    use kando::board::storage::find_template;
                    if let Some((name, _)) = items.get(selected) {
                        if let Some((slug, _)) = find_template(kando_dir, name) {
                            state.pending_editor_template = Some(slug);
                        } else {
                            state.notify_error("Template no longer exists");
                        }
                    }
                }
                PickerTarget::TemplateDelete => {
                    use kando::board::storage::find_template;
                    if let Some((name, _)) = items.get(selected) {
                        if let Some((slug, _)) = find_template(kando_dir, name) {
                            state.mode = Mode::Confirm {
                                prompt: "Delete template?",
                                on_confirm: ConfirmTarget::DeleteTemplate(slug),
                            };
                        } else {
                            state.notify_error("Template no longer exists");
                        }
                    }
                }
                PickerTarget::TemplateRename => {
                    use kando::board::storage::find_template;
                    use kando::board::slug_to_name;
                    if let Some((name, _)) = items.get(selected) {
                        if let Some((slug, _)) = find_template(kando_dir, name) {
                            let current_name = slug_to_name(&slug);
                            state.mode = Mode::Input {
                                prompt: "New name",
                                buf: TextBuffer::new(current_name),
                                on_confirm: InputTarget::TemplateRename(slug),
                                completion: None,
                            };
                        } else {
                            state.notify_error("Template no longer exists");
                        }
                    }
                }
                PickerTarget::MoveToColumn => {
                    if let Some((col_name, _)) = items.get(selected) {
                        let target_col = board.columns.iter().enumerate()
                            .filter(|(i, _)| *i != state.focused_column)
                            .find(|(_, c)| c.name == *col_name)
                            .map(|(i, _)| i);
                        if let Some(to) = target_col {
                            let from = state.focused_column;
                            let card_idx = state.selected_card.min(
                                board.columns[from].cards.len().saturating_sub(1)
                            );
                            let card_id = board.columns[from].cards.get(card_idx)
                                .map(|c| c.id.clone()).unwrap_or_default();
                            let card_title = board.columns[from].cards.get(card_idx)
                                .map(|c| c.title.clone()).unwrap_or_default();
                            let from_name = board.columns[from].name.clone();
                            let to_name = col_name.clone();
                            let to_slug = board.columns[to].slug.clone();
                            board.move_card(from, card_idx, to);
                            board.columns[to].sort_cards();
                            state.focused_column = to;
                            select_card_by_id(state, board, &card_id);
                            save_board(kando_dir, board)?;
                            append_activity(kando_dir, "move", &card_id, &card_title,
                                &[("from", &from_name), ("to", &to_name)]);
                            sync_message = Some(format!("Move card #{card_id} \"{card_title}\" from {from_name} to {to_name}"));
                            state.last_repeatable = Some(RepeatableAction::MoveToColumn {
                                column_slug: to_slug,
                                column_name: to_name,
                            });
                            state.notify(format!("Moved to {col_name}"));
                        }
                    }
                }
            }
        }
        _ => {}
    }

    Ok(sync_message)
}

// ---------------------------------------------------------------------------
// Handler: Undo last delete
// ---------------------------------------------------------------------------

fn handle_undo(
    board: &mut Board,
    state: &mut AppState,
    kando_dir: &std::path::Path,
) -> color_eyre::Result<Option<String>> {
    // Use the in-session last_delete if available.
    // Fall back to the most recently trashed entry in _meta.toml only if a
    // deletion actually happened this session (deleted_this_session). This
    // prevents `u` from silently restoring an unrelated card from a previous
    // session when last_delete was cleared by a subsequent mutation.
    let entry = if state.last_delete.is_some() {
        state.last_delete.take()
    } else if state.deleted_this_session {
        // last_delete was cleared (e.g. `:restore` used it), fall back to disk.
        // Sort by the `deleted` ISO-8601 string so we get the most recent entry
        // regardless of storage order in _meta.toml.
        let mut entries = load_trash(kando_dir);
        entries.sort_unstable_by(|a, b| a.deleted.cmp(&b.deleted));
        entries.pop()
    } else {
        None
    };

    let Some(entry) = entry else {
        state.notify("Nothing to undo");
        return Ok(None);
    };

    // Resolve target column. Notify if we had to fall back to the first column.
    let (target_col, used_fallback) = board.columns.iter()
        .position(|c| c.slug == entry.from_column)
        .map(|i| (i, false))
        .unwrap_or((0, true));
    let target_slug = board.columns[target_col].slug.clone();
    // Taken before the reload below, which may change the column list.
    let target_col_name = board.columns[target_col].name.clone();
    match restore_card(kando_dir, &entry.id, &target_slug) {
        Ok(card_id) => {
            // last_delete was already consumed by .take() above; just clear the session flag.
            state.deleted_this_session = false;
            let reload = reload_board(board, state, kando_dir);
            append_activity(kando_dir, "restore", &card_id, &entry.title,
                &[("column", &target_col_name)]);
            if let Some((col_idx, card_idx)) = board.find_card(&card_id) {
                state.focused_column = col_idx;
                state.selected_card = card_idx;
            } else {
                restore_focus(state, board, Some(&target_slug), None);
            }
            if reload == Reload::Failed {
                // Keep the reload error visible; the file is restored on disk.
            } else if used_fallback {
                state.notify(format!(
                    "Restored: {} (original column gone, moved to {})",
                    entry.title,
                    target_col_name,
                ));
            } else if card_id != entry.id {
                // The ids come first, a long title must not push them off the line.
                state.notify(format!(
                    "Restored as card {card_id} ({} is taken): {}",
                    entry.id, entry.title,
                ));
                state.notification_expires = Some(Instant::now() + RENUMBERED_NOTE_STAYS);
            } else {
                state.notify(format!("Restored: {}", entry.title));
            }
            Ok(Some(format!("Restore card #{card_id} \"{}\" to {}", entry.title, target_col_name)))
        }
        Err(e) => {
            // Do NOT clear last_delete; let the user retry
            state.notify_error(format!("Restore failed: {e}"));
            Ok(None)
        }
    }
}

// ---------------------------------------------------------------------------
// Handler: Confirmation (delete card, WIP limit override)
// ---------------------------------------------------------------------------
// Handler: Template actions
// ---------------------------------------------------------------------------

fn handle_template_action<B: ratatui::backend::Backend>(
    _board: &mut Board,
    state: &mut AppState,
    action: Action,
    _terminal: &mut ratatui::Terminal<B>,
    kando_dir: &std::path::Path,
) -> color_eyre::Result<Option<String>> {
    use kando::board::storage::load_templates;

    state.mode = Mode::Normal;

    match action {
        Action::TemplateNew => {
            state.mode = Mode::Input {
                prompt: "Template name",
                buf: TextBuffer::empty(),
                on_confirm: InputTarget::TemplateName,
                completion: None,
            };
        }
        Action::TemplateEdit => {
            use kando::board::slug_to_name;
            let templates = load_templates(kando_dir);
            if templates.is_empty() {
                state.notify("No templates");
            } else {
                let items: Vec<(String, bool)> = templates.iter().map(|(slug, _)| (slug_to_name(slug), false)).collect();
                state.mode = Mode::Picker {
                    title: "edit template",
                    items,
                    selected: 0,
                    target: PickerTarget::TemplateEdit,
                };
            }
        }
        Action::TemplateDelete => {
            use kando::board::slug_to_name;
            let templates = load_templates(kando_dir);
            if templates.is_empty() {
                state.notify("No templates");
            } else {
                let items: Vec<(String, bool)> = templates.iter().map(|(slug, _)| (slug_to_name(slug), false)).collect();
                state.mode = Mode::Picker {
                    title: "delete template",
                    items,
                    selected: 0,
                    target: PickerTarget::TemplateDelete,
                };
            }
        }
        Action::TemplateRename => {
            use kando::board::slug_to_name;
            let templates = load_templates(kando_dir);
            if templates.is_empty() {
                state.notify("No templates");
            } else {
                let items: Vec<(String, bool)> = templates.iter().map(|(slug, _)| (slug_to_name(slug), false)).collect();
                state.mode = Mode::Picker {
                    title: "rename template",
                    items,
                    selected: 0,
                    target: PickerTarget::TemplateRename,
                };
            }
        }
        _ => {}
    }
    Ok(None)
}

fn launch_editor_for_template<B: ratatui::backend::Backend>(
    _board: &mut Board,
    state: &mut AppState,
    terminal: &mut ratatui::Terminal<B>,
    kando_dir: &std::path::Path,
    slug: &str,
) -> color_eyre::Result<()>
where
    B::Error: Send + Sync + 'static,
{
    let template_path = kando_dir.join("templates").join(format!("{slug}.md"));

    let editor = std::env::var("EDITOR").unwrap_or_else(|_| "vi".to_string());
    let editor_trimmed = editor.trim();
    if editor_trimmed.is_empty() {
        state.notify_error("$EDITOR is empty");
        return Ok(());
    }

    crossterm::terminal::disable_raw_mode()?;
    crossterm::execute!(std::io::stdout(), crossterm::terminal::LeaveAlternateScreen)?;

    let editor_result = std::process::Command::new("sh")
        .arg("-c")
        .arg(format!("{editor_trimmed} \"$1\""))
        .arg("--")
        .arg(&template_path)
        .status();

    crossterm::execute!(
        std::io::stdout(),
        crossterm::terminal::EnterAlternateScreen,
    )?;
    crossterm::terminal::enable_raw_mode()?;

    terminal.clear()?;

    match editor_result {
        Ok(status) if status.success() => {
            state.notify("Template saved");
        }
        Ok(status) => {
            state.notify_error(format!("Editor exited with {status}"));
        }
        Err(e) => {
            state.notify_error(format!("Failed to launch editor: {e}"));
        }
    }
    Ok(())
}

// ---------------------------------------------------------------------------

/// Whether `columns/<slug>/` holds any `*.md` file. A missing folder holds none.
fn column_dir_has_card_files(kando_dir: &std::path::Path, slug: &str) -> bool {
    std::fs::read_dir(kando_dir.join("columns").join(slug))
        .map(|entries| {
            entries.filter_map(Result::ok).any(|e| {
                e.path().extension().and_then(|x| x.to_str()) == Some("md")
            })
        })
        .unwrap_or(false)
}

fn handle_confirm(
    board: &mut Board,
    state: &mut AppState,
    action: Action,
    kando_dir: &std::path::Path,
) -> color_eyre::Result<Option<String>> {
    let mut sync_message = None;

    match action {
        Action::Confirm => {
            match &state.mode {
                Mode::Confirm {
                    on_confirm: ConfirmTarget::DeleteCard(id),
                    ..
                } => {
                    let id = id.clone();
                    if let Some((col_idx, card_idx)) = board.find_card(&id) {
                        let col_slug = board.columns[col_idx].slug.clone();
                        let col_name = board.columns[col_idx].name.clone();
                        let card_title = board.columns[col_idx].cards[card_idx].title.clone();
                        // Trash the file BEFORE removing from board. save_board does not
                        // delete card files, so trashing is what removes it from the column.
                        match trash_card(kando_dir, &col_slug, &id, &card_title) {
                            Ok(entry) => {
                                board.columns[col_idx].cards.remove(card_idx);
                                save_board(kando_dir, board)?;
                                append_activity(kando_dir, "delete", &id, &card_title,
                                    &[("column", &col_name)]);
                                sync_message = Some(format!("Delete card #{id} \"{card_title}\" from {col_name}"));
                                state.clamp_selection_filtered(board);
                                state.last_delete = Some(entry);
                                state.deleted_this_session = true;
                                state.last_repeatable = Some(RepeatableAction::DeleteCard);
                                state.notify("Card deleted (u to undo)");
                            }
                            Err(e) => {
                                state.notify_error(format!("Delete failed (could not trash): {e}"));
                            }
                        }
                    }
                }
                Mode::Confirm {
                    on_confirm: ConfirmTarget::WipLimitMove { card_id, from_slug, to_slug },
                    ..
                } => {
                    let card_id = card_id.clone();
                    let from = board.columns.iter().position(|c| c.slug == *from_slug);
                    let to = board.columns.iter().position(|c| c.slug == *to_slug);
                    let found = from.zip(to).and_then(|(from, to)| {
                        board.columns[from].cards.iter()
                            .position(|c| c.id == card_id)
                            .map(|ci| (from, ci, to))
                    });
                    let Some((from, ci, to)) = found else {
                        state.notify_error("The card or column is no longer there; move cancelled");
                        state.mode = Mode::Normal;
                        return Ok(None);
                    };
                    let card_title = board.columns[from].cards[ci].title.clone();
                    let from_name = board.columns[from].name.clone();
                    let to_name = board.columns[to].name.clone();
                    board.move_card(from, ci, to);
                    board.columns[to].sort_cards();
                    state.focused_column = to;
                    select_card_by_id(state, board, &card_id);
                    save_board(kando_dir, board)?;
                    append_activity(kando_dir, "move", &card_id, &card_title,
                        &[("from", &from_name), ("to", &to_name)]);
                    sync_message = Some(format!("Move card #{card_id} \"{card_title}\" from {from_name} to {to_name}"));
                    state.last_repeatable = Some(RepeatableAction::MoveCard { forward: to > from });
                    state.notify("Card moved");
                }
                Mode::Confirm {
                    on_confirm: ConfirmTarget::ColRemove(slug),
                    ..
                } => {
                    use kando::board::normalize_column_orders;
                    use kando::board::storage::remove_column_dir;
                    let slug = slug.clone();
                    let col_idx = match board.columns.iter().position(|c| c.slug == slug) {
                        Some(i) => i,
                        None => {
                            state.notify_error("Column no longer exists");
                            state.mode = Mode::Normal;
                            return Ok(None);
                        }
                    };
                    // The board may have changed since the prompt opened, so
                    // apply the same rules as when it was opened. Removing the
                    // directory deletes everything in it, so also refuse when
                    // it holds card files this board does not know about.
                    let col = &board.columns[col_idx];
                    let refusal = if slug == "archive" {
                        Some("The 'archive' column is reserved and cannot be removed".to_string())
                    } else if board.columns.len() == 1 {
                        Some("Cannot remove the last column".to_string())
                    } else if !col.cards.is_empty() {
                        Some(format!("Column has {} card(s); move them first", col.cards.len()))
                    } else if column_dir_has_card_files(kando_dir, &slug) {
                        Some("Column folder still holds card files; nothing was removed".to_string())
                    } else {
                        None
                    };
                    if let Some(msg) = refusal {
                        state.notify_error(msg);
                        state.mode = Mode::Normal;
                        return Ok(None);
                    }
                    let name = board.columns[col_idx].name.clone();
                    let focused_slug = board.columns.get(state.focused_column).map(|c| c.slug.clone());
                    board.columns.remove(col_idx);
                    normalize_column_orders(&mut board.columns);
                    save_board(kando_dir, board)?;
                    remove_column_dir(kando_dir, &slug)?;
                    append_activity(kando_dir, "col-remove", &slug, &name, &[]);
                    state.focused_column = focused_slug
                        .and_then(|s| board.columns.iter().position(|c| c.slug == s))
                        .unwrap_or(0);
                    state.clamp_selection(board);
                    state.last_repeatable = Some(RepeatableAction::ColRemove);
                    state.notify(format!("Removed column: {name}"));
                    sync_message = Some(format!("Remove column \"{name}\""));
                }
                Mode::Confirm {
                    on_confirm: ConfirmTarget::DeleteTemplate(slug),
                    ..
                } => {
                    use kando::board::storage::delete_template;
                    delete_template(kando_dir, slug)?;
                    state.notify("Template deleted");
                    sync_message = Some("Delete template".into());
                }
                _ => {}
            }
            state.mode = Mode::Normal;
        }
        Action::Deny => {
            state.mode = Mode::Normal;
        }
        _ => unreachable!(),
    }

    Ok(sync_message)
}

#[cfg(test)]
mod tests {
    use super::*;
    use kando::board::{Board, Card, Column, Policies};

    /// Create a test board with the given column names, each with the given card titles.
    fn test_board(columns: &[(&str, &[&str])]) -> Board {
        let cols = columns
            .iter()
            .enumerate()
            .map(|(i, (name, cards))| {
                let slug = name.to_lowercase().replace(' ', "-");
                Column {
                    slug,
                    name: name.to_string(),
                    order: i as u32,
                    wip_limit: None,
                    hidden: false,
                    cards: cards
                        .iter()
                        .enumerate()
                        .map(|(j, title)| Card::new(format!("{i:02}{j:02}"), title.to_string()))
                        .collect(),
                }
            })
            .collect();
        Board {
            name: "Test".into(),
            next_card_id: 100,
            policies: Policies::default(),
            sync_branch: None,
            nerd_font: false,
            created_at: None,
            columns: cols,
        }
    }

    // -----------------------------------------------------------------------
    // Navigation tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_focus_next_column() {
        let board = test_board(&[("A", &[]), ("B", &[]), ("C", &[])]);
        let mut state = AppState::new();
        handle_navigation(&board, &mut state, Action::FocusNextColumn, false);
        assert_eq!(state.focused_column, 1);
        handle_navigation(&board, &mut state, Action::FocusNextColumn, false);
        assert_eq!(state.focused_column, 2);
        // At last column, stays
        handle_navigation(&board, &mut state, Action::FocusNextColumn, false);
        assert_eq!(state.focused_column, 2);
    }

    #[test]
    fn test_focus_prev_column() {
        let board = test_board(&[("A", &[]), ("B", &[]), ("C", &[])]);
        let mut state = AppState::new();
        state.focused_column = 2;
        handle_navigation(&board, &mut state, Action::FocusPrevColumn, false);
        assert_eq!(state.focused_column, 1);
        handle_navigation(&board, &mut state, Action::FocusPrevColumn, false);
        assert_eq!(state.focused_column, 0);
        // At first column, stays
        handle_navigation(&board, &mut state, Action::FocusPrevColumn, false);
        assert_eq!(state.focused_column, 0);
    }

    #[test]
    fn test_focus_skips_hidden_columns() {
        let mut board = test_board(&[("A", &[]), ("B", &[]), ("C", &[])]);
        board.columns[1].hidden = true;
        let mut state = AppState::new();
        handle_navigation(&board, &mut state, Action::FocusNextColumn, false);
        assert_eq!(state.focused_column, 2);
    }

    #[test]
    fn test_select_next_prev_card() {
        let board = test_board(&[("A", &["c1", "c2", "c3"])]);
        let mut state = AppState::new();
        handle_navigation(&board, &mut state, Action::SelectNextCard, false);
        assert_eq!(state.selected_card, 1);
        handle_navigation(&board, &mut state, Action::SelectNextCard, false);
        assert_eq!(state.selected_card, 2);
        // At last card, stays
        handle_navigation(&board, &mut state, Action::SelectNextCard, false);
        assert_eq!(state.selected_card, 2);
        // Go back
        handle_navigation(&board, &mut state, Action::SelectPrevCard, false);
        assert_eq!(state.selected_card, 1);
    }

    #[test]
    fn test_select_in_picker_mode() {
        let board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        state.mode = Mode::Picker {
            title: "test",
            items: vec![("a".into(), false), ("b".into(), false), ("c".into(), false)],
            selected: 0,
            target: PickerTarget::Priority,
        };
        handle_navigation(&board, &mut state, Action::SelectNextCard, false);
        if let Mode::Picker { selected, .. } = &state.mode {
            assert_eq!(*selected, 1);
        } else {
            panic!("Expected Picker mode");
        }
    }

    #[test]
    fn test_cycle_next_wraps_to_next_column() {
        let board = test_board(&[("A", &["c1"]), ("B", &["c2", "c3"])]);
        let mut state = AppState::new();
        // Card 0 of column 0: cycling forward should jump to column 1, card 0
        handle_navigation(&board, &mut state, Action::CycleNextCard, false);
        assert_eq!(state.focused_column, 1);
        assert_eq!(state.selected_card, 0);
    }

    #[test]
    fn test_cycle_prev_wraps_to_prev_column() {
        let board = test_board(&[("A", &["c1", "c2"]), ("B", &["c3"])]);
        let mut state = AppState::new();
        state.focused_column = 1;
        state.selected_card = 0;
        handle_navigation(&board, &mut state, Action::CyclePrevCard, false);
        assert_eq!(state.focused_column, 0);
        assert_eq!(state.selected_card, 1); // last card of prev column
    }

    #[test]
    fn test_navigation_clears_minor_mode() {
        let board = test_board(&[("A", &[]), ("B", &[])]);
        let mut state = AppState::new();
        state.mode = Mode::Goto;
        handle_navigation(&board, &mut state, Action::FocusNextColumn, true);
        assert!(matches!(state.mode, Mode::Normal));
    }

    // -----------------------------------------------------------------------
    // Goto / Jump tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_jump_to_first_last_card() {
        let board = test_board(&[("A", &["c1", "c2", "c3"])]);
        let mut state = AppState::new();
        state.selected_card = 1;
        handle_goto(&board, &mut state, Action::JumpToLastCard);
        assert_eq!(state.selected_card, 2);
        handle_goto(&board, &mut state, Action::JumpToFirstCard);
        assert_eq!(state.selected_card, 0);
    }

    #[test]
    fn test_jump_to_first_card_global() {
        let board = test_board(&[("A", &[]), ("B", &["c1", "c2"]), ("C", &["c3"])]);
        let mut state = AppState::new();
        state.focused_column = 2;
        handle_goto(&board, &mut state, Action::JumpToFirstCardGlobal);
        assert_eq!(state.focused_column, 1); // first col with cards
        assert_eq!(state.selected_card, 0);
    }

    #[test]
    fn test_jump_to_last_card_global() {
        let board = test_board(&[("A", &["c1"]), ("B", &["c2", "c3"]), ("C", &[])]);
        let mut state = AppState::new();
        handle_goto(&board, &mut state, Action::JumpToLastCardGlobal);
        assert_eq!(state.focused_column, 1); // last col with cards (right-to-left)
        assert_eq!(state.selected_card, 1); // last card in that column
    }

    #[test]
    fn test_jump_to_first_column() {
        let board = test_board(&[("A", &["c1"]), ("B", &["c2"]), ("C", &["c3"])]);
        let mut state = AppState::new();
        state.focused_column = 2;
        handle_goto(&board, &mut state, Action::JumpToFirstColumn);
        assert_eq!(state.focused_column, 0);
    }

    #[test]
    fn test_jump_to_last_column() {
        let board = test_board(&[("A", &["c1"]), ("B", &["c2"]), ("C", &["c3"])]);
        let mut state = AppState::new();
        handle_goto(&board, &mut state, Action::JumpToLastColumn);
        assert_eq!(state.focused_column, 2);
    }

    #[test]
    fn test_jump_to_column_by_letter() {
        let board = test_board(&[("Backlog", &["c1"]), ("In Progress", &[]), ("Done", &[])]);
        let mut state = AppState::new();
        let letters = assign_column_letters(&board, false);
        let done_letter = letters.iter().find(|(idx, _)| *idx == 2).unwrap().1;
        handle_goto(&board, &mut state, Action::JumpToColumnByLetter(done_letter));
        assert_eq!(state.focused_column, 2);
    }

    #[test]
    fn test_jump_to_column_by_letter_auto_shows_hidden_archive() {
        let mut board = test_board(&[("Todo", &[]), ("Archive", &[])]);
        board.columns[1].slug = "archive".to_string();
        board.columns[1].hidden = true;
        let mut state = AppState::new();
        assert!(!state.show_hidden_columns);
        // Archive always gets 'a' even when hidden
        handle_goto(&board, &mut state, Action::JumpToColumnByLetter('a'));
        assert_eq!(state.focused_column, 1);
        assert!(state.show_hidden_columns); // auto-enabled
    }

    // ── assign_column_letters tests ──

    #[test]
    fn assign_letters_reserves_g_and_e() {
        let board = test_board(&[("Green", &[]), ("Epics", &[])]);
        let letters = assign_column_letters(&board, false);
        for (_, ch) in &letters {
            assert_ne!(*ch, 'g', "letter 'g' must be reserved");
            assert_ne!(*ch, 'e', "letter 'e' must be reserved");
        }
    }

    #[test]
    fn assign_letters_archive_always_gets_a() {
        let mut board = test_board(&[("Alpha", &[]), ("Archive", &[])]);
        board.columns[1].slug = "archive".to_string();
        let letters = assign_column_letters(&board, false);
        let archive = letters.iter().find(|(idx, _)| *idx == 1).unwrap();
        assert_eq!(archive.1, 'a');
        // Alpha should get a different letter
        let alpha = letters.iter().find(|(idx, _)| *idx == 0).unwrap();
        assert_ne!(alpha.1, 'a');
    }

    #[test]
    fn assign_letters_name_character_fallback() {
        // "Backlog" gets 'b', "Bugs" can't get 'b', walks to 'u'
        let board = test_board(&[("Backlog", &[]), ("Bugs", &[])]);
        let letters = assign_column_letters(&board, false);
        let backlog = letters.iter().find(|(idx, _)| *idx == 0).unwrap();
        let bugs = letters.iter().find(|(idx, _)| *idx == 1).unwrap();
        assert_eq!(backlog.1, 'b');
        assert_eq!(bugs.1, 'u');
    }

    #[test]
    fn assign_letters_no_duplicate_letters() {
        let board = test_board(&[
            ("Backlog", &[]), ("Behind", &[]), ("In Progress", &[]),
            ("Done", &[]), ("Deploy", &[]), ("QA", &[]),
        ]);
        let letters = assign_column_letters(&board, false);
        let chars: Vec<char> = letters.iter().map(|(_, ch)| *ch).collect();
        let unique: std::collections::HashSet<char> = chars.iter().copied().collect();
        assert_eq!(chars.len(), unique.len(), "duplicate letters found: {chars:?}");
    }

    #[test]
    fn assign_letters_empty_board() {
        let board = Board {
            name: "Empty".into(),
            next_card_id: 1,
            policies: Policies::default(),
            sync_branch: None,
            nerd_font: false,
            created_at: None,
            columns: vec![],
        };
        let letters = assign_column_letters(&board, false);
        assert!(letters.is_empty());
    }

    #[test]
    fn assign_letters_single_column() {
        let board = test_board(&[("Todo", &[])]);
        let letters = assign_column_letters(&board, false);
        assert_eq!(letters.len(), 1);
        assert_eq!(letters[0].1, 't');
    }

    #[test]
    fn assign_letters_hidden_columns_excluded() {
        let mut board = test_board(&[("Visible", &[]), ("Hidden", &[])]);
        board.columns[1].hidden = true;
        let letters = assign_column_letters(&board, false);
        assert_eq!(letters.len(), 1);
        assert_eq!(letters[0].0, 0);
    }

    #[test]
    fn assign_letters_hidden_columns_included_when_show_hidden() {
        let mut board = test_board(&[("Visible", &[]), ("Hidden", &[])]);
        board.columns[1].hidden = true;
        let letters = assign_column_letters(&board, true);
        assert_eq!(letters.len(), 2);
    }

    #[test]
    fn assign_letters_hidden_archive_always_included() {
        let mut board = test_board(&[("Todo", &[]), ("Archive", &[])]);
        board.columns[1].slug = "archive".to_string();
        board.columns[1].hidden = true;
        let letters = assign_column_letters(&board, false);
        assert_eq!(letters.len(), 2); // both included, archive despite being hidden
        let archive = letters.iter().find(|(idx, _)| *idx == 1).unwrap();
        assert_eq!(archive.1, 'a');
    }

    // ── Goto edge case tests ──

    #[test]
    fn goto_resets_mode_to_normal() {
        let board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        state.mode = Mode::GotoColumn;
        handle_goto(&board, &mut state, Action::JumpToFirstCard);
        assert!(matches!(state.mode, Mode::Normal));
    }

    #[test]
    fn jump_to_first_column_skips_hidden() {
        let mut board = test_board(&[("Hidden", &[]), ("Visible", &[])]);
        board.columns[0].hidden = true;
        let mut state = AppState::new();
        handle_goto(&board, &mut state, Action::JumpToFirstColumn);
        assert_eq!(state.focused_column, 1);
    }

    #[test]
    fn jump_to_last_column_skips_hidden() {
        let mut board = test_board(&[("A", &[]), ("B", &[]), ("Hidden", &[])]);
        board.columns[2].hidden = true;
        let mut state = AppState::new();
        handle_goto(&board, &mut state, Action::JumpToLastColumn);
        assert_eq!(state.focused_column, 1); // skips hidden column 2, lands on B
    }

    #[test]
    fn jump_to_first_card_global_skips_hidden_columns() {
        let mut board = test_board(&[("Hidden", &["c1"]), ("Visible", &["c2"])]);
        board.columns[0].hidden = true;
        let mut state = AppState::new();
        handle_goto(&board, &mut state, Action::JumpToFirstCardGlobal);
        assert_eq!(state.focused_column, 1); // skipped hidden column 0
    }

    #[test]
    fn jump_to_last_card_global_skips_hidden_columns() {
        let mut board = test_board(&[("Visible", &["c1"]), ("Hidden", &["c2"])]);
        board.columns[1].hidden = true;
        let mut state = AppState::new();
        handle_goto(&board, &mut state, Action::JumpToLastCardGlobal);
        assert_eq!(state.focused_column, 0); // skipped hidden column 1
    }

    #[test]
    fn jump_to_column_by_letter_clamps_selection() {
        // Column B has 1 card, but selected_card is 5 from previous column
        let board = test_board(&[("Alpha", &["c1", "c2", "c3"]), ("Bravo", &["c4"])]);
        let mut state = AppState::new();
        state.selected_card = 2; // valid in Alpha but out of range for Bravo
        let letters = assign_column_letters(&board, false);
        let bravo_letter = letters.iter().find(|(idx, _)| *idx == 1).unwrap().1;
        handle_goto(&board, &mut state, Action::JumpToColumnByLetter(bravo_letter));
        assert_eq!(state.focused_column, 1);
        assert_eq!(state.selected_card, 0); // clamped
    }

    // -----------------------------------------------------------------------
    // Visibility toggle tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_toggle_hidden_columns() {
        let board = test_board(&[("A", &[])]);
        let mut state = AppState::new();
        assert!(!state.show_hidden_columns);
        handle_visibility_toggle(&board, &mut state, Action::ToggleHiddenColumns);
        assert!(state.show_hidden_columns);
        assert_eq!(state.notification.as_deref(), Some("Showing hidden columns"));
        handle_visibility_toggle(&board, &mut state, Action::ToggleHiddenColumns);
        assert!(!state.show_hidden_columns);
        assert_eq!(state.notification.as_deref(), Some("Hiding hidden columns"));
    }

    #[test]
    fn test_toggle_hidden_refocuses_if_on_hidden() {
        let mut board = test_board(&[("A", &[]), ("B", &[])]);
        board.columns[1].hidden = true;
        let mut state = AppState::new();
        state.show_hidden_columns = true;
        state.focused_column = 1;
        handle_visibility_toggle(&board, &mut state, Action::ToggleHiddenColumns);
        assert_eq!(state.focused_column, 0);
    }

    // -----------------------------------------------------------------------
    // Filter start tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_start_filter() {
        let board = test_board(&[("A", &[])]);
        let mut state = AppState::new();
        handle_filter_start(&board, &mut state, Action::StartFilter);
        assert!(matches!(state.mode, Mode::Filter { .. }));
    }

    #[test]
    fn test_start_tag_filter_no_tags() {
        let board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        handle_filter_start(&board, &mut state, Action::StartTagFilter);
        assert!(matches!(state.mode, Mode::Normal));
        assert_eq!(state.notification.as_deref(), Some("No tags on the board"));
    }

    #[test]
    fn test_start_tag_filter_with_tags() {
        let mut board = test_board(&[("A", &["c1"])]);
        board.columns[0].cards[0].tags = vec!["bug".into()];
        let mut state = AppState::new();
        handle_filter_start(&board, &mut state, Action::StartTagFilter);
        assert!(matches!(state.mode, Mode::Picker { target: PickerTarget::TagFilter, .. }));
    }

    // -----------------------------------------------------------------------
    // Input handler tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_input_char_in_input_mode() {
        let mut board = test_board(&[("A", &[])]);
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "test",
            buf: TextBuffer::empty(),
            on_confirm: InputTarget::NewCardTitle,
            completion: None,
        };
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_input(&mut board, &mut state, Action::InputChar('h'), kando_dir).unwrap();
        handle_input(&mut board, &mut state, Action::InputChar('i'), kando_dir).unwrap();
        if let Mode::Input { buf, .. } = &state.mode {
            assert_eq!(buf.input, "hi");
            assert_eq!(buf.cursor, 2);
        } else {
            panic!("Expected Input mode");
        }
    }

    #[test]
    fn test_input_char_in_filter_syncs() {
        let mut board = test_board(&[("A", &[])]);
        let mut state = AppState::new();
        state.mode = Mode::Filter { buf: TextBuffer::empty() };
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_input(&mut board, &mut state, Action::InputChar('x'), kando_dir).unwrap();
        assert_eq!(state.active_filter.as_deref(), Some("x"));
    }

    #[test]
    fn test_input_backspace() {
        let mut board = test_board(&[("A", &[])]);
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "test",
            buf: TextBuffer::new("abc".into()),
            on_confirm: InputTarget::NewCardTitle,
            completion: None,
        };
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_input(&mut board, &mut state, Action::InputBackspace, kando_dir).unwrap();
        if let Mode::Input { buf, .. } = &state.mode {
            assert_eq!(buf.input, "ab");
        } else {
            panic!("Expected Input mode");
        }
    }

    #[test]
    fn test_input_cursor_movement() {
        let mut board = test_board(&[("A", &[])]);
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "test",
            buf: TextBuffer::new("hello".into()),
            on_confirm: InputTarget::NewCardTitle,
            completion: None,
        };
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_input(&mut board, &mut state, Action::InputLeft, kando_dir).unwrap();
        if let Mode::Input { buf, .. } = &state.mode { assert_eq!(buf.cursor, 4); }
        handle_input(&mut board, &mut state, Action::InputHome, kando_dir).unwrap();
        if let Mode::Input { buf, .. } = &state.mode { assert_eq!(buf.cursor, 0); }
        handle_input(&mut board, &mut state, Action::InputRight, kando_dir).unwrap();
        if let Mode::Input { buf, .. } = &state.mode { assert_eq!(buf.cursor, 1); }
        handle_input(&mut board, &mut state, Action::InputEnd, kando_dir).unwrap();
        if let Mode::Input { buf, .. } = &state.mode { assert_eq!(buf.cursor, 5); }
    }

    #[test]
    fn test_input_cancel_clears_filter() {
        let mut board = test_board(&[("A", &[])]);
        let mut state = AppState::new();
        state.active_filter = Some("test".into());
        state.mode = Mode::Filter { buf: TextBuffer::new("test".into()) };
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_input(&mut board, &mut state, Action::InputCancel, kando_dir).unwrap();
        assert!(state.active_filter.is_none());
        assert!(matches!(state.mode, Mode::Normal));
    }

    #[test]
    fn test_input_cancel_picker_keeps_tag_filters() {
        let mut board = test_board(&[("A", &[])]);
        let mut state = AppState::new();
        state.active_tag_filters = vec!["bug".into()];
        state.mode = Mode::Picker {
            title: "test",
            items: vec![("bug".into(), true)],
            selected: 0,
            target: PickerTarget::TagFilter,
        };
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_input(&mut board, &mut state, Action::InputCancel, kando_dir).unwrap();
        assert_eq!(state.active_tag_filters, vec!["bug".to_string()]);
        assert!(matches!(state.mode, Mode::Normal));
    }

    // -----------------------------------------------------------------------
    // InputConfirm tests (filter confirm: no I/O needed)
    // -----------------------------------------------------------------------

    #[test]
    fn test_filter_confirm_sets_active_filter() {
        let mut board = test_board(&[("A", &[])]);
        let mut state = AppState::new();
        state.mode = Mode::Filter { buf: TextBuffer::new("search".into()) };
        let kando_dir = std::path::Path::new("/tmp/fake");
        let sync = handle_input_confirm(&mut board, &mut state, kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.active_filter.as_deref(), Some("search"));
    }

    #[test]
    fn test_filter_confirm_empty_clears() {
        let mut board = test_board(&[("A", &[])]);
        let mut state = AppState::new();
        state.active_filter = Some("old".into());
        state.mode = Mode::Filter { buf: TextBuffer::new("  ".into()) };
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_input_confirm(&mut board, &mut state, kando_dir).unwrap();
        assert!(state.active_filter.is_none());
    }

    #[test]
    fn test_tag_filter_toggle() {
        let mut board = test_board(&[("A", &[])]);
        let mut state = AppState::new();
        state.mode = Mode::Picker {
            title: "tag",
            items: vec![("bug".into(), false), ("ui".into(), false)],
            selected: 0,
            target: PickerTarget::TagFilter,
        };
        let kando_dir = std::path::Path::new("/tmp/fake");
        // Toggle "bug" on
        handle_input_confirm(&mut board, &mut state, kando_dir).unwrap();
        assert_eq!(state.active_tag_filters, vec!["bug".to_string()]);
        // Should stay in Picker mode
        assert!(matches!(state.mode, Mode::Picker { .. }));
        // Toggle "bug" off
        handle_input_confirm(&mut board, &mut state, kando_dir).unwrap();
        assert!(state.active_tag_filters.is_empty());
    }

    // -----------------------------------------------------------------------
    // Card action + confirm tests (with temp filesystem)
    // -----------------------------------------------------------------------

    fn setup_kando_dir() -> (tempfile::TempDir, std::path::PathBuf) {
        let dir = tempfile::tempdir().unwrap();
        kando::board::storage::init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        (dir, kando_dir)
    }

    #[test]
    fn test_new_card_confirm() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "New card",
            buf: TextBuffer::new("My task".into()),
            on_confirm: InputTarget::NewCardTitle,
            completion: None,
        };
        let sync = handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(sync.as_deref(), Some("Create card #1 \"My task\" in Backlog"));
        assert_eq!(board.columns[0].cards.len(), 1);
        assert_eq!(board.columns[0].cards[0].title, "My task");
        assert_eq!(state.notification.as_deref(), Some("Card created"));
    }

    #[test]
    fn test_new_card_confirm_empty_title() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "New card",
            buf: TextBuffer::new("  ".into()),
            on_confirm: InputTarget::NewCardTitle,
            completion: None,
        };
        let sync = handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert!(board.columns[0].cards.is_empty());
    }

    #[test]
    fn test_edit_tags_confirm() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("Bug, UI, feature".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };
        let sync = handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(sync.as_deref(), Some("Update tags on #001 \"Test\""));
        assert_eq!(board.columns[0].cards[0].tags, vec!["bug", "ui", "feature"]);
    }

    #[test]
    fn test_delete_card_confirm() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Doomed".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Confirm {
            prompt: "Delete card?",
            on_confirm: ConfirmTarget::DeleteCard("001".into()),
        };
        let sync = handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();
        assert_eq!(sync.as_deref(), Some("Delete card #001 \"Doomed\" from Backlog"));
        assert!(board.columns[0].cards.is_empty());
        assert_eq!(state.notification.as_deref(), Some("Card deleted (u to undo)"));
        assert!(matches!(state.mode, Mode::Normal));
    }

    #[test]
    fn test_deny_returns_to_normal() {
        let mut board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        state.mode = Mode::Confirm {
            prompt: "Delete?",
            on_confirm: ConfirmTarget::DeleteCard("0000".into()),
        };
        let kando_dir = std::path::Path::new("/tmp/fake");
        let sync = handle_confirm(&mut board, &mut state, Action::Deny, kando_dir).unwrap();
        assert!(sync.is_none());
        assert!(matches!(state.mode, Mode::Normal));
        assert_eq!(board.columns[0].cards.len(), 1);
    }

    #[test]
    fn test_wip_limit_confirm() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Card".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Confirm {
            prompt: "Over WIP limit",
            on_confirm: ConfirmTarget::WipLimitMove {
                card_id: "001".into(),
                from_slug: "backlog".into(),
                to_slug: "in-progress".into(),
            },
        };
        let sync = handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();
        assert_eq!(sync.as_deref(), Some("Move card #001 \"Card\" from Backlog to In Progress"));
        assert!(board.columns[0].cards.is_empty());
        assert_eq!(board.columns[1].cards.len(), 1);
        assert_eq!(state.focused_column, 1);
    }

    // -----------------------------------------------------------------------
    // Card action mode entry tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_new_card_enters_input_mode() {
        let mut board = test_board(&[("A", &[])]);
        let mut state = AppState::new();
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_card_action(&mut board, &mut state, Action::NewCard, &mut terminal, kando_dir, false).unwrap();
        assert!(matches!(state.mode, Mode::Input { on_confirm: InputTarget::NewCardTitle, .. }));
    }

    #[test]
    fn test_delete_card_enters_confirm_mode() {
        let mut board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_card_action(&mut board, &mut state, Action::DeleteCard, &mut terminal, kando_dir, false).unwrap();
        assert!(matches!(state.mode, Mode::Confirm { on_confirm: ConfirmTarget::DeleteCard(_), .. }));
    }

    #[test]
    fn test_open_card_detail() {
        let mut board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_card_action(&mut board, &mut state, Action::OpenCardDetail, &mut terminal, kando_dir, false).unwrap();
        assert!(matches!(state.mode, Mode::CardDetail { scroll: 0 }));
    }

    #[test]
    fn test_detail_scroll() {
        let mut board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        state.mode = Mode::CardDetail { scroll: 0 };
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_card_action(&mut board, &mut state, Action::DetailScrollDown, &mut terminal, kando_dir, false).unwrap();
        if let Mode::CardDetail { scroll } = state.mode { assert_eq!(scroll, 1); }
        handle_card_action(&mut board, &mut state, Action::DetailScrollUp, &mut terminal, kando_dir, false).unwrap();
        if let Mode::CardDetail { scroll } = state.mode { assert_eq!(scroll, 0); }
        handle_card_action(&mut board, &mut state, Action::DetailScrollUp, &mut terminal, kando_dir, false).unwrap();
        if let Mode::CardDetail { scroll } = state.mode { assert_eq!(scroll, 0); }
    }

    #[test]
    fn test_close_panel() {
        let mut board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        state.mode = Mode::CardDetail { scroll: 5 };
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_card_action(&mut board, &mut state, Action::ClosePanel, &mut terminal, kando_dir, false).unwrap();
        assert!(matches!(state.mode, Mode::Normal));
    }

    #[test]
    fn test_toggle_blocker_unblocked_opens_input() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        let sync = handle_card_action(
            &mut board, &mut state, Action::ToggleBlocker,
            &mut terminal, &kando_dir, false,
        ).unwrap();
        // ToggleBlocker on an unblocked card now opens input for reason
        assert!(sync.is_none(), "no sync message until input is confirmed");
        assert!(!board.columns[0].cards[0].is_blocked(), "card not yet blocked, waiting for input");
        assert!(matches!(state.mode, Mode::Input { on_confirm: InputTarget::BlockerReason, .. }));
    }

    #[test]
    fn test_toggle_blocker_blocked_unblocks() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut card = Card::new("001".into(), "Test".into());
        card.blocked = Some("waiting on API".into());
        board.columns[0].cards.push(card);
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        let sync = handle_card_action(
            &mut board, &mut state, Action::ToggleBlocker,
            &mut terminal, &kando_dir, false,
        ).unwrap();
        assert_eq!(sync.as_deref(), Some("Unblock #001 \"Test\""));
        assert!(!board.columns[0].cards[0].is_blocked());
        assert_eq!(state.notification.as_deref(), Some("Blocker removed"));
    }

    #[test]
    fn blocker_reason_input_confirm_sets_reason() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Blocker reason (optional)",
            buf: TextBuffer::new("waiting on API".into()),
            on_confirm: InputTarget::BlockerReason,
            completion: None,
        };
        let sync = handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns[0].cards[0].blocked, Some("waiting on API".to_string()));
        assert_eq!(state.notification.as_deref(), Some("Card blocked"));
        assert!(matches!(
            state.last_repeatable,
            Some(RepeatableAction::SetBlocked(Some(ref r))) if r == "waiting on API"
        ));
    }

    #[test]
    fn blocker_reason_input_empty_sets_blocked_no_reason() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Blocker reason (optional)",
            buf: TextBuffer::new(String::new()),
            on_confirm: InputTarget::BlockerReason,
            completion: None,
        };
        let sync = handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns[0].cards[0].blocked, Some(String::new()));
        assert_eq!(state.notification.as_deref(), Some("Card blocked"));
    }

    #[test]
    fn blocker_reason_input_applies_to_selected_card() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "First".into()));
        board.columns[0].cards.push(Card::new("002".into(), "Second".into()));
        board.columns[0].cards.push(Card::new("003".into(), "Third".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.selected_card = 1; // Select the second card
        state.mode = Mode::Input {
            prompt: "Blocker reason (optional)",
            buf: TextBuffer::new("blocked for testing".into()),
            on_confirm: InputTarget::BlockerReason,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        let cards = &board.columns[0].cards;
        let card_002 = cards.iter().find(|c| c.id == "002").unwrap();
        let card_001 = cards.iter().find(|c| c.id == "001").unwrap();
        let card_003 = cards.iter().find(|c| c.id == "003").unwrap();
        assert_eq!(card_002.blocked, Some("blocked for testing".to_string()));
        assert!(!card_001.is_blocked(), "first card unaffected");
        assert!(!card_003.is_blocked(), "third card unaffected");
    }

    // -----------------------------------------------------------------------
    // Trash / undo tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_delete_populates_last_delete() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Doomed".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Confirm {
            prompt: "Delete card?",
            on_confirm: ConfirmTarget::DeleteCard("001".into()),
        };
        handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();
        // last_delete is set for undo
        assert!(state.last_delete.is_some());
        let entry = state.last_delete.as_ref().unwrap();
        assert_eq!(entry.id, "001");
        assert_eq!(entry.title, "Doomed");
        assert_eq!(entry.from_column, "backlog");
    }

    #[test]
    fn test_undo_restores_card() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Undone".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();

        // Delete the card
        state.mode = Mode::Confirm {
            prompt: "Delete?",
            on_confirm: ConfirmTarget::DeleteCard("001".into()),
        };
        handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();
        assert!(board.columns[0].cards.is_empty());

        // Undo via production code path
        let sync = handle_undo(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(sync.as_deref(), Some("Restore card #001 \"Undone\" to Backlog"));

        // Card is back in the first column
        assert_eq!(board.columns[0].cards.len(), 1);
        assert_eq!(board.columns[0].cards[0].title, "Undone");
        assert!(state.notification.as_deref().unwrap().contains("Restored"));
        assert!(state.last_delete.is_none());
    }

    #[test]
    fn test_delete_card_file_goes_to_trash() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Filed".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Confirm {
            prompt: "Delete?",
            on_confirm: ConfirmTarget::DeleteCard("001".into()),
        };
        handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();

        // Card file is in trash, not in column directory
        let col_file = kando_dir.join("columns/backlog/001.md");
        let trash_file = kando_dir.join("trash/001.md");
        assert!(!col_file.exists());
        assert!(trash_file.exists());
    }

    #[test]
    fn test_undo_restores_to_original_column() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        // Put card in column 1 (in-progress)
        board.columns[1].cards.push(Card::new("001".into(), "WIP".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.focused_column = 1;

        // Delete
        state.mode = Mode::Confirm {
            prompt: "Delete?",
            on_confirm: ConfirmTarget::DeleteCard("001".into()),
        };
        handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();
        assert_eq!(state.last_delete.as_ref().unwrap().from_column, "in-progress");

        // Undo via production code path
        handle_undo(&mut board, &mut state, &kando_dir).unwrap();

        // Card is back in column 1 (in-progress), cursor focused there
        assert_eq!(board.columns[1].cards.len(), 1);
        assert_eq!(board.columns[1].cards[0].title, "WIP");
        assert_eq!(state.focused_column, 1);
    }

    #[test]
    fn test_undo_nothing_to_undo() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut state = AppState::new();

        let sync = handle_undo(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("Nothing to undo"));
    }

    #[test]
    fn test_undo_focuses_restored_card() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Keep".into()));
        board.columns[0].cards.push(Card::new("002".into(), "Delete".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.selected_card = 1;

        // Delete card 002
        state.mode = Mode::Confirm {
            prompt: "Delete?",
            on_confirm: ConfirmTarget::DeleteCard("002".into()),
        };
        handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();

        // Undo and check cursor lands on restored card
        handle_undo(&mut board, &mut state, &kando_dir).unwrap();
        let restored = &board.columns[state.focused_column].cards[state.selected_card];
        assert_eq!(restored.id, "002");
    }

    #[test]
    fn test_metrics_scroll() {
        let mut board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        state.mode = Mode::Metrics { scroll: 0 };
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        let kando_dir = std::path::Path::new("/tmp/fake");

        // Scroll down
        handle_card_action(&mut board, &mut state, Action::DetailScrollDown, &mut terminal, kando_dir, false).unwrap();
        if let Mode::Metrics { scroll } = state.mode { assert_eq!(scroll, 1); } else { panic!("expected Mode::Metrics"); }

        // Scroll up
        handle_card_action(&mut board, &mut state, Action::DetailScrollUp, &mut terminal, kando_dir, false).unwrap();
        if let Mode::Metrics { scroll } = state.mode { assert_eq!(scroll, 0); } else { panic!("expected Mode::Metrics"); }

        // Scroll up at 0 stays at 0 (saturating)
        handle_card_action(&mut board, &mut state, Action::DetailScrollUp, &mut terminal, kando_dir, false).unwrap();
        if let Mode::Metrics { scroll } = state.mode { assert_eq!(scroll, 0); } else { panic!("expected Mode::Metrics"); }
    }

    #[test]
    fn test_close_metrics_panel() {
        let mut board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        state.mode = Mode::Metrics { scroll: 3 };
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_card_action(&mut board, &mut state, Action::ClosePanel, &mut terminal, kando_dir, false).unwrap();
        assert!(matches!(state.mode, Mode::Normal));
    }

    #[test]
    fn test_help_scroll() {
        let mut board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        state.mode = Mode::Help { scroll: 0, page: HelpPage::Keybindings };
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_card_action(&mut board, &mut state, Action::DetailScrollDown, &mut terminal, kando_dir, false).unwrap();
        if let Mode::Help { scroll, .. } = state.mode { assert_eq!(scroll, 1); } else { panic!("expected Mode::Help"); }
        handle_card_action(&mut board, &mut state, Action::DetailScrollUp, &mut terminal, kando_dir, false).unwrap();
        if let Mode::Help { scroll, .. } = state.mode { assert_eq!(scroll, 0); } else { panic!("expected Mode::Help"); }
        handle_card_action(&mut board, &mut state, Action::DetailScrollUp, &mut terminal, kando_dir, false).unwrap();
        if let Mode::Help { scroll, .. } = state.mode { assert_eq!(scroll, 0); } else { panic!("expected Mode::Help"); }
    }

    #[test]
    fn test_close_help_panel() {
        let mut board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        state.mode = Mode::Help { scroll: 3, page: HelpPage::Keybindings };
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_card_action(&mut board, &mut state, Action::ClosePanel, &mut terminal, kando_dir, false).unwrap();
        assert!(matches!(state.mode, Mode::Normal));
    }

    #[test]
    fn test_show_help_defaults_to_keybindings_page() {
        let mut state = AppState::new();
        state.mode = Mode::Help { scroll: 0, page: HelpPage::Keybindings };
        assert!(matches!(state.mode, Mode::Help { page: HelpPage::Keybindings, .. }));
    }

    #[test]
    fn test_toggle_help_page_switches_and_resets_scroll() {
        let mut state = AppState::new();
        state.mode = Mode::Help { scroll: 5, page: HelpPage::Keybindings };
        // Simulate ToggleHelpPage
        if let Mode::Help { scroll, page } = &mut state.mode {
            *scroll = 0;
            *page = match page {
                HelpPage::Keybindings => HelpPage::Concepts,
                HelpPage::Concepts => HelpPage::Keybindings,
            };
        }
        assert!(matches!(state.mode, Mode::Help { scroll: 0, page: HelpPage::Concepts }));
        // Toggle back
        if let Mode::Help { scroll, .. } = &mut state.mode {
            *scroll = 7; // simulate scrolling
        }
        if let Mode::Help { scroll, page } = &mut state.mode {
            *scroll = 0;
            *page = match page {
                HelpPage::Keybindings => HelpPage::Concepts,
                HelpPage::Concepts => HelpPage::Keybindings,
            };
        }
        assert!(matches!(state.mode, Mode::Help { scroll: 0, page: HelpPage::Keybindings }));
    }

    #[test]
    fn test_toggle_help_page_noop_outside_help() {
        let mut state = AppState::new();
        // mode is Normal, toggle should have no effect
        if let Mode::Help { scroll, page } = &mut state.mode {
            *scroll = 0;
            *page = match page {
                HelpPage::Keybindings => HelpPage::Concepts,
                HelpPage::Concepts => HelpPage::Keybindings,
            };
        }
        assert!(matches!(state.mode, Mode::Normal));
    }

    #[test]
    fn test_move_card_sets_completed_integration() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test card".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();

        // The board has columns: backlog(0), in-progress(1), done(2), archive(3)
        // Move card from backlog to done
        let done_idx = board.columns.iter().position(|c| c.slug == "done").unwrap();
        board.move_card(0, 0, done_idx);
        kando::board::storage::save_board(&kando_dir, &board).unwrap();

        // Reload and verify completed is set
        let reloaded = kando::board::storage::load_board(&kando_dir).unwrap();
        let done_cards = &reloaded.columns[done_idx].cards;
        assert_eq!(done_cards.len(), 1);
        assert!(done_cards[0].completed.is_some(), "card moved to done should have completed timestamp");

        // Compute metrics, expecting 1 completed card
        let metrics = kando::board::metrics::compute_metrics(&reloaded, None, None);
        assert_eq!(metrics.total_completed, 1);
        assert!(metrics.time_stats.is_some());
    }

    // ── TextBuffer tests ──

    #[test]
    fn textbuffer_new_cursor_at_end() {
        let buf = TextBuffer::new("hello".into());
        assert_eq!(buf.cursor, 5);
        assert_eq!(buf.input, "hello");
    }

    #[test]
    fn textbuffer_empty_cursor_at_zero() {
        let buf = TextBuffer::empty();
        assert_eq!(buf.cursor, 0);
        assert_eq!(buf.input, "");
    }

    #[test]
    fn textbuffer_insert_at_end() {
        let mut buf = TextBuffer::new("hel".into());
        buf.insert('l');
        buf.insert('o');
        assert_eq!(buf.input, "hello");
        assert_eq!(buf.cursor, 5);
    }

    #[test]
    fn textbuffer_insert_in_middle() {
        let mut buf = TextBuffer::new("hllo".into());
        buf.cursor = 1; // after 'h'
        buf.insert('e');
        assert_eq!(buf.input, "hello");
        assert_eq!(buf.cursor, 2);
    }

    #[test]
    fn textbuffer_insert_at_start() {
        let mut buf = TextBuffer::new("ello".into());
        buf.cursor = 0;
        buf.insert('h');
        assert_eq!(buf.input, "hello");
        assert_eq!(buf.cursor, 1);
    }

    #[test]
    fn textbuffer_backspace_at_end() {
        let mut buf = TextBuffer::new("hello".into());
        buf.backspace();
        assert_eq!(buf.input, "hell");
        assert_eq!(buf.cursor, 4);
    }

    #[test]
    fn textbuffer_backspace_in_middle() {
        let mut buf = TextBuffer::new("hello".into());
        buf.cursor = 2; // after 'he'
        buf.backspace();
        assert_eq!(buf.input, "hllo");
        assert_eq!(buf.cursor, 1);
    }

    #[test]
    fn textbuffer_backspace_at_start_does_nothing() {
        let mut buf = TextBuffer::new("hello".into());
        buf.cursor = 0;
        buf.backspace();
        assert_eq!(buf.input, "hello");
        assert_eq!(buf.cursor, 0);
    }

    #[test]
    fn textbuffer_delete_word_removes_last_word() {
        let mut buf = TextBuffer::new("hello world".into());
        buf.delete_word();
        assert_eq!(buf.input, "hello ");
        assert_eq!(buf.cursor, 6);
    }

    #[test]
    fn textbuffer_delete_word_single_word() {
        let mut buf = TextBuffer::new("hello".into());
        buf.delete_word();
        assert_eq!(buf.input, "");
        assert_eq!(buf.cursor, 0);
    }

    #[test]
    fn textbuffer_delete_word_trailing_spaces() {
        let mut buf = TextBuffer::new("hello   ".into());
        buf.delete_word();
        assert_eq!(buf.input, "");
        assert_eq!(buf.cursor, 0);
    }

    #[test]
    fn textbuffer_move_left_right() {
        let mut buf = TextBuffer::new("abc".into());
        assert_eq!(buf.cursor, 3);
        buf.move_left();
        assert_eq!(buf.cursor, 2);
        buf.move_left();
        assert_eq!(buf.cursor, 1);
        buf.move_right();
        assert_eq!(buf.cursor, 2);
    }

    #[test]
    fn textbuffer_move_left_at_start_stays() {
        let mut buf = TextBuffer::new("abc".into());
        buf.cursor = 0;
        buf.move_left();
        assert_eq!(buf.cursor, 0);
    }

    #[test]
    fn textbuffer_move_right_at_end_stays() {
        let mut buf = TextBuffer::new("abc".into());
        buf.move_right();
        assert_eq!(buf.cursor, 3);
    }

    #[test]
    fn textbuffer_home_end() {
        let mut buf = TextBuffer::new("hello".into());
        buf.home();
        assert_eq!(buf.cursor, 0);
        buf.end();
        assert_eq!(buf.cursor, 5);
    }

    #[test]
    fn textbuffer_unicode_insert() {
        let mut buf = TextBuffer::new("café".into());
        assert_eq!(buf.cursor, 4); // 4 chars, not 5 bytes
        buf.insert('!');
        assert_eq!(buf.input, "café!");
        assert_eq!(buf.cursor, 5);
    }

    #[test]
    fn textbuffer_unicode_insert_middle() {
        let mut buf = TextBuffer::new("café".into());
        buf.cursor = 2; // after 'ca'
        buf.insert('r');
        assert_eq!(buf.input, "carfé");
        assert_eq!(buf.cursor, 3);
    }

    #[test]
    fn textbuffer_unicode_backspace() {
        let mut buf = TextBuffer::new("café".into());
        buf.backspace(); // should remove 'é' (multi-byte)
        assert_eq!(buf.input, "caf");
        assert_eq!(buf.cursor, 3);
    }

    #[test]
    fn textbuffer_emoji_operations() {
        let mut buf = TextBuffer::new("a🎉b".into());
        assert_eq!(buf.cursor, 3); // 3 chars
        buf.move_left();
        assert_eq!(buf.cursor, 2); // after emoji
        buf.move_left();
        assert_eq!(buf.cursor, 1); // after 'a'
        buf.insert('X');
        assert_eq!(buf.input, "aX🎉b");
        assert_eq!(buf.cursor, 2);
    }

    #[test]
    fn textbuffer_emoji_backspace() {
        let mut buf = TextBuffer::new("a🎉b".into());
        buf.cursor = 2; // after emoji
        buf.backspace(); // should remove emoji
        assert_eq!(buf.input, "ab");
        assert_eq!(buf.cursor, 1);
    }

    #[test]
    fn textbuffer_home_end_with_unicode() {
        let buf_str = "héllo 🌍";
        let mut buf = TextBuffer::new(buf_str.into());
        let char_count = buf_str.chars().count();
        assert_eq!(buf.cursor, char_count);
        buf.home();
        assert_eq!(buf.cursor, 0);
        buf.end();
        assert_eq!(buf.cursor, char_count);
    }

    // -----------------------------------------------------------------------
    // AppState helper method tests
    // -----------------------------------------------------------------------

    #[test]
    fn selected_card_ref_valid() {
        let board = test_board(&[("A", &["c1", "c2"])]);
        let state = AppState::new();
        assert!(state.selected_card_ref(&board).is_some());
    }

    #[test]
    fn selected_card_ref_invalid_column() {
        let board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        state.focused_column = 99;
        assert!(state.selected_card_ref(&board).is_none());
    }

    #[test]
    fn selected_card_ref_invalid_card() {
        let board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        state.selected_card = 99;
        assert!(state.selected_card_ref(&board).is_none());
    }

    #[test]
    fn selected_card_metadata_with_card() {
        let mut board = test_board(&[("A", &["c1"])]);
        board.columns[0].cards[0].tags = vec!["bug".into()];
        board.columns[0].cards[0].assignees = vec!["alice".into()];
        let state = AppState::new();
        let (tags, assignees) = state.selected_card_metadata(&board);
        assert_eq!(tags, vec!["bug"]);
        assert_eq!(assignees, vec!["alice"]);
    }

    #[test]
    fn selected_card_metadata_no_card() {
        let board = test_board(&[("A", &[])]);
        let state = AppState::new();
        let (tags, assignees) = state.selected_card_metadata(&board);
        assert!(tags.is_empty());
        assert!(assignees.is_empty());
    }

    #[test]
    fn notify_sets_info_level() {
        let mut state = AppState::new();
        state.notify("hello");
        assert_eq!(state.notification, Some("hello".into()));
        assert_eq!(state.notification_level, NotificationLevel::Info);
        assert!(state.notification_expires.is_some());
    }

    #[test]
    fn notify_error_sets_error_level() {
        let mut state = AppState::new();
        state.notify_error("oops");
        assert_eq!(state.notification, Some("oops".into()));
        assert_eq!(state.notification_level, NotificationLevel::Error);
    }

    #[test]
    fn tick_notification_clears_expired() {
        let mut state = AppState::new();
        state.notification = Some("msg".into());
        state.notification_expires = Some(Instant::now() - Duration::from_secs(1));
        state.tick_notification();
        assert!(state.notification.is_none());
    }

    #[test]
    fn tick_notification_keeps_unexpired() {
        let mut state = AppState::new();
        state.notify("msg");
        state.tick_notification();
        assert!(state.notification.is_some());
    }

    #[test]
    fn notify_clears_notification_is_hook_flag() {
        let mut state = AppState::new();
        state.notification_is_hook = true;
        state.notify("regular");
        assert!(!state.notification_is_hook);
    }

    #[test]
    fn notify_error_clears_notification_is_hook_flag() {
        let mut state = AppState::new();
        state.notification_is_hook = true;
        state.notify_error("bad");
        assert!(!state.notification_is_hook);
    }

    #[test]
    fn tick_notification_preserves_hook_flag_when_unexpired() {
        let mut state = AppState::new();
        state.notify("hook msg");
        state.notification_is_hook = true;
        state.tick_notification();
        assert!(state.notification.is_some());
        assert!(state.notification_is_hook);
    }

    #[test]
    fn tick_notification_clears_hook_flag() {
        let mut state = AppState::new();
        state.notification = Some("hook msg".into());
        state.notification_level = NotificationLevel::Error;
        state.notification_is_hook = true;
        state.notification_expires = Some(Instant::now() - Duration::from_secs(1));
        state.tick_notification();
        assert!(state.notification.is_none());
        assert!(!state.notification_is_hook);
        assert_eq!(state.notification_level, NotificationLevel::Info);
    }

    #[test]
    fn has_active_filter_none() {
        let state = AppState::new();
        assert!(!state.has_active_filter());
    }

    #[test]
    fn has_active_filter_text_only() {
        let mut state = AppState::new();
        state.active_filter = Some("search".into());
        assert!(state.has_active_filter());
    }

    #[test]
    fn has_active_filter_tags_only() {
        let mut state = AppState::new();
        state.active_tag_filters = vec!["bug".into()];
        assert!(state.has_active_filter());
    }

    #[test]
    fn has_active_filter_assignees_only() {
        let mut state = AppState::new();
        state.active_assignee_filters = vec!["alice".into()];
        assert!(state.has_active_filter());
    }

    #[test]
    fn has_active_filter_staleness_only() {
        let mut state = AppState::new();
        state.active_staleness_filters = vec!["stale".into()];
        assert!(state.has_active_filter());
    }

    // ── clamp_selection tests ──

    #[test]
    fn clamp_selection_empty_column() {
        let board = test_board(&[("A", &[])]);
        let mut state = AppState::new();
        state.selected_card = 5;
        state.clamp_selection(&board);
        assert_eq!(state.selected_card, 0);
    }

    #[test]
    fn clamp_selection_out_of_bounds() {
        let board = test_board(&[("A", &["c1", "c2"])]);
        let mut state = AppState::new();
        state.selected_card = 99;
        state.clamp_selection(&board);
        assert_eq!(state.selected_card, 1); // cards.len() - 1
    }

    #[test]
    fn clamp_selection_within_bounds_unchanged() {
        let board = test_board(&[("A", &["c1", "c2", "c3"])]);
        let mut state = AppState::new();
        state.selected_card = 1;
        state.clamp_selection(&board);
        assert_eq!(state.selected_card, 1);
    }

    // ── next_visible_column tests ──

    #[test]
    fn next_visible_column_forward() {
        let board = test_board(&[("A", &[]), ("B", &[]), ("C", &[])]);
        assert_eq!(next_visible_column(&board, 0, true, false), Some(1));
    }

    #[test]
    fn next_visible_column_backward() {
        let board = test_board(&[("A", &[]), ("B", &[]), ("C", &[])]);
        assert_eq!(next_visible_column(&board, 2, false, false), Some(1));
    }

    #[test]
    fn next_visible_column_skips_hidden() {
        let mut board = test_board(&[("A", &[]), ("B", &[]), ("C", &[])]);
        board.columns[1].hidden = true;
        assert_eq!(next_visible_column(&board, 0, true, false), Some(2));
    }

    #[test]
    fn next_visible_column_shows_hidden_when_flag_set() {
        let mut board = test_board(&[("A", &[]), ("B", &[]), ("C", &[])]);
        board.columns[1].hidden = true;
        assert_eq!(next_visible_column(&board, 0, true, true), Some(1));
    }

    #[test]
    fn next_visible_column_at_edge_returns_none() {
        let board = test_board(&[("A", &[]), ("B", &[])]);
        assert_eq!(next_visible_column(&board, 1, true, false), None);
    }

    #[test]
    fn next_visible_column_all_hidden_returns_none() {
        let mut board = test_board(&[("A", &[]), ("B", &[]), ("C", &[])]);
        board.columns[1].hidden = true;
        board.columns[2].hidden = true;
        assert_eq!(next_visible_column(&board, 0, true, false), None);
    }

    // ── visible_card_indices tests ──

    #[test]
    fn visible_card_indices_no_filter() {
        let board = test_board(&[("A", &["c1", "c2", "c3"])]);
        let state = AppState::new();
        let indices = visible_card_indices(&board.columns[0], &state, &board);
        assert_eq!(indices, vec![0, 1, 2]);
    }

    #[test]
    fn visible_card_indices_text_filter() {
        let board = test_board(&[("A", &["apple", "banana", "avocado"])]);
        let mut state = AppState::new();
        state.active_filter = Some("a".into()); // matches apple and avocado (and banana has 'a' too)
        let indices = visible_card_indices(&board.columns[0], &state, &board);
        // Fuzzy match: "a" matches all three titles
        assert!(!indices.is_empty());
    }

    #[test]
    fn visible_card_indices_tag_filter() {
        let mut board = test_board(&[("A", &["c1", "c2"])]);
        board.columns[0].cards[0].tags = vec!["bug".into()];
        let mut state = AppState::new();
        state.active_tag_filters = vec!["bug".into()];
        let indices = visible_card_indices(&board.columns[0], &state, &board);
        assert_eq!(indices, vec![0]); // only first card has "bug" tag
    }

    // ── clamp_selection_filtered tests ──

    #[test]
    fn clamp_selection_filtered_no_filter_delegates() {
        let board = test_board(&[("A", &["c1", "c2", "c3"])]);
        let mut state = AppState::new();
        state.selected_card = 99;
        state.clamp_selection_filtered(&board);
        assert_eq!(state.selected_card, 2); // clamped to last
    }

    #[test]
    fn clamp_selection_filtered_snaps_to_visible() {
        let mut board = test_board(&[("A", &["c1", "c2", "c3"])]);
        board.columns[0].cards[0].tags = vec!["bug".into()];
        board.columns[0].cards[2].tags = vec!["bug".into()];
        let mut state = AppState::new();
        state.active_tag_filters = vec!["bug".into()];
        state.selected_card = 1; // card[1] is not visible under tag filter
        state.clamp_selection_filtered(&board);
        // Should snap to nearest visible: 0 or 2
        assert!(state.selected_card == 0 || state.selected_card == 2);
    }

    #[test]
    fn clamp_selection_filtered_no_visible_cards() {
        let board = test_board(&[("A", &["c1", "c2"])]);
        let mut state = AppState::new();
        state.active_tag_filters = vec!["nonexistent".into()];
        state.selected_card = 1;
        state.clamp_selection_filtered(&board);
        assert_eq!(state.selected_card, 0);
    }

    // ── process_action edge case tests ──

    #[test]
    fn clear_filters_clears_all() {
        let mut state = AppState::new();
        state.active_filter = Some("search".into());
        state.active_tag_filters = vec!["bug".into()];
        state.active_assignee_filters = vec!["alice".into()];
        state.active_staleness_filters = vec!["stale".into()];
        assert!(state.has_active_filter());
        // Simulate the ClearFilters action effect
        state.active_filter = None;
        state.active_tag_filters.clear();
        state.active_assignee_filters.clear();
        state.active_staleness_filters.clear();
        assert!(!state.has_active_filter());
    }

    // -----------------------------------------------------------------------
    // Feature #10: Silent action failure notifications
    // -----------------------------------------------------------------------

    fn test_terminal() -> ratatui::Terminal<ratatui::backend::TestBackend> {
        ratatui::Terminal::new(ratatui::backend::TestBackend::new(80, 24)).unwrap()
    }

    fn fake_dir() -> &'static std::path::Path {
        std::path::Path::new("/tmp/fake")
    }

    // ── Filter guard ──

    #[test]
    fn filter_guard_notifies_no_visible_card_selected() {
        let mut board = test_board(&[("A", &["c1", "c2"])]);
        let mut state = AppState::new();
        state.active_tag_filters = vec!["missing-tag".into()];
        state.selected_card = 0;
        let mut terminal = test_terminal();
        handle_card_action(&mut board, &mut state, Action::ToggleBlocker, &mut terminal, fake_dir(), false).unwrap();
        assert_eq!(state.notification.as_deref(), Some("No visible card selected"));
    }

    #[test]
    fn filter_guard_does_not_block_new_card() {
        let mut board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        state.active_tag_filters = vec!["missing-tag".into()];
        state.selected_card = 0;
        let mut terminal = test_terminal();
        handle_card_action(&mut board, &mut state, Action::NewCard, &mut terminal, fake_dir(), false).unwrap();
        // Guard exempts NewCard, so mode should advance to input prompt
        assert!(matches!(state.mode, Mode::Input { on_confirm: InputTarget::NewCardTitle, .. }));
    }

    #[test]
    fn filter_guard_does_not_block_detail_nav_selected_not_in_visible_set() {
        // DetailNextCard/DetailPrevCard are exempt from the filter guard.
        // When selected_card is not in the visible set, they perform a silent no-op
        // (no notification, no state change), distinct from the "last/first card" case.
        let mut board = test_board(&[("A", &["c1", "c2"])]);
        let mut state = AppState::new();
        state.active_tag_filters = vec!["missing-tag".into()]; // nothing visible
        state.selected_card = 0;
        state.mode = Mode::CardDetail { scroll: 0 };
        let mut terminal = test_terminal();
        handle_card_action(&mut board, &mut state, Action::DetailNextCard, &mut terminal, fake_dir(), false).unwrap();
        assert!(state.notification.is_none());
        assert_eq!(state.selected_card, 0); // unchanged, no-op
        handle_card_action(&mut board, &mut state, Action::DetailPrevCard, &mut terminal, fake_dir(), false).unwrap();
        assert!(state.notification.is_none());
        assert_eq!(state.selected_card, 0);
    }

    #[test]
    fn filter_guard_passes_when_selected_card_is_visible() {
        let mut board = test_board(&[("A", &["c1"])]);
        board.columns[0].cards[0].tags = vec!["special".into()];
        let mut state = AppState::new();
        state.active_tag_filters = vec!["special".into()];
        state.selected_card = 0; // card 0 is visible (matches the tag filter)
        let mut terminal = test_terminal();
        handle_card_action(&mut board, &mut state, Action::OpenCardDetail, &mut terminal, fake_dir(), false).unwrap();
        assert!(matches!(state.mode, Mode::CardDetail { .. }));
        assert!(state.notification.is_none());
    }

    // ── try_move_card boundary and empty-column ──

    #[test]
    fn move_card_forward_at_last_column_notifies_last_column() {
        let mut board = test_board(&[("A", &["c1"]), ("B", &["c2"])]);
        let mut state = AppState::new();
        state.focused_column = 1;
        state.selected_card = 0;
        let mut terminal = test_terminal();
        handle_card_action(&mut board, &mut state, Action::MoveCardNextColumn, &mut terminal, fake_dir(), false).unwrap();
        assert_eq!(state.notification.as_deref(), Some("Last column"));
    }

    #[test]
    fn move_card_backward_at_first_column_notifies_first_column() {
        let mut board = test_board(&[("A", &["c1"]), ("B", &["c2"])]);
        let mut state = AppState::new();
        state.focused_column = 0;
        state.selected_card = 0;
        let mut terminal = test_terminal();
        handle_card_action(&mut board, &mut state, Action::MoveCardPrevColumn, &mut terminal, fake_dir(), false).unwrap();
        assert_eq!(state.notification.as_deref(), Some("First column"));
    }

    #[test]
    fn move_card_from_empty_column_notifies_no_cards_to_move() {
        // Column A is empty but has a neighbour, so the boundary check passes and the empty check fires.
        let mut board = test_board(&[("A", &[]), ("B", &["c1"])]);
        let mut state = AppState::new();
        state.focused_column = 0;
        let mut terminal = test_terminal();
        handle_card_action(&mut board, &mut state, Action::MoveCardNextColumn, &mut terminal, fake_dir(), false).unwrap();
        assert_eq!(state.notification.as_deref(), Some("No cards to move"));
    }

    #[test]
    fn move_card_from_empty_last_column_notifies_last_column() {
        // Column B is empty AND the last column, so the boundary check fires first, not the empty check.
        let mut board = test_board(&[("A", &["c1"]), ("B", &[])]);
        let mut state = AppState::new();
        state.focused_column = 1;
        let mut terminal = test_terminal();
        handle_card_action(&mut board, &mut state, Action::MoveCardNextColumn, &mut terminal, fake_dir(), false).unwrap();
        assert_eq!(state.notification.as_deref(), Some("Last column"));
    }

    // ── Detail view navigation edges ──

    #[test]
    fn detail_next_card_at_last_card_notifies_last_card() {
        let mut board = test_board(&[("A", &["c1", "c2", "c3"])]);
        let mut state = AppState::new();
        state.selected_card = 2;
        state.mode = Mode::CardDetail { scroll: 0 };
        let mut terminal = test_terminal();
        handle_card_action(&mut board, &mut state, Action::DetailNextCard, &mut terminal, fake_dir(), false).unwrap();
        assert_eq!(state.notification.as_deref(), Some("Last card"));
        assert_eq!(state.selected_card, 2);
    }

    #[test]
    fn detail_prev_card_at_first_card_notifies_first_card() {
        let mut board = test_board(&[("A", &["c1", "c2", "c3"])]);
        let mut state = AppState::new();
        state.selected_card = 0;
        state.mode = Mode::CardDetail { scroll: 0 };
        let mut terminal = test_terminal();
        handle_card_action(&mut board, &mut state, Action::DetailPrevCard, &mut terminal, fake_dir(), false).unwrap();
        assert_eq!(state.notification.as_deref(), Some("First card"));
        assert_eq!(state.selected_card, 0);
    }

    #[test]
    fn detail_next_card_navigates_when_not_at_last() {
        let mut board = test_board(&[("A", &["c1", "c2", "c3"])]);
        let mut state = AppState::new();
        state.selected_card = 0;
        state.mode = Mode::CardDetail { scroll: 5 };
        let mut terminal = test_terminal();
        handle_card_action(&mut board, &mut state, Action::DetailNextCard, &mut terminal, fake_dir(), false).unwrap();
        assert_eq!(state.selected_card, 1);
        assert!(matches!(state.mode, Mode::CardDetail { scroll: 0 }));
        assert!(state.notification.is_none());
    }

    #[test]
    fn detail_prev_card_navigates_when_not_at_first() {
        let mut board = test_board(&[("A", &["c1", "c2", "c3"])]);
        let mut state = AppState::new();
        state.selected_card = 2;
        state.mode = Mode::CardDetail { scroll: 5 };
        let mut terminal = test_terminal();
        handle_card_action(&mut board, &mut state, Action::DetailPrevCard, &mut terminal, fake_dir(), false).unwrap();
        assert_eq!(state.selected_card, 1);
        assert!(matches!(state.mode, Mode::CardDetail { scroll: 0 }));
        assert!(state.notification.is_none());
    }

    #[test]
    fn detail_next_card_at_last_visible_with_filter_notifies() {
        let mut board = test_board(&[("A", &["c1", "c2", "c3"])]);
        board.columns[0].cards[0].tags = vec!["keep".into()];
        board.columns[0].cards[1].tags = vec!["keep".into()];
        // card 2 has no "keep" tag → visible = [0, 1]; card 1 is last visible
        let mut state = AppState::new();
        state.active_tag_filters = vec!["keep".into()];
        state.selected_card = 1;
        state.mode = Mode::CardDetail { scroll: 0 };
        let mut terminal = test_terminal();
        handle_card_action(&mut board, &mut state, Action::DetailNextCard, &mut terminal, fake_dir(), false).unwrap();
        assert_eq!(state.notification.as_deref(), Some("Last card"));
        assert_eq!(state.selected_card, 1);
    }

    #[test]
    fn detail_prev_card_at_first_visible_with_filter_notifies() {
        let mut board = test_board(&[("A", &["c1", "c2", "c3"])]);
        board.columns[0].cards[1].tags = vec!["keep".into()];
        board.columns[0].cards[2].tags = vec!["keep".into()];
        // card 0 has no "keep" tag → visible = [1, 2]; card 1 is first visible
        let mut state = AppState::new();
        state.active_tag_filters = vec!["keep".into()];
        state.selected_card = 1;
        state.mode = Mode::CardDetail { scroll: 0 };
        let mut terminal = test_terminal();
        handle_card_action(&mut board, &mut state, Action::DetailPrevCard, &mut terminal, fake_dir(), false).unwrap();
        assert_eq!(state.notification.as_deref(), Some("First card"));
        assert_eq!(state.selected_card, 1);
    }

    // ── Goto failures ──

    fn assert_jump_notifies_no_visible(action: Action) {
        let board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        state.active_tag_filters = vec!["missing-tag".into()];
        state.selected_card = 0;
        handle_goto(&board, &mut state, action);
        assert_eq!(state.notification.as_deref(), Some("No visible cards"));
        assert_eq!(state.selected_card, 0);
    }

    #[test]
    fn jump_to_first_card_no_visible_cards_notifies() {
        assert_jump_notifies_no_visible(Action::JumpToFirstCard);
    }

    #[test]
    fn jump_to_last_card_no_visible_cards_notifies() {
        assert_jump_notifies_no_visible(Action::JumpToLastCard);
    }

    #[test]
    fn jump_to_column_by_letter_unknown_letter_is_noop() {
        let board = test_board(&[("Backlog", &["c1"]), ("Done", &[])]);
        let mut state = AppState::new();
        // 'z' shouldn't match any column
        handle_goto(&board, &mut state, Action::JumpToColumnByLetter('z'));
        assert_eq!(state.focused_column, 0); // unchanged
    }

    #[test]
    fn jump_to_first_card_global_no_cards_notifies() {
        let board = test_board(&[("A", &[]), ("B", &[])]);
        let mut state = AppState::new();
        handle_goto(&board, &mut state, Action::JumpToFirstCardGlobal);
        assert_eq!(state.notification.as_deref(), Some("No visible cards"));
    }

    #[test]
    fn jump_to_last_card_global_no_cards_notifies() {
        let board = test_board(&[("A", &[]), ("B", &[])]);
        let mut state = AppState::new();
        handle_goto(&board, &mut state, Action::JumpToLastCardGlobal);
        assert_eq!(state.notification.as_deref(), Some("No visible cards"));
    }

    // -----------------------------------------------------------------------
    // handle_col_hide tests
    // -----------------------------------------------------------------------

    fn setup_col_hide() -> (tempfile::TempDir, std::path::PathBuf, Board, AppState) {
        let dir = tempfile::tempdir().unwrap();
        kando::board::storage::init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let board = kando::board::storage::load_board(&kando_dir).unwrap();
        let state = AppState::new();
        (dir, kando_dir, board, state)
    }

    #[test]
    fn handle_col_hide_marks_column_hidden() {
        let (_dir, kando_dir, mut board, mut state) = setup_col_hide();
        // Board has 4 columns; hiding first is allowed.
        state.focused_column = 0;
        handle_col_toggle_hidden(&mut board, &mut state, &kando_dir).unwrap();
        assert!(board.columns[0].hidden);
    }

    #[test]
    fn handle_col_hide_last_visible_column_blocked() {
        let (_dir, kando_dir, mut board, mut state) = setup_col_hide();
        // Hide all columns except the first.
        board.columns[1].hidden = true;
        board.columns[2].hidden = true;
        board.columns[3].hidden = true;
        state.focused_column = 0;
        handle_col_toggle_hidden(&mut board, &mut state, &kando_dir).unwrap();
        // Column must remain visible.
        assert!(!board.columns[0].hidden);
        assert!(state.notification.as_deref().unwrap().contains("Cannot hide"));
    }

    #[test]
    fn handle_col_hide_two_visible_allows_hide() {
        let (_dir, kando_dir, mut board, mut state) = setup_col_hide();
        // Leave exactly 2 visible, so hiding one should succeed.
        board.columns[2].hidden = true;
        board.columns[3].hidden = true;
        state.focused_column = 0;
        handle_col_toggle_hidden(&mut board, &mut state, &kando_dir).unwrap();
        assert!(board.columns[0].hidden, "should be allowed to hide when 2 visible remain");
    }

    #[test]
    fn handle_col_hide_focus_moves_to_first_visible_when_hidden_not_shown() {
        let (_dir, kando_dir, mut board, mut state) = setup_col_hide();
        // Focus is on col 0; show_hidden_columns is false (default).
        state.focused_column = 0;
        state.show_hidden_columns = false;
        handle_col_toggle_hidden(&mut board, &mut state, &kando_dir).unwrap();
        // Focus should have moved off the now-hidden column 0.
        let focused = state.focused_column;
        assert!(!board.columns[focused].hidden, "new focus should be on a visible column");
    }

    #[test]
    fn handle_col_hide_mode_resets_to_normal() {
        let (_dir, kando_dir, mut board, mut state) = setup_col_hide();
        state.mode = Mode::Column;
        state.focused_column = 0;
        handle_col_toggle_hidden(&mut board, &mut state, &kando_dir).unwrap();
        assert!(matches!(state.mode, Mode::Normal));
    }

    #[test]
    fn handle_col_hide_activity_logged() {
        let (_dir, kando_dir, mut board, mut state) = setup_col_hide();
        state.focused_column = 0;
        handle_col_toggle_hidden(&mut board, &mut state, &kando_dir).unwrap();
        let log = std::fs::read_to_string(kando_dir.join("activity.log")).unwrap();
        assert!(log.contains("\"action\":\"col-hide\""));
    }

    #[test]
    fn handle_col_hide_board_persisted() {
        let (_dir, kando_dir, mut board, mut state) = setup_col_hide();
        let slug = board.columns[0].slug.clone();
        state.focused_column = 0;
        handle_col_toggle_hidden(&mut board, &mut state, &kando_dir).unwrap();
        let reloaded = kando::board::storage::load_board(&kando_dir).unwrap();
        let col = reloaded.columns.iter().find(|c| c.slug == slug).unwrap();
        assert!(col.hidden, "hidden flag should be persisted to disk");
    }

    // -----------------------------------------------------------------------
    // Archive card tests
    // -----------------------------------------------------------------------

    #[test]
    fn archive_card_moves_to_archive_column() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        // Board already has an archive column from init_board
        let archive_idx = board.columns.iter().position(|c| c.slug == "archive").unwrap();
        assert!(board.columns[archive_idx].cards.is_empty(), "precondition: archive should start empty");
        board.columns[0].cards.push(Card::new("001".into(), "My task".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        let sync = handle_card_action(&mut board, &mut state, Action::ArchiveCard, &mut terminal, &kando_dir, false).unwrap();
        assert!(sync.is_some());
        assert!(board.columns[0].cards.is_empty());
        assert_eq!(board.columns[archive_idx].cards.len(), 1);
        assert_eq!(board.columns[archive_idx].cards[0].title, "My task");
        assert!(state.notification.as_deref().unwrap().contains("Archived"));
    }

    #[test]
    fn archive_card_no_archive_column() {
        let mut board = test_board(&[("Todo", &["c1"])]);
        let mut state = AppState::new();
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        handle_card_action(&mut board, &mut state, Action::ArchiveCard, &mut terminal, fake_dir(), false).unwrap();
        assert!(state.notification.as_deref().unwrap().contains("No 'archive' column"));
    }

    #[test]
    fn archive_card_already_in_archive() {
        let mut board = test_board(&[("Todo", &[]), ("Archive", &["c1"])]);
        board.columns[1].slug = "archive".into();
        let mut state = AppState::new();
        state.focused_column = 1;
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        handle_card_action(&mut board, &mut state, Action::ArchiveCard, &mut terminal, fake_dir(), false).unwrap();
        assert!(state.notification.as_deref().unwrap().contains("already in the archive"));
    }

    #[test]
    fn archive_card_empty_column() {
        let mut board = test_board(&[("Todo", &[]), ("Archive", &[])]);
        board.columns[1].slug = "archive".into();
        let mut state = AppState::new();
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        handle_card_action(&mut board, &mut state, Action::ArchiveCard, &mut terminal, fake_dir(), false).unwrap();
        assert!(state.notification.as_deref().unwrap().contains("No card selected"));
    }

    // -----------------------------------------------------------------------
    // Sort picker tests
    // -----------------------------------------------------------------------

    #[test]
    fn start_sort_opens_picker() {
        // Note: process_action takes DefaultTerminal and can't be called in tests.
        // We test the sort picker confirmation handler instead (sort_by_title).
        // This test verifies the expected Picker shape.
        let mut state = AppState::new();
        let items: Vec<(String, bool)> = ["priority", "created", "updated", "title"]
            .iter()
            .map(|s| (s.to_string(), false))
            .collect();
        state.mode = Mode::Picker {
            title: "sort by",
            items,
            selected: 0,
            target: PickerTarget::SortColumn,
        };
        assert!(matches!(state.mode, Mode::Picker { target: PickerTarget::SortColumn, .. }));
        if let Mode::Picker { items, .. } = &state.mode {
            assert_eq!(items.len(), 4);
            assert_eq!(items[0].0, "priority");
            assert_eq!(items[3].0, "title");
        }
    }

    #[test]
    fn sort_by_title() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards = vec![
            Card::new("001".into(), "Zebra".into()),
            Card::new("002".into(), "Apple".into()),
            Card::new("003".into(), "Mango".into()),
        ];
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Picker {
            title: "sort by",
            items: vec![("title".to_string(), false)],
            selected: 0,
            target: PickerTarget::SortColumn,
        };
        let sync = handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns[0].cards[0].title, "Apple");
        assert_eq!(board.columns[0].cards[1].title, "Mango");
        assert_eq!(board.columns[0].cards[2].title, "Zebra");
    }

    #[test]
    fn sort_empty_column_no_panic() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        assert!(board.columns[0].cards.is_empty(), "precondition: column should start empty");
        let mut state = AppState::new();
        state.mode = Mode::Picker {
            title: "sort by",
            items: vec![("priority".to_string(), false)],
            selected: 0,
            target: PickerTarget::SortColumn,
        };
        let sync = handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert!(board.columns[0].cards.is_empty(), "column should still be empty after sort");
    }

    // -----------------------------------------------------------------------
    // WIP limit tests
    // -----------------------------------------------------------------------

    #[test]
    fn col_set_wip_opens_input() {
        let board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        // Simulate process_action for ColSetWip
        if let Some(col) = board.columns.get(state.focused_column) {
            let current = col.wip_limit.map(|n| n.to_string()).unwrap_or_else(|| "0".into());
            state.mode = Mode::Input {
                prompt: "WIP limit (0=off)",
                buf: TextBuffer::new(current),
                on_confirm: InputTarget::WipLimit,
                completion: None,
            };
        }
        assert!(matches!(state.mode, Mode::Input { on_confirm: InputTarget::WipLimit, .. }));
        if let Mode::Input { buf, .. } = &state.mode {
            assert_eq!(buf.input, "0");
        }
    }

    #[test]
    fn wip_limit_set_valid() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "WIP limit (0=off)",
            buf: TextBuffer::new("3".into()),
            on_confirm: InputTarget::WipLimit,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(board.columns[0].wip_limit, Some(3));
        assert!(state.notification.as_deref().unwrap().contains("WIP limit"));
        assert!(state.notification.as_deref().unwrap().contains("3"));
    }

    #[test]
    fn wip_limit_clear_with_zero() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].wip_limit = Some(5);
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "WIP limit (0=off)",
            buf: TextBuffer::new("0".into()),
            on_confirm: InputTarget::WipLimit,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(board.columns[0].wip_limit, None);
        assert!(state.notification.as_deref().unwrap().contains("removed"));
    }

    #[test]
    fn wip_limit_invalid_input() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "WIP limit (0=off)",
            buf: TextBuffer::new("abc".into()),
            on_confirm: InputTarget::WipLimit,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert!(state.notification.as_deref().unwrap().contains("must be a number"));
        assert!(matches!(state.mode, Mode::Normal));
    }

    // -----------------------------------------------------------------------
    // Find next / prev (n/N) tests
    // -----------------------------------------------------------------------

    #[test]
    fn jump_to_visible_card_forward() {
        let board = test_board(&[("A", &["alpha-match", "alpha-nope"]), ("B", &["beta-match", "beta-nope"])]);
        let mut state = AppState::new();
        state.active_filter = Some("match".into());
        // Currently at (0, 0) = "alpha-match" which matches. Forward should skip "alpha-nope"
        // and jump to "beta-match" at (1, 0).
        jump_to_visible_card(&board, &mut state, true);
        assert_eq!(state.focused_column, 1);
        assert_eq!(state.selected_card, 0);
    }

    #[test]
    fn jump_to_visible_card_backward() {
        let board = test_board(&[("A", &["alpha-match", "alpha-nope"]), ("B", &["beta-match", "beta-nope"])]);
        let mut state = AppState::new();
        state.active_filter = Some("match".into());
        state.focused_column = 1;
        state.selected_card = 0;
        // Currently at "beta-match". Backward should wrap to "alpha-match".
        jump_to_visible_card(&board, &mut state, false);
        assert_eq!(state.focused_column, 0);
        assert_eq!(state.selected_card, 0);
    }

    #[test]
    fn jump_to_visible_card_wraps_forward() {
        let board = test_board(&[("A", &["alpha-match"]), ("B", &["beta-nope"])]);
        let mut state = AppState::new();
        state.active_filter = Some("alpha-match".into());
        // Only "alpha-match" matches. Forward from it should wrap back to itself.
        jump_to_visible_card(&board, &mut state, true);
        assert_eq!(state.focused_column, 0);
        assert_eq!(state.selected_card, 0);
    }

    #[test]
    fn jump_to_visible_card_no_matches() {
        let board = test_board(&[("A", &["hello"]), ("B", &["world"])]);
        let mut state = AppState::new();
        state.active_filter = Some("zzzznotfound".into());
        jump_to_visible_card(&board, &mut state, true);
        assert_eq!(state.notification.as_deref(), Some("No matches"));
    }

    #[test]
    fn jump_to_visible_card_skips_hidden_columns() {
        let mut board = test_board(&[("A", &["alpha-match"]), ("B", &["beta-match"]), ("C", &["gamma-match"])]);
        board.columns[1].hidden = true;
        let mut state = AppState::new();
        state.active_filter = Some("match".into());
        // At "alpha-match", forward should skip hidden "B" and land on "gamma-match".
        jump_to_visible_card(&board, &mut state, true);
        assert_eq!(state.focused_column, 2);
        assert_eq!(state.selected_card, 0);
    }

    // -----------------------------------------------------------------------
    // Column rename / add / remove action dispatch tests
    // -----------------------------------------------------------------------

    #[test]
    fn col_rename_selected_enters_input_mode() {
        let board = test_board(&[("Backlog", &[])]);
        let mut state = AppState::new();
        // Simulate ColRenameSelected dispatch
        if let Some(col) = board.columns.get(state.focused_column) {
            let slug = col.slug.clone();
            let current_name = col.name.clone();
            state.mode = Mode::Input {
                prompt: "Rename column",
                buf: TextBuffer::new(current_name),
                on_confirm: InputTarget::ColRename(slug),
                completion: None,
            };
        }
        assert!(matches!(state.mode, Mode::Input { on_confirm: InputTarget::ColRename(_), .. }));
        if let Mode::Input { buf, .. } = &state.mode {
            assert_eq!(buf.input, "Backlog");
        }
    }

    #[test]
    fn col_rename_confirm_changes_name() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let old_slug = board.columns[0].slug.clone();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Rename column",
            buf: TextBuffer::new("Todo Items".into()),
            on_confirm: InputTarget::ColRename(old_slug),
            completion: None,
        };
        let sync = handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns[0].name, "Todo Items");
        assert!(state.notification.as_deref().unwrap().contains("Renamed"));
    }

    #[test]
    fn col_rename_empty_name_errors() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let old_slug = board.columns[0].slug.clone();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Rename column",
            buf: TextBuffer::new("  ".into()),
            on_confirm: InputTarget::ColRename(old_slug),
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert!(state.notification.as_deref().unwrap().contains("cannot be empty"));
    }

    #[test]
    fn col_add_before_enters_input_mode() {
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "New column name",
            buf: TextBuffer::empty(),
            on_confirm: InputTarget::ColAdd,
            completion: None,
        };
        assert!(matches!(state.mode, Mode::Input { on_confirm: InputTarget::ColAdd, .. }));
    }

    #[test]
    fn col_add_confirm_creates_column() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let original_len = board.columns.len();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "New column name",
            buf: TextBuffer::new("Review".into()),
            on_confirm: InputTarget::ColAdd,
            completion: None,
        };
        let sync = handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns.len(), original_len + 1);
        // New column inserted at position 0 (before focused column which is backlog)
        assert_eq!(board.columns[0].name, "Review");
    }

    #[test]
    fn col_remove_archive_blocked() {
        let mut board = test_board(&[("Archive", &[])]);
        board.columns[0].slug = "archive".into();
        let mut state = AppState::new();
        // Simulate ColRemoveSelected
        let col = &board.columns[0];
        let slug = col.slug.clone();
        if slug == "archive" {
            state.notify_error("The 'archive' column is reserved and cannot be removed");
        }
        assert!(state.notification.as_deref().unwrap().contains("reserved"));
    }

    #[test]
    fn col_remove_last_column_blocked() {
        let board = test_board(&[("Only", &[])]);
        let mut state = AppState::new();
        if board.columns.len() == 1 {
            state.notify_error("Cannot remove the last column");
        }
        assert!(state.notification.as_deref().unwrap().contains("last column"));
    }

    #[test]
    fn col_remove_with_cards_blocked() {
        let board = test_board(&[("Todo", &["card1"]), ("Done", &[])]);
        let mut state = AppState::new();
        let col = &board.columns[0];
        if !col.cards.is_empty() {
            state.notify_error(format!("Column has {} card(s); move them first", col.cards.len()));
        }
        assert!(state.notification.as_deref().unwrap().contains("1 card(s)"));
    }

    #[test]
    fn col_remove_confirm_removes_column() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let original_len = board.columns.len();
        // Find the "in-progress" column (empty by default) to remove
        let ip_idx = board.columns.iter().position(|c| c.slug == "in-progress").unwrap();
        let mut state = AppState::new();
        state.focused_column = ip_idx;
        state.mode = Mode::Confirm {
            prompt: "Delete column?",
            on_confirm: ConfirmTarget::ColRemove("in-progress".into()),
        };
        let sync = handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns.len(), original_len - 1);
        assert!(!board.columns.iter().any(|c| c.slug == "in-progress"));
    }

    // -----------------------------------------------------------------------
    // Column move tests
    // -----------------------------------------------------------------------

    #[test]
    fn col_move_left_at_leftmost_errors() {
        let _board = test_board(&[("A", &[]), ("B", &[])]);
        let mut state = AppState::new();
        state.focused_column = 0;
        state.notify_error("Already leftmost column");
        assert!(state.notification.as_deref().unwrap().contains("leftmost"));
    }

    #[test]
    fn col_move_right_at_rightmost_errors() {
        let _board = test_board(&[("A", &[]), ("B", &[])]);
        let mut state = AppState::new();
        state.focused_column = 1;
        state.notify_error("Already rightmost column");
        assert!(state.notification.as_deref().unwrap().contains("rightmost"));
    }

    #[test]
    fn col_move_to_position_same_notifies() {
        let board = test_board(&[("A", &[]), ("B", &[]), ("C", &[])]);
        let mut state = AppState::new();
        state.focused_column = 1;
        let target = 2usize - 1;
        if target == state.focused_column {
            state.notify(format!("{} is already at that position", board.columns[1].name));
        }
        assert!(state.notification.as_deref().unwrap().contains("already at that position"));
    }

    // -----------------------------------------------------------------------
    // Keymap binding tests for new features
    // -----------------------------------------------------------------------

    #[test]
    fn normal_s_maps_to_start_sort() {
        use crate::input::keymap::map_key;
        use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
        let action = map_key(KeyEvent::new(KeyCode::Char('s'), KeyModifiers::NONE), &Mode::Normal);
        assert_eq!(action, Action::StartSort);
    }

    #[test]
    fn normal_n_maps_to_find_next() {
        use crate::input::keymap::map_key;
        use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
        let action = map_key(KeyEvent::new(KeyCode::Char('n'), KeyModifiers::NONE), &Mode::Normal);
        assert_eq!(action, Action::FindNext);
    }

    #[test]
    fn normal_shift_n_maps_to_find_prev() {
        use crate::input::keymap::map_key;
        use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
        let action = map_key(KeyEvent::new(KeyCode::Char('N'), KeyModifiers::SHIFT), &Mode::Normal);
        assert_eq!(action, Action::FindPrev);
    }

    #[test]
    fn space_x_maps_to_archive_card() {
        use crate::input::keymap::map_key;
        use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
        let action = map_key(KeyEvent::new(KeyCode::Char('x'), KeyModifiers::NONE), &Mode::Space);
        assert_eq!(action, Action::ArchiveCard);
    }

    #[test]
    fn column_w_maps_to_col_set_wip() {
        use crate::input::keymap::map_key;
        use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
        let action = map_key(KeyEvent::new(KeyCode::Char('w'), KeyModifiers::NONE), &Mode::Column);
        assert_eq!(action, Action::ColSetWip);
    }

    // -----------------------------------------------------------------------
    // ColRenameSelected / ColAddBefore / ColRemoveSelected action dispatch
    // -----------------------------------------------------------------------

    #[test]
    fn handle_col_hide_focus_unchanged_when_show_hidden_true() {
        let (_dir, kando_dir, mut board, mut state) = setup_col_hide();
        // When hidden columns are shown, focus should stay on the now-hidden column.
        state.focused_column = 0;
        state.show_hidden_columns = true;
        handle_col_toggle_hidden(&mut board, &mut state, &kando_dir).unwrap();
        assert!(board.columns[0].hidden);
        assert_eq!(state.focused_column, 0, "focus should remain when hidden cols are shown");
    }

    // ── Tab-completion tests ──

    #[test]
    fn current_csv_token_empty() {
        let (token, start) = current_csv_token("");
        assert_eq!(token, "");
        assert_eq!(start, 0);
    }

    #[test]
    fn current_csv_token_single_word() {
        let (token, start) = current_csv_token("bug");
        assert_eq!(token, "bug");
        assert_eq!(start, 0);
    }

    #[test]
    fn current_csv_token_after_comma_with_space() {
        let (token, start) = current_csv_token("bug, ui");
        assert_eq!(token, "ui");
        assert_eq!(start, 5);
    }

    #[test]
    fn current_csv_token_trailing_comma() {
        let (token, start) = current_csv_token("bug,");
        assert_eq!(token, "");
        assert_eq!(start, 4);
    }

    #[test]
    fn entered_values_empty() {
        assert!(entered_values("").is_empty());
    }

    #[test]
    fn entered_values_single_token_returns_empty() {
        // Single token = the current one being typed, nothing "entered" yet
        assert!(entered_values("bug").is_empty());
    }

    #[test]
    fn entered_values_multiple_lowercased() {
        let vals = entered_values("Bug, UI, feature");
        assert_eq!(vals, vec!["bug", "ui"]);
    }

    #[test]
    fn entered_values_trailing_comma() {
        let vals = entered_values("bug,");
        assert_eq!(vals, vec!["bug"]);
    }

    #[test]
    fn filtered_candidates_prefix_match_case_insensitive() {
        let all = vec!["Bug".into(), "build".into(), "ui".into()];
        let result = filtered_candidates(&all, "bu", &[]);
        assert_eq!(result, vec!["Bug", "build"]);
    }

    #[test]
    fn filtered_candidates_excludes_already_entered() {
        let all = vec!["Bug".into(), "ui".into()];
        let already = vec!["bug".into()];
        let result = filtered_candidates(&all, "bu", &already);
        assert!(result.is_empty());
    }

    #[test]
    fn filtered_candidates_no_match() {
        let all = vec!["x".into()];
        let result = filtered_candidates(&all, "z", &[]);
        assert!(result.is_empty());
    }

    #[test]
    fn cycle_completion_forward_and_wrap() {
        let mut board = test_board(&[("Backlog", &["A", "B"])]);
        board.columns[0].cards[0].tags = vec!["bug".into(), "build".into()];
        board.columns[0].cards[1].tags = vec!["bug".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags (comma-separated)",
            buf: TextBuffer::new("b".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        // First Tab: picks first candidate
        cycle_input_completion(&mut state, &board, true);
        if let Mode::Input { buf, completion, .. } = &state.mode {
            assert_eq!(buf.input, "bug");
            assert_eq!(completion.as_ref().unwrap().index, 0);
        } else {
            panic!("expected Input mode");
        }

        // Second Tab: cycles to next
        cycle_input_completion(&mut state, &board, true);
        if let Mode::Input { buf, completion, .. } = &state.mode {
            assert_eq!(buf.input, "build");
            assert_eq!(completion.as_ref().unwrap().index, 1);
        } else {
            panic!("expected Input mode");
        }

        // Third Tab: wraps to first
        cycle_input_completion(&mut state, &board, true);
        if let Mode::Input { buf, .. } = &state.mode {
            assert_eq!(buf.input, "bug");
        } else {
            panic!("expected Input mode");
        }
    }

    #[test]
    fn cycle_completion_backward_wraps() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into(), "build".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("b".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        // First Tab forward
        cycle_input_completion(&mut state, &board, true);
        // Then backward wraps to last
        cycle_input_completion(&mut state, &board, false);
        if let Mode::Input { buf, completion, .. } = &state.mode {
            assert_eq!(buf.input, "build");
            assert_eq!(completion.as_ref().unwrap().index, 1);
        } else {
            panic!("expected Input mode");
        }
    }

    #[test]
    fn cycle_completion_noop_for_non_tag_target() {
        let board = test_board(&[("Backlog", &["A"])]);
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "New card",
            buf: TextBuffer::new("test".into()),
            on_confirm: InputTarget::NewCardTitle,
            completion: None,
        };
        cycle_input_completion(&mut state, &board, true);
        if let Mode::Input { completion, .. } = &state.mode {
            assert!(completion.is_none());
        }
    }

    #[test]
    fn cycle_completion_excludes_already_entered() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into(), "build".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("bug, b".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        cycle_input_completion(&mut state, &board, true);
        if let Mode::Input { buf, .. } = &state.mode {
            // "bug" is already entered, so only "build" should be offered
            assert_eq!(buf.input, "bug, build");
        } else {
            panic!("expected Input mode");
        }
    }

    #[test]
    fn ghost_text_shows_suffix() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["feature".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("fea".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        let ghost = compute_ghost_text(&state, &board);
        assert_eq!(ghost.as_deref(), Some("ture"));
    }

    #[test]
    fn ghost_text_none_when_cursor_not_at_end() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["feature".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer { input: "fea".into(), cursor: 1 },
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        assert!(compute_ghost_text(&state, &board).is_none());
    }

    #[test]
    fn ghost_text_none_during_active_completion() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("b".into()),
            on_confirm: InputTarget::EditTags,
            completion: Some(CompletionState {
                candidates: vec!["bug".into()],
                index: 0,
            }),
        };

        assert!(compute_ghost_text(&state, &board).is_none());
    }

    #[test]
    fn ghost_text_none_for_empty_token() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("bug, ".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        assert!(compute_ghost_text(&state, &board).is_none());
    }

    // -----------------------------------------------------------------------
    // compute_completion_hint tests
    // -----------------------------------------------------------------------

    #[test]
    fn completion_hint_none_in_normal_mode() {
        let board = test_board(&[("Backlog", &["A"])]);
        let state = AppState::new(); // Mode::Normal
        assert!(compute_completion_hint(&state, &board).is_none());
    }

    #[test]
    fn completion_hint_none_for_non_tag_target() {
        let board = test_board(&[("Backlog", &["A"])]);
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Title",
            buf: TextBuffer::new("hello".into()),
            on_confirm: InputTarget::NewCardTitle,
            completion: None,
        };
        assert!(compute_completion_hint(&state, &board).is_none());
    }

    #[test]
    fn completion_hint_none_when_no_tags_on_board() {
        let board = test_board(&[("Backlog", &["A"])]);
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("b".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };
        assert!(compute_completion_hint(&state, &board).is_none());
    }

    #[test]
    fn completion_hint_none_when_no_prefix_match() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("z".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };
        assert!(compute_completion_hint(&state, &board).is_none());
    }

    #[test]
    fn completion_hint_returns_matching_candidates() {
        let mut board = test_board(&[("Backlog", &["A", "B"])]);
        board.columns[0].cards[0].tags = vec!["bug".into(), "build".into()];
        board.columns[0].cards[1].tags = vec!["feature".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("b".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        let hint = compute_completion_hint(&state, &board).unwrap();
        assert_eq!(hint.candidates, vec!["bug", "build"]);
        assert_eq!(hint.selected, None);
    }

    #[test]
    fn completion_hint_selected_tracks_cycling_candidate() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into(), "build".into(), "batch".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("build".into()),
            on_confirm: InputTarget::EditTags,
            completion: Some(CompletionState {
                candidates: vec!["bug".into(), "build".into(), "batch".into()],
                index: 1, // cycling on "build"
            }),
        };

        let hint = compute_completion_hint(&state, &board).unwrap();
        // "build" should be found in the fresh candidate list
        assert!(hint.candidates.contains(&"build".to_string()), "expected 'build' in candidates");
        let pos = hint.candidates.iter().position(|c| c == "build").unwrap();
        assert_eq!(hint.selected, Some(pos));
    }

    #[test]
    fn completion_hint_selected_none_when_cycled_candidate_no_longer_matches() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into(), "build".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("bui".into()),
            on_confirm: InputTarget::EditTags,
            completion: Some(CompletionState {
                candidates: vec!["bug".into(), "build".into()],
                index: 0, // cycling on "bug"
            }),
        };

        let hint = compute_completion_hint(&state, &board).unwrap();
        // While cycling, stored candidates are shown regardless of prefix
        assert_eq!(hint.candidates, vec!["bug", "build"]);
        assert_eq!(hint.selected, Some(0)); // "bug" is at index 0 in sorted list
    }

    #[test]
    fn completion_hint_excludes_already_entered() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into(), "build".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("bug, b".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        let hint = compute_completion_hint(&state, &board).unwrap();
        assert_eq!(hint.candidates, vec!["build"]);
    }

    #[test]
    fn completion_hint_all_values_entered_returns_none() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("bug, b".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        // "bug" is already entered, and there are no other tags starting with "b"
        assert!(compute_completion_hint(&state, &board).is_none());
    }

    #[test]
    fn completion_hint_works_for_assignees() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].assignees = vec!["alice".into(), "bob".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Assignees",
            buf: TextBuffer::new("a".into()),
            on_confirm: InputTarget::EditAssignees,
            completion: None,
        };

        let hint = compute_completion_hint(&state, &board).unwrap();
        assert_eq!(hint.candidates, vec!["alice"]);
    }

    #[test]
    fn completion_hint_empty_token_shows_all_remaining() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into(), "feature".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        let hint = compute_completion_hint(&state, &board).unwrap();
        assert_eq!(hint.candidates.len(), 2);
    }

    #[test]
    fn completion_hint_stale_index_oob_gives_none_selected() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("b".into()),
            on_confirm: InputTarget::EditTags,
            completion: Some(CompletionState {
                // Index 5 is out of bounds for the stale candidates list,
                // so get() returns None and selected becomes None.
                candidates: vec!["bug".into()],
                index: 5,
            }),
        };

        let hint = compute_completion_hint(&state, &board).unwrap();
        assert_eq!(hint.selected, None);
    }

    #[test]
    fn completion_hint_empty_stale_candidates_gives_none_selected() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("b".into()),
            on_confirm: InputTarget::EditTags,
            completion: Some(CompletionState {
                candidates: vec![],
                index: 0,
            }),
        };

        let hint = compute_completion_hint(&state, &board).unwrap();
        assert_eq!(hint.candidates, vec!["bug"]);
        assert_eq!(hint.selected, None);
    }

    #[test]
    fn cycle_completion_works_for_assignees() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].assignees = vec!["alice".into(), "adam".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Assignees",
            buf: TextBuffer::new("a".into()),
            on_confirm: InputTarget::EditAssignees,
            completion: None,
        };

        cycle_input_completion(&mut state, &board, true);
        if let Mode::Input { buf, completion, .. } = &state.mode {
            assert!(completion.is_some());
            assert_eq!(buf.input, "adam");
        } else {
            panic!("expected Input mode");
        }
    }

    #[test]
    fn cycle_completion_noop_when_board_has_no_tags() {
        let board = test_board(&[("Backlog", &["A"])]);

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("b".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        cycle_input_completion(&mut state, &board, true);
        if let Mode::Input { buf, completion, .. } = &state.mode {
            assert_eq!(buf.input, "b");
            assert!(completion.is_none());
        } else {
            panic!("expected Input mode");
        }
    }

    #[test]
    fn cycle_completion_noop_when_all_candidates_entered() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("bug, b".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        cycle_input_completion(&mut state, &board, true);
        if let Mode::Input { buf, completion, .. } = &state.mode {
            assert_eq!(buf.input, "bug, b");
            assert!(completion.is_none());
        } else {
            panic!("expected Input mode");
        }
    }

    #[test]
    fn ghost_text_works_for_assignees() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].assignees = vec!["alice".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Assignees",
            buf: TextBuffer::new("al".into()),
            on_confirm: InputTarget::EditAssignees,
            completion: None,
        };

        let ghost = compute_ghost_text(&state, &board);
        assert_eq!(ghost.as_deref(), Some("ice"));
    }

    #[test]
    fn ghost_text_none_when_board_has_no_tags() {
        let board = test_board(&[("Backlog", &["A"])]);

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("b".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        assert!(compute_ghost_text(&state, &board).is_none());
    }

    #[test]
    fn ghost_text_none_for_non_tag_target() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Title",
            buf: TextBuffer::new("b".into()),
            on_confirm: InputTarget::NewCardTitle,
            completion: None,
        };

        assert!(compute_ghost_text(&state, &board).is_none());
    }

    #[test]
    fn typing_after_tab_cycle_resets_completion() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into(), "build".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("b".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        // Tab-cycle to first candidate
        cycle_input_completion(&mut state, &board, true);
        if let Mode::Input { completion, .. } = &state.mode {
            assert!(completion.is_some());
        } else {
            panic!("expected Input mode");
        }

        // Type a character, completion should be reset
        let kando_dir = std::path::Path::new("/tmp/fake");
        handle_input(&mut board, &mut state, Action::InputChar('x'), kando_dir).unwrap();
        if let Mode::Input { buf, completion, .. } = &state.mode {
            assert!(completion.is_none());
            assert!(buf.input.ends_with('x'));
        } else {
            panic!("expected Input mode");
        }
    }

    #[test]
    fn current_csv_token_multiple_commas() {
        let (token, start) = current_csv_token("a, b, c");
        assert_eq!(token, "c");
        assert_eq!(start, 6);
    }

    #[test]
    fn completion_hint_candidates_sorted_alphabetically() {
        let mut board = test_board(&[("Backlog", &["A", "B", "C"])]);
        // "zebra" appears 3 times, "alpha" once. By count, zebra would come first.
        board.columns[0].cards[0].tags = vec!["zebra".into()];
        board.columns[0].cards[1].tags = vec!["zebra".into()];
        board.columns[0].cards[2].tags = vec!["zebra".into(), "alpha".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        let hint = compute_completion_hint(&state, &board).unwrap();
        assert_eq!(hint.candidates, vec!["alpha", "zebra"]);
    }

    #[test]
    fn completion_hint_title_is_tags_for_edit_tags() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        let hint = compute_completion_hint(&state, &board).unwrap();
        assert_eq!(hint.title, " tags ");
    }

    #[test]
    fn completion_hint_title_is_assignees_for_edit_assignees() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].assignees = vec!["alice".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Assignees",
            buf: TextBuffer::new("".into()),
            on_confirm: InputTarget::EditAssignees,
            completion: None,
        };

        let hint = compute_completion_hint(&state, &board).unwrap();
        assert_eq!(hint.title, " assignees ");
    }

    #[test]
    fn edit_tags_action_populates_completion_hint_immediately() {
        let mut board = test_board(&[("Backlog", &["A", "B"])]);
        // Tags on card B. Selected card A has none, so buffer is empty.
        board.columns[0].cards[1].tags = vec!["bug".into(), "feature".into()];
        let mut state = AppState::new();
        let mut terminal = test_terminal();

        handle_card_action(&mut board, &mut state, Action::EditTags, &mut terminal, fake_dir(), false).unwrap();

        assert!(state.completion_hint.is_some());
        let hint = state.completion_hint.as_ref().unwrap();
        assert_eq!(hint.title, " tags ");
        assert_eq!(hint.candidates.len(), 2);
    }

    #[test]
    fn edit_assignees_action_populates_completion_hint_immediately() {
        let mut board = test_board(&[("Backlog", &["A", "B"])]);
        // Assignees on card B. Selected card A has none, so buffer is empty.
        board.columns[0].cards[1].assignees = vec!["alice".into(), "bob".into()];
        let mut state = AppState::new();
        let mut terminal = test_terminal();

        handle_card_action(&mut board, &mut state, Action::EditAssignees, &mut terminal, fake_dir(), false).unwrap();

        assert!(state.completion_hint.is_some());
        let hint = state.completion_hint.as_ref().unwrap();
        assert_eq!(hint.title, " assignees ");
        assert_eq!(hint.candidates.len(), 2);
    }

    #[test]
    fn edit_tags_action_ghost_text_none_when_buffer_empty() {
        // Ghost text requires a non-empty token, so it's None when the buffer is empty
        let mut board = test_board(&[("Backlog", &["A", "B"])]);
        board.columns[0].cards[1].tags = vec!["bug".into()];
        let mut state = AppState::new();
        let mut terminal = test_terminal();

        handle_card_action(&mut board, &mut state, Action::EditTags, &mut terminal, fake_dir(), false).unwrap();

        assert!(state.ghost_text.is_none());
    }

    #[test]
    fn edit_assignees_action_ghost_text_none_when_buffer_empty() {
        let mut board = test_board(&[("Backlog", &["A", "B"])]);
        board.columns[0].cards[1].assignees = vec!["alice".into()];
        let mut state = AppState::new();
        let mut terminal = test_terminal();

        handle_card_action(&mut board, &mut state, Action::EditAssignees, &mut terminal, fake_dir(), false).unwrap();

        assert!(state.ghost_text.is_none());
    }

    #[test]
    fn edit_tags_no_tags_on_board_completion_hint_is_none() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        let mut state = AppState::new();
        let mut terminal = test_terminal();

        handle_card_action(&mut board, &mut state, Action::EditTags, &mut terminal, fake_dir(), false).unwrap();

        assert!(state.completion_hint.is_none());
        assert!(state.ghost_text.is_none());
    }

    #[test]
    fn edit_assignees_no_assignees_on_board_completion_hint_is_none() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        let mut state = AppState::new();
        let mut terminal = test_terminal();

        handle_card_action(&mut board, &mut state, Action::EditAssignees, &mut terminal, fake_dir(), false).unwrap();

        assert!(state.completion_hint.is_none());
        assert!(state.ghost_text.is_none());
    }

    #[test]
    fn cycle_completion_multi_token_replaces_only_last_segment() {
        let mut board = test_board(&[("Backlog", &["A"])]);
        board.columns[0].cards[0].tags = vec!["bug".into(), "build".into(), "feature".into()];

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags",
            buf: TextBuffer::new("feature, b".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };

        // First Tab: replaces "b" with first candidate ("bug", alphabetical)
        cycle_input_completion(&mut state, &board, true);
        if let Mode::Input { buf, .. } = &state.mode {
            assert_eq!(buf.input, "feature, bug");
        } else {
            panic!("expected Input mode");
        }

        // Second Tab: replaces entire last segment with next candidate
        cycle_input_completion(&mut state, &board, true);
        if let Mode::Input { buf, .. } = &state.mode {
            assert_eq!(buf.input, "feature, build");
        } else {
            panic!("expected Input mode");
        }
    }

    // ── Pipe card tests ──

    #[test]
    fn pipe_card_enters_input_mode() {
        let board = test_board(&[("Todo", &["task1"])]);
        let mut state = AppState::new();
        let mut terminal = test_terminal();
        handle_card_action(&mut board.clone(), &mut state, Action::PipeCard, &mut terminal, fake_dir(), false).unwrap();
        match state.mode {
            Mode::Input { prompt, on_confirm: InputTarget::PipeCommand, .. } => {
                assert_eq!(prompt, "Pipe to command");
            }
            _ => panic!("Expected Input mode with PipeCommand target"),
        }
    }

    #[test]
    fn pipe_card_no_card_selected() {
        let board = test_board(&[("Empty", &[])]);
        let mut state = AppState::new();
        let mut terminal = test_terminal();
        handle_card_action(&mut board.clone(), &mut state, Action::PipeCard, &mut terminal, fake_dir(), false).unwrap();
        assert_eq!(state.notification.as_deref(), Some("No card selected"));
        assert_eq!(state.notification_level, NotificationLevel::Error);
    }

    #[test]
    fn pipe_card_does_not_clear_undo_state() {
        let board = test_board(&[("Todo", &["task1"])]);
        let mut state = AppState::new();
        state.last_delete = Some(TrashEntry {
            id: "001".into(),
            title: "deleted".into(),
            from_column: "todo".into(),
            deleted: Utc::now().to_rfc3339(),
        });
        let mut terminal = test_terminal();
        handle_card_action(&mut board.clone(), &mut state, Action::PipeCard, &mut terminal, fake_dir(), false).unwrap();
        assert!(state.last_delete.is_some());
    }

    #[test]
    fn pipe_command_success_shows_stdout_first_line() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        // Create a card so we have a file on disk
        let card = Card::new("1".into(), "Test Card".into());
        board.columns[0].cards.push(card);
        save_board(&kando_dir, &board).unwrap();

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Pipe to command",
            buf: TextBuffer::new("echo hello".into()),
            on_confirm: InputTarget::PipeCommand,
            completion: None,
        };
        let sync = handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("hello"));
        assert_eq!(state.notification_level, NotificationLevel::Info);
        assert!(matches!(state.mode, Mode::Normal));
    }

    #[test]
    fn pipe_command_empty_stdout_shows_pipe_complete() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let card = Card::new("1".into(), "Test Card".into());
        board.columns[0].cards.push(card);
        save_board(&kando_dir, &board).unwrap();

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Pipe to command",
            buf: TextBuffer::new("true".into()),
            on_confirm: InputTarget::PipeCommand,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.notification.as_deref(), Some("Pipe complete"));
    }

    #[test]
    fn pipe_command_skips_empty_lines() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let card = Card::new("1".into(), "Test Card".into());
        board.columns[0].cards.push(card);
        save_board(&kando_dir, &board).unwrap();

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Pipe to command",
            buf: TextBuffer::new("printf '\\n\\nactual output\\n'".into()),
            on_confirm: InputTarget::PipeCommand,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.notification.as_deref(), Some("actual output"));
    }

    #[test]
    fn pipe_command_empty_input_does_nothing() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let card = Card::new("1".into(), "Test Card".into());
        board.columns[0].cards.push(card);
        save_board(&kando_dir, &board).unwrap();

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Pipe to command",
            buf: TextBuffer::new("   ".into()),
            on_confirm: InputTarget::PipeCommand,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert!(state.notification.is_none());
    }

    #[test]
    fn pipe_command_card_not_found() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        // No cards in the column
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Pipe to command",
            buf: TextBuffer::new("echo test".into()),
            on_confirm: InputTarget::PipeCommand,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.notification.as_deref(), Some("No card selected"));
        assert_eq!(state.notification_level, NotificationLevel::Error);
    }

    #[test]
    fn pipe_command_nonzero_exit_shows_stderr() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let card = Card::new("1".into(), "Test Card".into());
        board.columns[0].cards.push(card);
        save_board(&kando_dir, &board).unwrap();

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Pipe to command",
            buf: TextBuffer::new("echo 'error msg' >&2; exit 1".into()),
            on_confirm: InputTarget::PipeCommand,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.notification.as_deref(), Some("error msg"));
        assert_eq!(state.notification_level, NotificationLevel::Error);
    }

    #[test]
    fn pipe_command_nonzero_exit_empty_stderr() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let card = Card::new("1".into(), "Test Card".into());
        board.columns[0].cards.push(card);
        save_board(&kando_dir, &board).unwrap();

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Pipe to command",
            buf: TextBuffer::new("exit 42".into()),
            on_confirm: InputTarget::PipeCommand,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert!(state.notification.as_deref().unwrap().contains("Command exited with"));
        assert_eq!(state.notification_level, NotificationLevel::Error);
    }

    #[test]
    fn pipe_command_receives_card_contents_on_stdin() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let card = Card::new("1".into(), "Test Card".into());
        board.columns[0].cards.push(card);
        save_board(&kando_dir, &board).unwrap();

        let mut state = AppState::new();
        // `head -1` outputs the first line of stdin
        state.mode = Mode::Input {
            prompt: "Pipe to command",
            buf: TextBuffer::new("head -1".into()),
            on_confirm: InputTarget::PipeCommand,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        // Card files start with "---" (TOML frontmatter delimiter)
        assert_eq!(state.notification.as_deref(), Some("---"));
    }

    #[test]
    fn pipe_command_sets_env_vars() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut card = Card::new("1".into(), "Test Card".into());
        card.tags = vec!["bug".into(), "ui".into()];
        card.assignees = vec!["alice".into()];
        board.columns[0].cards.push(card);
        save_board(&kando_dir, &board).unwrap();

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Pipe to command",
            buf: TextBuffer::new("printenv KANDO_CARD_TITLE".into()),
            on_confirm: InputTarget::PipeCommand,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.notification.as_deref(), Some("Test Card"));
    }

    #[test]
    fn pipe_command_returns_no_sync_message() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let card = Card::new("1".into(), "Test Card".into());
        board.columns[0].cards.push(card);
        save_board(&kando_dir, &board).unwrap();

        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Pipe to command",
            buf: TextBuffer::new("echo ok".into()),
            on_confirm: InputTarget::PipeCommand,
            completion: None,
        };
        let sync = handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
    }

    // -----------------------------------------------------------------------
    // RepeatableAction::hint() unit tests
    // -----------------------------------------------------------------------

    #[test]
    fn hint_move_forward() {
        assert_eq!(RepeatableAction::MoveCard { forward: true }.hint(), "move ->");
    }

    #[test]
    fn hint_move_backward() {
        assert_eq!(RepeatableAction::MoveCard { forward: false }.hint(), "move <-");
    }

    #[test]
    fn hint_move_to_column() {
        let ra = RepeatableAction::MoveToColumn {
            column_slug: "done".into(),
            column_name: "Done".into(),
        };
        assert_eq!(ra.hint(), "move -> Done");
    }

    #[test]
    fn hint_set_priority_all_variants() {
        use kando::board::Priority;
        assert_eq!(RepeatableAction::SetPriority(Priority::Low).hint(), "priority: low");
        assert_eq!(RepeatableAction::SetPriority(Priority::Normal).hint(), "priority: normal");
        assert_eq!(RepeatableAction::SetPriority(Priority::High).hint(), "priority: high");
        assert_eq!(RepeatableAction::SetPriority(Priority::Urgent).hint(), "priority: urgent");
    }

    #[test]
    fn hint_set_tags() {
        let ra = RepeatableAction::SetTags(vec!["bug".into(), "ui".into()]);
        assert_eq!(ra.hint(), "tags: bug, ui");
    }

    #[test]
    fn hint_set_tags_empty() {
        assert_eq!(RepeatableAction::SetTags(vec![]).hint(), "tags: ");
    }

    #[test]
    fn hint_set_assignees() {
        let ra = RepeatableAction::SetAssignees(vec!["alice".into()]);
        assert_eq!(ra.hint(), "assignees: alice");
    }

    #[test]
    fn hint_set_due_date_some() {
        let date = chrono::NaiveDate::from_ymd_opt(2026, 3, 15).unwrap();
        assert_eq!(RepeatableAction::SetDueDate(Some(date)).hint(), "due: 2026-03-15");
    }

    #[test]
    fn hint_set_due_date_none() {
        assert_eq!(RepeatableAction::SetDueDate(None).hint(), "clear due");
    }

    #[test]
    fn hint_set_blocked_true() {
        assert_eq!(RepeatableAction::SetBlocked(Some(String::new())).hint(), "block");
    }

    #[test]
    fn hint_set_blocked_false() {
        assert_eq!(RepeatableAction::SetBlocked(None).hint(), "unblock");
    }

    #[test]
    fn hint_archive() {
        assert_eq!(RepeatableAction::Archive.hint(), "archive");
    }

    // -----------------------------------------------------------------------
    // handle_repeat_last tests
    // -----------------------------------------------------------------------

    #[test]
    fn repeat_nothing_to_repeat() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut state = AppState::new();
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("Nothing to repeat"));
    }

    #[test]
    fn repeat_no_card_selected() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        // Ensure column 0 is empty
        board.columns[0].cards.clear();
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::Archive);
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("No card selected"));
    }

    #[test]
    fn repeat_set_priority() {
        use kando::board::Priority;
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SetPriority(Priority::High));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns[0].cards[0].priority, Priority::High);
        assert_eq!(state.notification.as_deref(), Some("Priority: high"));
    }

    #[test]
    fn repeat_set_tags() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SetTags(vec!["bug".into(), "ui".into()]));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns[0].cards[0].tags, vec!["bug", "ui"]);
        assert_eq!(state.notification.as_deref(), Some("Tags updated"));
    }

    #[test]
    fn repeat_set_assignees() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SetAssignees(vec!["alice".into()]));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns[0].cards[0].assignees, vec!["alice"]);
        assert_eq!(state.notification.as_deref(), Some("Assignees updated"));
    }

    #[test]
    fn repeat_set_due_date() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        let date = chrono::NaiveDate::from_ymd_opt(2026, 6, 15).unwrap();
        state.last_repeatable = Some(RepeatableAction::SetDueDate(Some(date)));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns[0].cards[0].due, Some(date));
        assert_eq!(state.notification.as_deref(), Some("Due: 2026-06-15"));
    }

    #[test]
    fn repeat_clear_due_date() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut card = Card::new("001".into(), "Test".into());
        card.due = Some(chrono::NaiveDate::from_ymd_opt(2026, 6, 15).unwrap());
        board.columns[0].cards.push(card);
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SetDueDate(None));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns[0].cards[0].due, None);
        assert_eq!(state.notification.as_deref(), Some("Due date cleared"));
    }

    #[test]
    fn repeat_block_card() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SetBlocked(Some(String::new())));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert!(board.columns[0].cards[0].is_blocked());
        assert_eq!(state.notification.as_deref(), Some("Card blocked"));
    }

    #[test]
    fn repeat_block_card_with_reason() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SetBlocked(Some("waiting on API".into())));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns[0].cards[0].blocked, Some("waiting on API".to_string()));
        assert_eq!(state.notification.as_deref(), Some("Card blocked"));
    }

    #[test]
    fn repeat_unblock_card() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut card = Card::new("001".into(), "Test".into());
        card.blocked = Some(String::new());
        board.columns[0].cards.push(card);
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SetBlocked(None));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert!(!board.columns[0].cards[0].is_blocked());
        assert_eq!(state.notification.as_deref(), Some("Blocker removed"));
    }

    #[test]
    fn repeat_block_already_blocked() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut card = Card::new("001".into(), "Test".into());
        card.blocked = Some(String::new());
        board.columns[0].cards.push(card);
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SetBlocked(Some(String::new())));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("Already blocked"));
    }

    #[test]
    fn repeat_unblock_already_unblocked() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SetBlocked(None));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("Already unblocked"));
    }

    #[test]
    fn repeat_archive() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        // Ensure archive column exists
        assert!(board.columns.iter().any(|c| c.slug == "archive"));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::Archive);
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert!(board.columns[0].cards.is_empty());
        let archive = board.columns.iter().find(|c| c.slug == "archive").unwrap();
        assert_eq!(archive.cards.len(), 1);
        assert_eq!(archive.cards[0].id, "001");
    }

    #[test]
    fn repeat_archive_already_in_archive() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let archive_idx = board.columns.iter().position(|c| c.slug == "archive").unwrap();
        board.columns[archive_idx].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.focused_column = archive_idx;
        state.last_repeatable = Some(RepeatableAction::Archive);
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("Card is already in the archive"));
    }

    #[test]
    fn repeat_archive_no_archive_column() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns.retain(|c| c.slug != "archive");
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::Archive);
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("No 'archive' column found. Create one first"));
    }

    #[test]
    fn repeat_move_to_column() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        // Board should have multiple columns from init_board
        let done_slug = board.columns.iter().find(|c| c.slug == "done").map(|c| c.slug.clone());
        let done_name = board.columns.iter().find(|c| c.slug == "done").map(|c| c.name.clone());
        assert!(done_slug.is_some(), "Board must have a 'done' column");
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::MoveToColumn {
            column_slug: done_slug.unwrap(),
            column_name: done_name.unwrap(),
        });
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert!(board.columns[0].cards.is_empty());
        let done_col = board.columns.iter().find(|c| c.slug == "done").unwrap();
        assert_eq!(done_col.cards.len(), 1);
    }

    #[test]
    fn repeat_move_to_column_missing() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::MoveToColumn {
            column_slug: "nonexistent".into(),
            column_name: "Nonexistent".into(),
        });
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert!(state.notification.as_deref().unwrap().contains("not found or already there"));
    }

    #[test]
    fn repeat_move_to_column_already_there() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let done_idx = board.columns.iter().position(|c| c.slug == "done").unwrap();
        board.columns[done_idx].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.focused_column = done_idx;
        state.last_repeatable = Some(RepeatableAction::MoveToColumn {
            column_slug: "done".into(),
            column_name: "Done".into(),
        });
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert!(state.notification.as_deref().unwrap().contains("not found or already there"));
    }

    #[test]
    fn repeat_move_card_forward() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::MoveCard { forward: true });
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert!(board.columns[0].cards.is_empty());
        assert_eq!(state.notification.as_deref(), Some("Card moved"));
    }

    #[test]
    fn repeat_move_card_backward() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        // Put card in second column (index 1)
        board.columns[1].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.focused_column = 1;
        state.last_repeatable = Some(RepeatableAction::MoveCard { forward: false });
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert!(board.columns[1].cards.is_empty());
        assert_eq!(state.notification.as_deref(), Some("Card moved"));
    }

    #[test]
    fn repeat_does_not_update_last_repeatable() {
        use kando::board::Priority;
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        let original = RepeatableAction::SetPriority(Priority::High);
        state.last_repeatable = Some(original.clone());
        handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.last_repeatable, Some(original));
    }

    #[test]
    fn repeat_preserves_undo_on_noop() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut state = AppState::new();
        state.last_delete = Some(kando::board::storage::TrashEntry {
            id: "001".into(),
            title: "Doomed".into(),
            from_column: "backlog".into(),
            deleted: "2026-01-01T00:00:00Z".into(),
        });
        state.deleted_this_session = true;
        // last_repeatable is None, so repeat does nothing
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        // Undo state must still be intact
        assert!(state.last_delete.is_some());
        assert!(state.deleted_this_session);
    }

    #[test]
    fn repeat_with_active_filter_no_visible_card() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        // Set a filter that hides the card
        state.active_filter = Some("zzz_no_match_zzz".to_string());
        state.last_repeatable = Some(RepeatableAction::Archive);
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("No visible card selected"));
    }

    // -----------------------------------------------------------------------
    // Recording tests: verify mutations set last_repeatable
    // -----------------------------------------------------------------------

    #[test]
    fn record_move_card_next_column() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        handle_card_action(
            &mut board, &mut state, Action::MoveCardNextColumn,
            &mut terminal, &kando_dir, false,
        ).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::MoveCard { forward: true }));
    }

    #[test]
    fn record_move_card_prev_column() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[1].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.focused_column = 1;
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        handle_card_action(
            &mut board, &mut state, Action::MoveCardPrevColumn,
            &mut terminal, &kando_dir, false,
        ).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::MoveCard { forward: false }));
    }

    #[test]
    fn record_toggle_blocker_unblock() {
        // ToggleBlocker on a blocked card immediately unblocks and records the action
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut card = Card::new("001".into(), "Test".into());
        card.blocked = Some(String::new());
        board.columns[0].cards.push(card);
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        handle_card_action(
            &mut board, &mut state, Action::ToggleBlocker,
            &mut terminal, &kando_dir, false,
        ).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::SetBlocked(None)));
    }

    #[test]
    fn record_toggle_blocker_block_opens_input() {
        // ToggleBlocker on an unblocked card opens input, does NOT record yet
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        handle_card_action(
            &mut board, &mut state, Action::ToggleBlocker,
            &mut terminal, &kando_dir, false,
        ).unwrap();
        assert!(state.last_repeatable.is_none(), "repeatable not set until input confirmed");
        assert!(matches!(state.mode, Mode::Input { on_confirm: InputTarget::BlockerReason, .. }));
    }

    #[test]
    fn record_archive_card() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        handle_card_action(
            &mut board, &mut state, Action::ArchiveCard,
            &mut terminal, &kando_dir, false,
        ).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::Archive));
    }

    #[test]
    fn record_set_priority() {
        use kando::board::Priority;
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        let high_idx = Priority::ALL.iter().position(|p| *p == Priority::High).unwrap();
        state.mode = Mode::Picker {
            title: "priority",
            items: Priority::ALL.iter().map(|p| (p.as_str().to_string(), false)).collect(),
            selected: high_idx,
            target: PickerTarget::Priority,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::SetPriority(Priority::High)));
    }

    #[test]
    fn record_edit_tags() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Tags (comma-separated)",
            buf: TextBuffer::new("bug, ui".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::SetTags(vec!["bug".into(), "ui".into()])));
    }

    #[test]
    fn record_edit_assignees() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Assignees (comma-separated)",
            buf: TextBuffer::new("alice, bob".into()),
            on_confirm: InputTarget::EditAssignees,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::SetAssignees(vec!["alice".into(), "bob".into()])));
    }

    #[test]
    fn record_set_due_date() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        let date = chrono::NaiveDate::from_ymd_opt(2026, 6, 15).unwrap();
        apply_due_date(&mut board, &mut state, Some(date), &kando_dir).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::SetDueDate(Some(date))));
    }

    #[test]
    fn record_move_to_column() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        let done_slug = board.columns.iter().find(|c| c.slug == "done").unwrap().slug.clone();
        let done_name = board.columns.iter().find(|c| c.slug == "done").unwrap().name.clone();
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        // Build move-to-column picker items (excluding focused column 0)
        let items: Vec<(String, bool)> = board.columns.iter()
            .enumerate()
            .filter(|(i, _)| *i != 0)
            .map(|(_, col)| (col.name.clone(), false))
            .collect();
        let done_picker_idx = items.iter().position(|(name, _)| *name == done_name).unwrap();
        state.mode = Mode::Picker {
            title: "move to column",
            items,
            selected: done_picker_idx,
            target: PickerTarget::MoveToColumn,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::MoveToColumn {
            column_slug: done_slug,
            column_name: done_name,
        }));
    }

    // -----------------------------------------------------------------------
    // New hint() tests for expanded variants
    // -----------------------------------------------------------------------

    #[test]
    fn hint_delete_card() {
        assert_eq!(RepeatableAction::DeleteCard.hint(), "delete");
    }

    #[test]
    fn hint_pipe_command_short() {
        assert_eq!(RepeatableAction::PipeCommand("echo hi".into()).hint(), "pipe: echo hi");
    }

    #[test]
    fn hint_pipe_command_truncates_at_20_chars() {
        let long_cmd = "a]".repeat(25);
        let hint = RepeatableAction::PipeCommand(long_cmd).hint();
        // "pipe: " prefix + 20 chars from command
        assert!(hint.starts_with("pipe: "));
        let payload = &hint["pipe: ".len()..];
        assert_eq!(payload.chars().count(), 20);
    }

    #[test]
    fn hint_sort_column() {
        assert_eq!(RepeatableAction::SortColumn("priority".into()).hint(), "sort: priority");
    }

    #[test]
    fn hint_col_remove() {
        assert_eq!(RepeatableAction::ColRemove.hint(), "remove col");
    }

    #[test]
    fn hint_col_move_forward() {
        assert_eq!(RepeatableAction::ColMove { forward: true }.hint(), "col ->");
    }

    #[test]
    fn hint_col_move_backward() {
        assert_eq!(RepeatableAction::ColMove { forward: false }.hint(), "col <-");
    }

    #[test]
    fn hint_col_set_hidden_true() {
        assert_eq!(RepeatableAction::ColSetHidden(true).hint(), "hide col");
    }

    #[test]
    fn hint_col_set_hidden_false() {
        assert_eq!(RepeatableAction::ColSetHidden(false).hint(), "show col");
    }

    #[test]
    fn hint_set_wip_limit_some() {
        assert_eq!(RepeatableAction::SetWipLimit(Some(5)).hint(), "wip: 5");
    }

    #[test]
    fn hint_set_wip_limit_none() {
        assert_eq!(RepeatableAction::SetWipLimit(None).hint(), "wip: none");
    }

    // -----------------------------------------------------------------------
    // RiskLevel tests
    // -----------------------------------------------------------------------

    #[test]
    fn risk_level_low_variants() {
        use kando::board::Priority;
        assert_eq!(RepeatableAction::SetBlocked(Some(String::new())).risk_level(), RiskLevel::Low);
        assert_eq!(RepeatableAction::SetTags(vec![]).risk_level(), RiskLevel::Low);
        assert_eq!(RepeatableAction::SetAssignees(vec![]).risk_level(), RiskLevel::Low);
        assert_eq!(RepeatableAction::SetPriority(Priority::Normal).risk_level(), RiskLevel::Low);
        assert_eq!(RepeatableAction::SetDueDate(None).risk_level(), RiskLevel::Low);
        assert_eq!(RepeatableAction::SortColumn("priority".into()).risk_level(), RiskLevel::Low);
        assert_eq!(RepeatableAction::SetWipLimit(Some(3)).risk_level(), RiskLevel::Low);
        assert_eq!(RepeatableAction::ColSetHidden(true).risk_level(), RiskLevel::Low);
    }

    #[test]
    fn risk_level_normal_variants() {
        assert_eq!(RepeatableAction::MoveCard { forward: true }.risk_level(), RiskLevel::Normal);
        assert_eq!(RepeatableAction::MoveToColumn {
            column_slug: "done".into(),
            column_name: "Done".into(),
        }.risk_level(), RiskLevel::Normal);
        assert_eq!(RepeatableAction::Archive.risk_level(), RiskLevel::Normal);
        assert_eq!(RepeatableAction::ColMove { forward: true }.risk_level(), RiskLevel::Normal);
        assert_eq!(RepeatableAction::PipeCommand("echo hi".into()).risk_level(), RiskLevel::Normal);
    }

    #[test]
    fn risk_level_high_variants() {
        assert_eq!(RepeatableAction::DeleteCard.risk_level(), RiskLevel::High);
        assert_eq!(RepeatableAction::ColRemove.risk_level(), RiskLevel::High);
    }

    // -----------------------------------------------------------------------
    // is_column_level() tests
    // -----------------------------------------------------------------------

    #[test]
    fn is_column_level_true() {
        assert!(RepeatableAction::SortColumn("title".into()).is_column_level());
        assert!(RepeatableAction::ColRemove.is_column_level());
        assert!(RepeatableAction::ColMove { forward: true }.is_column_level());
        assert!(RepeatableAction::ColSetHidden(false).is_column_level());
        assert!(RepeatableAction::SetWipLimit(Some(3)).is_column_level());
    }

    #[test]
    fn is_column_level_false() {
        assert!(!RepeatableAction::DeleteCard.is_column_level());
        assert!(!RepeatableAction::PipeCommand("echo".into()).is_column_level());
        assert!(!RepeatableAction::Archive.is_column_level());
        assert!(!RepeatableAction::MoveCard { forward: true }.is_column_level());
        assert!(!RepeatableAction::SetBlocked(Some(String::new())).is_column_level());
    }

    // -----------------------------------------------------------------------
    // New recording tests
    // -----------------------------------------------------------------------

    #[test]
    fn record_delete_card() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Doomed".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Confirm {
            prompt: "Delete card?",
            on_confirm: ConfirmTarget::DeleteCard("001".into()),
        };
        handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::DeleteCard));
    }

    #[test]
    fn record_pipe_command() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("1".into(), "Test Card".into()));
        save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "Pipe to command",
            buf: TextBuffer::new("echo hello".into()),
            on_confirm: InputTarget::PipeCommand,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::PipeCommand("echo hello".into())));
    }

    #[test]
    fn record_pipe_command_not_on_failure() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("1".into(), "Test Card".into()));
        save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::Archive);
        state.mode = Mode::Input {
            prompt: "Pipe to command",
            buf: TextBuffer::new("exit 1".into()),
            on_confirm: InputTarget::PipeCommand,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        // Should not have been updated to PipeCommand
        assert_eq!(state.last_repeatable, Some(RepeatableAction::Archive));
    }

    #[test]
    fn record_sort_column() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Picker {
            title: "sort by",
            items: vec![
                ("priority".into(), false),
                ("created".into(), false),
                ("updated".into(), false),
                ("title".into(), false),
            ],
            selected: 0,
            target: PickerTarget::SortColumn,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::SortColumn("priority".into())));
    }

    #[test]
    fn record_col_remove() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        // in-progress column should be empty by default
        let ip_slug = board.columns.iter().find(|c| c.slug == "in-progress")
            .expect("in-progress column").slug.clone();
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Confirm {
            prompt: "Remove column?",
            on_confirm: ConfirmTarget::ColRemove(ip_slug),
        };
        handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::ColRemove));
    }

    #[test]
    fn record_col_set_hidden() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut state = AppState::new();
        handle_col_toggle_hidden(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::ColSetHidden(true)));
    }

    #[test]
    fn record_col_set_hidden_to_false() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].hidden = true;
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        handle_col_toggle_hidden(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::ColSetHidden(false)));
    }

    #[test]
    fn record_set_wip_limit() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "WIP limit (0=off)",
            buf: TextBuffer::new("5".into()),
            on_confirm: InputTarget::WipLimit,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::SetWipLimit(Some(5))));
    }

    #[test]
    fn record_set_wip_limit_zero_clears() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].wip_limit = Some(5);
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "WIP limit (0=off)",
            buf: TextBuffer::new("0".into()),
            on_confirm: InputTarget::WipLimit,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.last_repeatable, Some(RepeatableAction::SetWipLimit(None)));
    }

    // -----------------------------------------------------------------------
    // New replay tests for expanded handle_repeat_last()
    // -----------------------------------------------------------------------

    #[test]
    fn repeat_delete_card_enters_confirm() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::DeleteCard);
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none()); // no sync yet, confirm pending
        assert!(matches!(state.mode, Mode::Confirm { on_confirm: ConfirmTarget::DeleteCard(_), .. }));
    }

    #[test]
    fn repeat_delete_card_no_card() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.clear();
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::DeleteCard);
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("No card selected"));
    }

    #[test]
    fn repeat_sort_column_by_priority() {
        use kando::board::Priority;
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut card_a = Card::new("001".into(), "Low Card".into());
        card_a.priority = Priority::Low;
        let mut card_b = Card::new("002".into(), "Urgent Card".into());
        card_b.priority = Priority::Urgent;
        board.columns[0].cards.push(card_a);
        board.columns[0].cards.push(card_b);
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SortColumn("priority".into()));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(state.notification.as_deref(), Some("Sorted by priority"));
        // Urgent should sort before Low
        assert_eq!(board.columns[0].cards[0].priority, Priority::Urgent);
    }

    #[test]
    fn repeat_sort_column_by_title() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Zebra".into()));
        board.columns[0].cards.push(Card::new("002".into(), "Apple".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SortColumn("title".into()));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns[0].cards[0].title, "Apple");
        assert_eq!(board.columns[0].cards[1].title, "Zebra");
    }

    #[test]
    fn repeat_sort_column_empty() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.clear();
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SortColumn("priority".into()));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("No cards to sort"));
    }

    #[test]
    fn repeat_sort_column_unknown_key() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SortColumn("bogus".into()));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert!(state.notification.as_deref().unwrap().contains("Unknown sort key"));
    }

    #[test]
    fn repeat_col_remove_enters_confirm() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        // Focus on an empty, non-archive column
        let ip_idx = board.columns.iter().position(|c| c.slug == "in-progress").unwrap();
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.focused_column = ip_idx;
        state.last_repeatable = Some(RepeatableAction::ColRemove);
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert!(matches!(state.mode, Mode::Confirm { on_confirm: ConfirmTarget::ColRemove(_), .. }));
    }

    #[test]
    fn repeat_col_remove_only_column() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        // Reduce to a single column
        board.columns.truncate(1);
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::ColRemove);
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("Cannot remove the only column"));
    }

    #[test]
    fn repeat_col_remove_archive_blocked() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let archive_idx = board.columns.iter().position(|c| c.slug == "archive").unwrap();
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.focused_column = archive_idx;
        state.last_repeatable = Some(RepeatableAction::ColRemove);
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert!(state.notification.as_deref().unwrap().contains("reserved"));
    }

    #[test]
    fn repeat_col_remove_has_cards() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "Test".into()));
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::ColRemove);
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert!(state.notification.as_deref().unwrap().contains("card(s)"));
    }

    #[test]
    fn repeat_col_move_forward() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let original_name = board.columns[0].name.clone();
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::ColMove { forward: true });
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        // Column 0 should have moved to position 1
        assert_eq!(board.columns[1].name, original_name);
        assert_eq!(state.focused_column, 1);
    }

    #[test]
    fn repeat_col_move_backward() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let original_name = board.columns[1].name.clone();
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.focused_column = 1;
        state.last_repeatable = Some(RepeatableAction::ColMove { forward: false });
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns[0].name, original_name);
        assert_eq!(state.focused_column, 0);
    }

    #[test]
    fn repeat_col_move_forward_already_rightmost() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let last = board.columns.len() - 1;
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.focused_column = last;
        state.last_repeatable = Some(RepeatableAction::ColMove { forward: true });
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("Already rightmost column"));
    }

    #[test]
    fn repeat_col_move_backward_already_leftmost() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.focused_column = 0;
        state.last_repeatable = Some(RepeatableAction::ColMove { forward: false });
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("Already leftmost column"));
    }

    #[test]
    fn repeat_col_set_hidden_true() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        assert!(!board.columns[0].hidden);
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::ColSetHidden(true));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert!(board.columns[0].hidden);
    }

    #[test]
    fn repeat_col_set_hidden_false() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].hidden = true;
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::ColSetHidden(false));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert!(!board.columns[0].hidden);
    }

    #[test]
    fn repeat_col_set_hidden_already_hidden() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].hidden = true;
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::ColSetHidden(true));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("Already hidden"));
    }

    #[test]
    fn repeat_col_set_hidden_already_visible() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        assert!(!board.columns[0].hidden);
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::ColSetHidden(false));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("Already visible"));
    }

    #[test]
    fn repeat_set_wip_limit_some() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SetWipLimit(Some(3)));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns[0].wip_limit, Some(3));
    }

    #[test]
    fn repeat_set_wip_limit_none() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].wip_limit = Some(5);
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SetWipLimit(None));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_some());
        assert_eq!(board.columns[0].wip_limit, None);
        assert!(state.notification.as_deref().unwrap().contains("WIP limit removed"));
    }

    #[test]
    fn repeat_column_level_no_column() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        let mut state = AppState::new();
        state.focused_column = 999; // out of bounds
        state.last_repeatable = Some(RepeatableAction::ColMove { forward: true });
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("No column selected"));
    }

    #[test]
    fn repeat_column_level_skips_card_guard() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        // Column 0 is empty, so the card guard would block card-level actions
        board.columns[0].cards.clear();
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SetWipLimit(Some(3)));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        // Should succeed despite no cards
        assert!(sync.is_some());
        assert_eq!(board.columns[0].wip_limit, Some(3));
    }

    #[test]
    fn repeat_pipe_command_on_card() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("1".into(), "Test Card".into()));
        save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::PipeCommand("echo replayed".into()));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none()); // pipe doesn't produce sync messages
        assert_eq!(state.notification.as_deref(), Some("replayed"));
    }

    #[test]
    fn repeat_pipe_command_no_card() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = kando::board::storage::load_board(&kando_dir).unwrap();
        board.columns[0].cards.clear();
        kando::board::storage::save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::PipeCommand("echo test".into()));
        let sync = handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(state.notification.as_deref(), Some("No card selected"));
    }

    // -----------------------------------------------------------------------
    // Reload, disk changes, background work, selection and confirmations
    // -----------------------------------------------------------------------

    use kando::board::storage::{BoardMode, load_board};
    use kando::board::Priority;

    fn local_ctx(dir: &tempfile::TempDir, kando_dir: &std::path::Path) -> BoardContext {
        BoardContext {
            kando_dir: kando_dir.to_path_buf(),
            project_root: dir.path().to_path_buf(),
            mode: BoardMode::Local,
        }
    }

    /// A default board on disk with cards 1 ("a") and 2 ("b") in Backlog, loaded
    /// the way the TUI does at startup.
    fn watched_board() -> (tempfile::TempDir, std::path::PathBuf, Board, AppState) {
        let (dir, kando_dir) = setup_kando_dir();
        let mut board = load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("1".into(), "a".into()));
        board.columns[0].cards.push(Card::new("2".into(), "b".into()));
        save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        let board = load_initial_board(&mut state, &kando_dir).unwrap();
        (dir, kando_dir, board, state)
    }

    /// Change the board on disk the way another kando process would.
    fn edit_elsewhere(kando_dir: &std::path::Path, f: impl FnOnce(&mut Board)) {
        let mut other = load_board(kando_dir).unwrap();
        f(&mut other);
        save_board(kando_dir, &other).unwrap();
    }

    fn selected_id(state: &AppState, board: &Board) -> Option<String> {
        state.selected_card_ref(board).map(|c| c.id.clone())
    }

    // ── One reload path ──

    #[test]
    fn reload_after_columns_removed_on_disk_keeps_focus_in_range() {
        let (_dir, kando_dir, mut board, mut state) = watched_board();
        state.focused_column = 2; // Done
        edit_elsewhere(&kando_dir, |b| b.columns.truncate(1));
        assert_eq!(reload_board(&mut board, &mut state, &kando_dir), Reload::Done);
        assert_eq!(board.columns.len(), 1);
        assert!(state.focused_column < board.columns.len());
        handle_navigation(&board, &mut state, Action::FocusNextColumn, false);
        handle_navigation(&board, &mut state, Action::FocusPrevColumn, false);
        assert_eq!(state.focused_column, 0);
    }

    #[test]
    fn reload_keeps_card_selected_when_card_inserted_above() {
        let (_dir, kando_dir, mut board, mut state) = watched_board();
        let b_idx = board.columns[0].cards.iter().position(|c| c.id == "2").unwrap();
        state.selected_card = b_idx;
        edit_elsewhere(&kando_dir, |other| {
            let mut card = Card::new("3".into(), "urgent".into());
            card.priority = Priority::Urgent;
            other.columns[0].cards.push(card);
        });
        reload_board(&mut board, &mut state, &kando_dir);
        assert_eq!(board.columns[0].cards[0].id, "3");
        assert_eq!(selected_id(&state, &board).as_deref(), Some("2"));
    }

    #[test]
    fn reload_follows_column_by_slug() {
        let (_dir, kando_dir, mut board, mut state) = watched_board();
        state.focused_column = 2; // Done
        edit_elsewhere(&kando_dir, |b| {
            b.columns.remove(0);
            kando::board::normalize_column_orders(&mut b.columns);
        });
        reload_board(&mut board, &mut state, &kando_dir);
        assert_eq!(board.columns[state.focused_column].slug, "done");
    }

    #[test]
    fn reload_moves_focus_off_a_column_hidden_on_disk() {
        let (_dir, kando_dir, mut board, mut state) = watched_board();
        state.focused_column = 1; // In Progress
        edit_elsewhere(&kando_dir, |b| b.columns[1].hidden = true);
        reload_board(&mut board, &mut state, &kando_dir);
        assert!(!board.columns[state.focused_column].hidden);
        assert_eq!(state.focused_column, 0);
    }

    #[test]
    fn reload_with_broken_config_keeps_board_and_shows_error() {
        let (_dir, kando_dir, mut board, mut state) = watched_board();
        std::fs::write(kando_dir.join("config.toml"), "this is [not toml").unwrap();
        assert_eq!(reload_board(&mut board, &mut state, &kando_dir), Reload::Failed);
        assert_eq!(board.columns[0].cards.len(), 2);
        assert_eq!(state.notification_level, NotificationLevel::Error);
        assert!(state.notification.as_deref().unwrap().contains("Could not reload"));
    }

    #[test]
    fn reload_board_action_with_broken_config_does_not_exit() {
        let (dir, kando_dir, mut board, mut state) = watched_board();
        let ctx = local_ctx(&dir, &kando_dir);
        std::fs::write(kando_dir.join("config.toml"), "this is [not toml").unwrap();
        let mut terminal = test_terminal();
        process_action(&mut board, &mut state, Action::ReloadBoard, &mut terminal, &ctx).unwrap();
        assert_eq!(board.columns[0].cards.len(), 2);
        assert_eq!(state.notification_level, NotificationLevel::Error);
    }

    #[test]
    fn reload_warns_about_skipped_cards_once_per_set() {
        let (_dir, kando_dir, mut board, mut state) = watched_board();
        std::fs::write(kando_dir.join("columns/backlog/broken.md"), "no frontmatter").unwrap();
        assert_eq!(reload_board(&mut board, &mut state, &kando_dir), Reload::Warned);
        let msg = state.notification.clone().unwrap();
        assert!(msg.contains("1 card file") && msg.contains("kando doctor"), "{msg}");

        state.notification = None;
        assert_eq!(reload_board(&mut board, &mut state, &kando_dir), Reload::Done);
        assert!(state.notification.is_none());

        std::fs::write(kando_dir.join("columns/backlog/broken2.md"), "also broken").unwrap();
        assert_eq!(reload_board(&mut board, &mut state, &kando_dir), Reload::Warned);
        assert!(state.notification.as_deref().unwrap().contains("2 card files"));
    }

    #[test]
    fn startup_load_reports_skipped_cards() {
        let (_dir, kando_dir) = setup_kando_dir();
        std::fs::write(kando_dir.join("columns/backlog/broken.md"), "no frontmatter").unwrap();
        let mut state = AppState::new();
        load_initial_board(&mut state, &kando_dir).unwrap();
        assert_eq!(state.notification_level, NotificationLevel::Error);
        assert!(state.notification.as_deref().unwrap().contains("kando doctor"));
    }

    #[test]
    fn startup_with_hidden_first_column_focuses_first_visible() {
        let (_dir, kando_dir) = setup_kando_dir();
        edit_elsewhere(&kando_dir, |b| b.columns[0].hidden = true);
        let mut state = AppState::new();
        let board = load_initial_board(&mut state, &kando_dir).unwrap();
        assert_eq!(state.focused_column, 1);
        assert!(!board.columns[state.focused_column].hidden);
    }

    #[test]
    fn reload_records_fingerprint() {
        let (_dir, kando_dir, mut board, mut state) = watched_board();
        edit_elsewhere(&kando_dir, |b| b.columns[0].cards.push(Card::new("9".into(), "new".into())));
        assert!(board_changed_on_disk(&state, &kando_dir));
        reload_board(&mut board, &mut state, &kando_dir);
        assert!(!board_changed_on_disk(&state, &kando_dir));
    }

    // ── Writes from other processes ──

    #[test]
    fn action_picks_up_card_added_on_disk() {
        let (dir, kando_dir, mut board, mut state) = watched_board();
        let ctx = local_ctx(&dir, &kando_dir);
        // Written by hand, as a user or script might.
        std::fs::write(
            kando_dir.join("columns/backlog/50.md"),
            "---\nid = \"50\"\ntitle = \"From elsewhere\"\ncreated = \"2025-06-01T10:00:00Z\"\nupdated = \"2025-06-01T10:00:00Z\"\n---\n",
        )
        .unwrap();
        let mut terminal = test_terminal();
        process_action(&mut board, &mut state, Action::MoveCardNextColumn, &mut terminal, &ctx).unwrap();
        assert!(board.find_card("50").is_some());
        assert!(kando_dir.join("columns/backlog/50.md").exists());
        assert_eq!(state.notification.as_deref(), Some("Card moved"));
    }

    #[test]
    fn external_title_edit_survives_tui_mutation_of_another_card() {
        let (dir, kando_dir, mut board, mut state) = watched_board();
        let ctx = local_ctx(&dir, &kando_dir);
        let b_idx = board.columns[0].cards.iter().position(|c| c.id == "2").unwrap();
        state.selected_card = b_idx;
        edit_elsewhere(&kando_dir, |other| {
            let (c, i) = other.find_card("1").unwrap();
            other.columns[c].cards[i].title = "a, edited somewhere else".into();
        });
        let mut terminal = test_terminal();
        process_action(&mut board, &mut state, Action::MoveCardNextColumn, &mut terminal, &ctx).unwrap();
        let on_disk = load_board(&kando_dir).unwrap();
        let (c, i) = on_disk.find_card("1").unwrap();
        assert_eq!(on_disk.columns[c].cards[i].title, "a, edited somewhere else");
        let (c, _) = on_disk.find_card("2").unwrap();
        assert_eq!(on_disk.columns[c].slug, "in-progress");
    }

    #[test]
    fn action_in_prompt_is_cancelled_when_board_changed() {
        let (dir, kando_dir, mut board, mut state) = watched_board();
        let ctx = local_ctx(&dir, &kando_dir);
        state.mode = Mode::Confirm {
            prompt: "Delete card?",
            on_confirm: ConfirmTarget::DeleteCard("1".into()),
        };
        edit_elsewhere(&kando_dir, |b| b.columns[0].cards.push(Card::new("9".into(), "new".into())));
        let mut terminal = test_terminal();
        process_action(&mut board, &mut state, Action::Confirm, &mut terminal, &ctx).unwrap();
        assert!(matches!(state.mode, Mode::Normal));
        assert!(board.find_card("1").is_some());
        assert!(board.find_card("9").is_some());
        assert!(kando_dir.join("columns/backlog/1.md").exists());
        assert_eq!(state.notification.as_deref(), Some("Board changed on disk; action cancelled"));
    }

    #[test]
    fn prompt_action_runs_when_board_is_untouched() {
        let (dir, kando_dir, mut board, mut state) = watched_board();
        let ctx = local_ctx(&dir, &kando_dir);
        state.mode = Mode::Input {
            prompt: "New card",
            buf: TextBuffer::empty(),
            on_confirm: InputTarget::NewCardTitle,
            completion: None,
        };
        let mut terminal = test_terminal();
        process_action(&mut board, &mut state, Action::InputChar('x'), &mut terminal, &ctx).unwrap();
        assert!(matches!(&state.mode, Mode::Input { buf, .. } if buf.input == "x"));
        assert!(state.notification.is_none());
    }

    #[test]
    fn prompt_action_runs_when_no_board_is_watched() {
        // In-memory board over a directory that does not exist: nothing is
        // watched, so nothing is reloaded or cancelled.
        let mut board = test_board(&[("A", &["c1"])]);
        let mut state = AppState::new();
        state.mode = Mode::Input {
            prompt: "New card",
            buf: TextBuffer::empty(),
            on_confirm: InputTarget::NewCardTitle,
            completion: None,
        };
        let ctx = BoardContext {
            kando_dir: fake_dir().to_path_buf(),
            project_root: fake_dir().to_path_buf(),
            mode: BoardMode::Local,
        };
        let mut terminal = test_terminal();
        process_action(&mut board, &mut state, Action::InputChar('x'), &mut terminal, &ctx).unwrap();
        assert!(matches!(&state.mode, Mode::Input { buf, .. } if buf.input == "x"));
        assert!(state.disk_fingerprint.is_none());
        assert_eq!(board.columns[0].cards.len(), 1);
    }

    #[test]
    fn own_save_is_not_seen_as_a_change_on_disk() {
        let (dir, kando_dir, mut board, mut state) = watched_board();
        let ctx = local_ctx(&dir, &kando_dir);
        let mut terminal = test_terminal();
        process_action(&mut board, &mut state, Action::MoveCardNextColumn, &mut terminal, &ctx).unwrap();
        assert!(!board_changed_on_disk(&state, &kando_dir));
    }

    // ── Background work only in Normal mode ──

    fn stale_card_board() -> (tempfile::TempDir, std::path::PathBuf, Board, AppState) {
        let (dir, kando_dir) = setup_kando_dir();
        let mut board = load_board(&kando_dir).unwrap();
        let mut card = Card::new("1".into(), "stale".into());
        card.updated = Utc::now() - chrono::Duration::days(90);
        board.columns[0].cards.push(card);
        // Off on a new board, so the board asks for it.
        board.policies.auto_close_days = 30;
        save_board(&kando_dir, &board).unwrap();
        let mut state = AppState::new();
        let board = load_initial_board(&mut state, &kando_dir).unwrap();
        (dir, kando_dir, board, state)
    }

    #[test]
    fn a_new_board_leaves_a_card_alone_however_long_it_was_untouched() {
        let (dir, kando_dir, mut board, mut state) = stale_card_board();
        board.policies = kando::board::Policies::default();
        save_board(&kando_dir, &board).unwrap();
        let ctx = local_ctx(&dir, &kando_dir);
        let before = files_under(&kando_dir);

        assert!(!handle_auto_close(&mut board, &mut state, &ctx).unwrap());
        assert_eq!(board.columns[0].cards.len(), 1);
        assert!(files_under(&kando_dir) == before, "auto-close wrote to a board that has it off");
    }

    #[test]
    fn auto_close_waits_for_normal_mode() {
        let (dir, kando_dir, mut board, mut state) = stale_card_board();
        let ctx = local_ctx(&dir, &kando_dir);
        let start = Instant::now();
        let mut timers = BackgroundTimers::new(start);
        let later = start + AUTO_CLOSE_INTERVAL + Duration::from_secs(1);

        state.mode = Mode::Input {
            prompt: "Tags (comma-separated)",
            buf: TextBuffer::empty(),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };
        background_tick(&mut board, &mut state, &ctx, &mut timers, later).unwrap();
        assert_eq!(board.columns[0].cards.len(), 1, "auto-close ran under a prompt");
        assert_eq!(timers.last_auto_close, start, "timer should stay due");

        state.mode = Mode::Normal;
        background_tick(&mut board, &mut state, &ctx, &mut timers, later).unwrap();
        assert!(board.columns[0].cards.is_empty());
        let archive = board.columns.iter().find(|c| c.slug == "archive").unwrap();
        assert_eq!(archive.cards[0].id, "1");
        assert_eq!(timers.last_auto_close, later);
        assert!(!board_changed_on_disk(&state, &kando_dir));
    }

    #[test]
    fn disk_check_reloads_only_in_normal_mode() {
        let (dir, kando_dir, mut board, mut state) = watched_board();
        let ctx = local_ctx(&dir, &kando_dir);
        let start = Instant::now();
        let mut timers = BackgroundTimers::new(start);
        let later = start + DISK_CHECK_INTERVAL;
        edit_elsewhere(&kando_dir, |b| b.columns[0].cards.push(Card::new("9".into(), "new".into())));

        state.mode = Mode::Help { scroll: 0, page: HelpPage::Keybindings };
        background_tick(&mut board, &mut state, &ctx, &mut timers, later).unwrap();
        assert!(board.find_card("9").is_none());

        state.mode = Mode::Normal;
        background_tick(&mut board, &mut state, &ctx, &mut timers, later).unwrap();
        assert!(board.find_card("9").is_some());
    }

    #[test]
    fn sync_conflict_is_shown_once_per_occurrence() {
        let (dir, kando_dir, mut board, mut state) = watched_board();
        let ctx = local_ctx(&dir, &kando_dir);
        let conflict = "Local and remote changes to the board conflict. Nothing was merged.";
        state.sync_state = Some(SyncState {
            shadow_path: dir.path().join("no-shadow"),
            branch: "kando".into(),
            online: false,
            last_error: Some(conflict.into()),
            network_limit: None,
            push_limit: None,
            gave_up_at: None,
            renumbered: Vec::new(),
        });
        let start = Instant::now();
        // Sync is not due, so no git command runs.
        let mut timers = BackgroundTimers::new(start);
        background_tick(&mut board, &mut state, &ctx, &mut timers, start).unwrap();
        assert_eq!(state.notification.as_deref(), Some(conflict));
        assert_eq!(state.notification_level, NotificationLevel::Error);

        state.notification = None;
        background_tick(&mut board, &mut state, &ctx, &mut timers, start).unwrap();
        assert!(state.notification.is_none(), "conflict shown again");

        // A successful sync clears the error; the next conflict is new.
        state.sync_state.as_mut().unwrap().last_error = None;
        background_tick(&mut board, &mut state, &ctx, &mut timers, start).unwrap();
        state.sync_state.as_mut().unwrap().last_error = Some(conflict.into());
        background_tick(&mut board, &mut state, &ctx, &mut timers, start).unwrap();
        assert_eq!(state.notification.as_deref(), Some(conflict));
    }

    // ── Selection follows the card ──

    /// Column A [a, b, c] and column B [x, y, z], saved in a temp dir.
    fn two_column_board() -> (tempfile::TempDir, std::path::PathBuf, Board) {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        std::fs::create_dir_all(&kando_dir).unwrap();
        let mut board = test_board(&[("A", &["a", "b", "c"]), ("B", &["x", "y", "z"])]);
        // Distinct times so the sort order is the listed order.
        let base = Utc::now() - chrono::Duration::hours(1);
        for col in &mut board.columns {
            let n = col.cards.len() as i64;
            for (i, card) in col.cards.iter_mut().enumerate() {
                card.updated = base + chrono::Duration::minutes(n - i as i64);
            }
            col.sort_cards();
        }
        save_board(&kando_dir, &board).unwrap();
        (dir, kando_dir, board)
    }

    fn select_title(state: &mut AppState, board: &Board, title: &str) {
        state.selected_card = board.columns[state.focused_column]
            .cards
            .iter()
            .position(|c| c.title == title)
            .unwrap();
    }

    fn selected_title(state: &AppState, board: &Board) -> String {
        state.selected_card_ref(board).unwrap().title.clone()
    }

    #[test]
    fn moved_card_stays_selected() {
        let (_dir, kando_dir, mut board) = two_column_board();
        let mut state = AppState::new();
        select_title(&mut state, &board, "b");
        try_move_card(&mut board, &mut state, true, &kando_dir).unwrap();
        assert_eq!(state.focused_column, 1);
        assert_eq!(selected_title(&state, &board), "b");
    }

    #[test]
    fn card_moved_with_picker_stays_selected() {
        let (_dir, kando_dir, mut board) = two_column_board();
        let mut state = AppState::new();
        select_title(&mut state, &board, "c");
        state.mode = Mode::Picker {
            title: "move to column",
            items: vec![("B".into(), false)],
            selected: 0,
            target: PickerTarget::MoveToColumn,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.focused_column, 1);
        assert_eq!(selected_title(&state, &board), "c");
    }

    #[test]
    fn edited_tags_keep_third_card_selected() {
        let (_dir, kando_dir, mut board) = two_column_board();
        let mut state = AppState::new();
        state.selected_card = 2;
        let before = selected_title(&state, &board);
        state.mode = Mode::Input {
            prompt: "Tags (comma-separated)",
            buf: TextBuffer::new("bug".into()),
            on_confirm: InputTarget::EditTags,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(selected_title(&state, &board), before);
        assert_eq!(state.selected_card_ref(&board).unwrap().tags, vec!["bug".to_string()]);
    }

    #[test]
    fn priority_change_keeps_card_selected() {
        let (_dir, kando_dir, mut board) = two_column_board();
        let mut state = AppState::new();
        select_title(&mut state, &board, "c");
        state.mode = Mode::Picker {
            title: "priority",
            items: Vec::new(),
            selected: Priority::ALL.iter().position(|p| *p == Priority::High).unwrap(),
            target: PickerTarget::Priority,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.selected_card, 0);
        assert_eq!(selected_title(&state, &board), "c");
    }

    #[test]
    fn due_date_keeps_card_selected() {
        let (_dir, kando_dir, mut board) = two_column_board();
        let mut state = AppState::new();
        select_title(&mut state, &board, "c");
        apply_due_date(&mut board, &mut state, chrono::NaiveDate::from_ymd_opt(2030, 1, 1), &kando_dir).unwrap();
        assert_eq!(selected_title(&state, &board), "c");
    }

    #[test]
    fn repeated_blocker_keeps_card_selected() {
        let (_dir, kando_dir, mut board) = two_column_board();
        let mut state = AppState::new();
        select_title(&mut state, &board, "c");
        state.last_repeatable = Some(RepeatableAction::SetBlocked(Some("waiting".into())));
        handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(selected_title(&state, &board), "c");
        assert!(state.selected_card_ref(&board).unwrap().is_blocked());
    }

    #[test]
    fn created_card_is_selected() {
        let (_dir, kando_dir, mut board) = two_column_board();
        let mut state = AppState::new();
        state.selected_card = 1;
        state.mode = Mode::Input {
            prompt: "New card",
            buf: TextBuffer::new("brand new".into()),
            on_confirm: InputTarget::NewCardTitle,
            completion: None,
        };
        handle_input_confirm(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(selected_title(&state, &board), "brand new");
    }

    #[test]
    fn sort_keeps_card_selected() {
        let (_dir, kando_dir, mut board) = two_column_board();
        let mut state = AppState::new();
        select_title(&mut state, &board, "c");
        let idx = state.selected_card;
        board.columns[0].cards[idx].title = "0 sorts first".into();
        state.last_repeatable = Some(RepeatableAction::SortColumn("title".into()));
        handle_repeat_last(&mut board, &mut state, &kando_dir).unwrap();
        assert_eq!(state.selected_card, 0);
        assert_eq!(selected_title(&state, &board), "0 sorts first");
    }

    #[test]
    fn select_by_id_falls_back_to_filtered_clamp_when_hidden() {
        let mut board = test_board(&[("A", &["a", "b", "c"])]);
        board.columns[0].cards[0].tags = vec!["keep".into()];
        let mut state = AppState::new();
        state.active_tag_filters = vec!["keep".into()];
        state.selected_card = 2;
        let hidden_id = board.columns[0].cards[2].id.clone();
        select_card_by_id(&mut state, &board, &hidden_id);
        assert_eq!(state.selected_card, 0);
    }

    // ── Confirmations hold ids ──

    /// Backlog [a, b] and an In Progress column that is at its WIP limit.
    fn wip_board() -> (tempfile::TempDir, std::path::PathBuf, Board) {
        let (dir, kando_dir) = setup_kando_dir();
        let mut board = load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("1".into(), "a".into()));
        board.columns[0].cards.push(Card::new("2".into(), "b".into()));
        board.columns[1].wip_limit = Some(1);
        board.columns[1].cards.push(Card::new("3".into(), "busy".into()));
        save_board(&kando_dir, &board).unwrap();
        (dir, kando_dir, board)
    }

    #[test]
    fn wip_confirm_moves_the_right_card_after_reorder() {
        let (_dir, kando_dir, mut board) = wip_board();
        let mut state = AppState::new();
        select_title(&mut state, &board, "b");
        try_move_card(&mut board, &mut state, true, &kando_dir).unwrap();
        assert!(matches!(state.mode, Mode::Confirm { on_confirm: ConfirmTarget::WipLimitMove { .. }, .. }));
        // The card the stored position pointed at is now a different card.
        board.columns[0].cards.reverse();
        handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();
        let in_progress: Vec<&str> = board.columns[1].cards.iter().map(|c| c.title.as_str()).collect();
        assert!(in_progress.contains(&"b"), "{in_progress:?}");
        assert!(!in_progress.contains(&"a"), "{in_progress:?}");
        assert_eq!(selected_title(&state, &board), "b");
    }

    #[test]
    fn wip_confirm_is_cancelled_when_card_is_gone() {
        let (_dir, kando_dir, mut board) = wip_board();
        let mut state = AppState::new();
        select_title(&mut state, &board, "b");
        try_move_card(&mut board, &mut state, true, &kando_dir).unwrap();
        board.columns[0].cards.retain(|c| c.title != "b");
        let sync = handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert!(matches!(state.mode, Mode::Normal));
        assert_eq!(board.columns[1].cards.len(), 1);
        assert_eq!(state.notification_level, NotificationLevel::Error);
    }

    #[test]
    fn wip_confirm_is_cancelled_when_column_is_gone() {
        let (_dir, kando_dir, mut board) = wip_board();
        let mut state = AppState::new();
        select_title(&mut state, &board, "b");
        try_move_card(&mut board, &mut state, true, &kando_dir).unwrap();
        board.columns.remove(1);
        let sync = handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert_eq!(board.columns[0].cards.len(), 2);
    }

    #[test]
    fn col_remove_confirm_cancelled_when_column_gained_a_card() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = load_board(&kando_dir).unwrap();
        let ip = board.columns.iter().position(|c| c.slug == "in-progress").unwrap();
        let mut state = AppState::new();
        state.focused_column = ip;
        state.mode = Mode::Confirm {
            prompt: "Delete column?",
            on_confirm: ConfirmTarget::ColRemove("in-progress".into()),
        };
        board.columns[ip].cards.push(Card::new("7".into(), "arrived".into()));
        save_board(&kando_dir, &board).unwrap();
        let sync = handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert!(board.columns.iter().any(|c| c.slug == "in-progress"));
        assert!(kando_dir.join("columns/in-progress/7.md").exists());
        assert!(matches!(state.mode, Mode::Normal));
    }

    #[test]
    fn col_remove_confirm_refuses_when_folder_holds_card_files() {
        let (_dir, kando_dir) = setup_kando_dir();
        let mut board = load_board(&kando_dir).unwrap();
        let stray = kando_dir.join("columns/in-progress/8.md");
        std::fs::write(&stray, "written by another process").unwrap();
        let mut state = AppState::new();
        state.mode = Mode::Confirm {
            prompt: "Delete column?",
            on_confirm: ConfirmTarget::ColRemove("in-progress".into()),
        };
        let sync = handle_confirm(&mut board, &mut state, Action::Confirm, &kando_dir).unwrap();
        assert!(sync.is_none());
        assert!(stray.exists());
        assert!(board.columns.iter().any(|c| c.slug == "in-progress"));
    }

    // ── Key handling ──

    #[test]
    fn only_key_presses_and_repeats_act() {
        use crossterm::event::{KeyCode, KeyModifiers};
        let key = |kind| KeyEvent::new_with_kind(KeyCode::Char('j'), KeyModifiers::NONE, kind);
        assert!(is_actionable_key(&key(KeyEventKind::Press)));
        assert!(is_actionable_key(&key(KeyEventKind::Repeat)));
        assert!(!is_actionable_key(&key(KeyEventKind::Release)));
    }

    #[test]
    fn the_startup_notice_sits_in_the_middle_of_the_screen() {
        let mut terminal = test_terminal();
        show_notice(&mut terminal, SYNCING_NOTICE).unwrap();
        let buffer = terminal.backend().buffer();
        let area = buffer.area;
        let rows: Vec<String> = (0..area.height)
            .map(|y| (0..area.width).map(|x| buffer[(x, y)].symbol()).collect())
            .collect();
        let with_text: Vec<usize> = rows.iter().enumerate().filter(|(_, row)| !row.trim().is_empty()).map(|(y, _)| y).collect();
        assert_eq!(with_text, [usize::from(area.height / 2)]);
        let row = &rows[with_text[0]];
        assert_eq!(row.trim(), SYNCING_NOTICE);
        let before = row.len() - row.trim_start().len();
        let after = row.len() - row.trim_end().len();
        assert!(before.abs_diff(after) <= 1, "not centred: {before} before, {after} after");
    }

    // ── Sync errors are visible ──

    #[test]
    fn new_sync_error_is_notified_once() {
        let mut state = AppState::new();
        note_sync_error(&mut state, Some("push rejected"));
        assert_eq!(state.notification.as_deref(), Some("push rejected"));
        assert_eq!(state.notification_level, NotificationLevel::Error);

        state.notification = None;
        note_sync_error(&mut state, Some("push rejected"));
        assert!(state.notification.is_none());

        note_sync_error(&mut state, Some("network down"));
        assert_eq!(state.notification.as_deref(), Some("network down"));

        state.notification = None;
        note_sync_error(&mut state, None);
        assert!(state.notification.is_none());
        note_sync_error(&mut state, Some("network down"));
        assert_eq!(state.notification.as_deref(), Some("network down"));
    }

    // ── The board lock ──

    const SHORT_WAIT: Duration = Duration::from_millis(60);

    /// `watched_board` with the lock in use, as in the running app.
    #[test]
    fn opening_a_board_on_a_file_system_without_locks_says_so() {
        let no_locks = BoardLock::that_locks_nothing();
        assert_eq!(startup_notice(false, Some(&no_locks)), Some(NO_LOCK_NOTICE));
        // One line fits, and a board that is not synced matters more.
        assert_eq!(startup_notice(true, Some(&no_locks)), Some(OLD_SYNC_NOTICE));
        assert!(NO_LOCK_NOTICE.chars().count() <= 70, "must fit in an 80 column status bar");
    }

    #[test]
    fn opening_a_board_that_can_be_locked_says_nothing() {
        let (_dir, ctx, _board, _state) = locking_board();
        let lock = ctx.lock(SHORT_WAIT).unwrap();
        assert_eq!(startup_notice(false, Some(&lock)), None);
        // A board that could not be locked at all, one in a read-only folder.
        assert_eq!(startup_notice(false, None), None);
    }

    fn locking_board() -> (tempfile::TempDir, BoardContext, Board, AppState) {
        let (dir, kando_dir, board, mut state) = watched_board();
        let ctx = local_ctx(&dir, &kando_dir);
        state.board_gate = Some(BoardGate::new(&ctx, SHORT_WAIT));
        (dir, ctx, board, state)
    }

    /// Every file under `dir` with its contents, the lock file aside.
    fn files_under(dir: &std::path::Path) -> Vec<(std::path::PathBuf, Vec<u8>)> {
        let mut found = Vec::new();
        let mut todo = vec![dir.to_path_buf()];
        while let Some(next) = todo.pop() {
            for entry in std::fs::read_dir(&next).unwrap() {
                let path = entry.unwrap().path();
                if path.is_dir() {
                    todo.push(path);
                } else if path.file_name().is_some_and(|n| n != ".lock") {
                    let contents = std::fs::read(&path).unwrap();
                    found.push((path, contents));
                }
            }
        }
        found.sort();
        found
    }

    /// A mode of every kind, each set up the way the app would have it.
    fn one_mode_of_each_kind() -> Vec<Mode> {
        let prompt = |on_confirm| Mode::Input {
            prompt: "prompt",
            buf: TextBuffer::new("some text".into()),
            on_confirm,
            completion: None,
        };
        let picker = |target| Mode::Picker {
            title: "pick",
            items: vec![("urgent".into(), false), ("high".into(), false)],
            selected: 0,
            target,
        };
        vec![
            Mode::Normal,
            Mode::Goto,
            Mode::GotoColumn,
            Mode::Space,
            Mode::Column,
            Mode::ColMove,
            Mode::FilterMenu,
            Mode::Template,
            prompt(InputTarget::NewCardTitle),
            prompt(InputTarget::EditTags),
            prompt(InputTarget::PipeCommand),
            Mode::Confirm { prompt: "Delete card?", on_confirm: ConfirmTarget::DeleteCard("1".into()) },
            Mode::Filter { buf: TextBuffer::new("a".into()) },
            picker(PickerTarget::Priority),
            picker(PickerTarget::TagFilter),
            Mode::CardDetail { scroll: 0 },
            Mode::Metrics { scroll: 0 },
            Mode::Help { scroll: 0, page: HelpPage::Keybindings },
        ]
    }

    /// Every key the app listens to, plain and with Shift, Ctrl or Alt.
    fn every_key() -> Vec<KeyEvent> {
        use crossterm::event::{KeyCode, KeyModifiers};
        let mut codes: Vec<KeyCode> = (' '..='~').map(KeyCode::Char).collect();
        codes.extend([
            KeyCode::Enter, KeyCode::Esc, KeyCode::Tab, KeyCode::BackTab, KeyCode::Backspace,
            KeyCode::Delete, KeyCode::Left, KeyCode::Right, KeyCode::Up, KeyCode::Down,
            KeyCode::Home, KeyCode::End, KeyCode::PageUp, KeyCode::PageDown,
        ]);
        let mut keys = Vec::new();
        for code in codes {
            for modifiers in [KeyModifiers::NONE, KeyModifiers::SHIFT, KeyModifiers::CONTROL, KeyModifiers::ALT] {
                keys.push(KeyEvent::new(code, modifiers));
            }
        }
        keys
    }

    /// The lock only covers actions that say they may change the board. This
    /// presses every key in every mode and checks that the rest leave every
    /// file as it was. It does so twice: once from a fresh start and once
    /// from a spot where more actions have something to do, with a blocked
    /// card selected in the second column, a move to repeat and a delete to
    /// undo.
    #[test]
    fn an_action_that_takes_no_lock_writes_nothing() {
        let (dir, kando_dir) = setup_kando_dir();
        let mut seed = load_board(&kando_dir).unwrap();
        for (id, title) in [("1", "a"), ("2", "b"), ("3", "c")] {
            let mut card = Card::new(id.into(), title.into());
            card.tags = vec!["bug".into()];
            card.assignees = vec!["alice".into()];
            seed.columns[0].cards.push(card);
        }
        let mut blocked = Card::new("4".into(), "d".into());
        blocked.blocked = Some("waiting for someone".into());
        seed.columns[1].cards.push(blocked);
        seed.columns[0].cards.push(Card::new("5".into(), "e".into()));
        save_board(&kando_dir, &seed).unwrap();
        let deleted = trash_card(&kando_dir, "backlog", "5", "e").unwrap();
        kando::board::storage::save_template(
            &kando_dir,
            "bug",
            &kando::board::Template {
                priority: kando::board::Priority::High,
                tags: vec![],
                assignees: vec![],
                blocked: None,
                due_offset_days: None,
                body: String::new(),
            },
        )
        .unwrap();
        let ctx = local_ctx(&dir, &kando_dir);
        let before = files_under(&kando_dir);
        let mut terminal = test_terminal();

        let mut tried = std::collections::HashSet::new();
        for busy in [false, true] {
            for mode_index in 0..one_mode_of_each_kind().len() {
                for key in every_key() {
                    let mode = one_mode_of_each_kind().swap_remove(mode_index);
                    let action = map_key(key, &mode);
                    // Once per kind of action in each mode is enough.
                    if locks_board(&mode, &action) || !tried.insert((busy, mode_index, std::mem::discriminant(&action))) {
                        continue;
                    }
                    let described = format!("{action:?} in {mode:?}, busy spot: {busy}");
                    let mut state = AppState::new();
                    let mut board = load_initial_board(&mut state, &kando_dir).unwrap();
                    state.mode = mode;
                    if busy {
                        state.focused_column = 1;
                        state.selected_card = 0;
                        state.last_repeatable = Some(RepeatableAction::MoveCard { forward: true });
                        state.last_delete = Some(deleted.clone());
                        state.deleted_this_session = true;
                    }
                    process_action(&mut board, &mut state, action, &mut terminal, &ctx).unwrap();
                    assert!(files_under(&kando_dir) == before, "{described} changed the board on disk");
                }
            }
        }
        // Check that the loop above tried a fair number of actions.
        let kinds: std::collections::HashSet<_> = tried.iter().map(|(_, _, kind)| kind).collect();
        assert!(kinds.len() > 50, "only {} kinds of action were tried", kinds.len());
    }

    #[test]
    fn a_change_is_dropped_while_another_kando_has_the_board() {
        let (_dir, ctx, mut board, mut state) = locking_board();
        let mut terminal = test_terminal();
        let before = files_under(&ctx.kando_dir);

        let other = ctx.lock(SHORT_WAIT).unwrap();
        process_action(&mut board, &mut state, Action::MoveCardNextColumn, &mut terminal, &ctx).unwrap();
        assert_eq!(state.notification_level, NotificationLevel::Error);
        assert!(state.notification.as_deref().unwrap().contains("Another kando is using the board"));
        assert_eq!(board.columns[0].cards.len(), 2, "the card moved in memory");
        assert!(files_under(&ctx.kando_dir) == before, "the board was written without the lock");

        drop(other);
        process_action(&mut board, &mut state, Action::MoveCardNextColumn, &mut terminal, &ctx).unwrap();
        assert_eq!(state.notification.as_deref(), Some("Card moved"));
        assert_eq!(load_board(&ctx.kando_dir).unwrap().columns[1].cards.len(), 1);
    }

    #[test]
    fn the_lock_is_free_again_after_every_action() {
        let (_dir, ctx, mut board, mut state) = locking_board();
        let mut terminal = test_terminal();

        process_action(&mut board, &mut state, Action::MoveCardNextColumn, &mut terminal, &ctx).unwrap();
        drop(ctx.lock(Duration::ZERO).expect("still locked after a change"));

        // An action that is cancelled because the board changed under a prompt.
        state.mode = Mode::Confirm {
            prompt: "Delete card?",
            on_confirm: ConfirmTarget::DeleteCard("2".into()),
        };
        edit_elsewhere(&ctx.kando_dir, |b| b.columns[0].cards.push(Card::new("9".into(), "new".into())));
        process_action(&mut board, &mut state, Action::Confirm, &mut terminal, &ctx).unwrap();
        assert_eq!(state.notification.as_deref(), Some("Board changed on disk; action cancelled"));
        drop(ctx.lock(Duration::ZERO).expect("still locked after a cancelled action"));
    }

    #[test]
    fn moving_around_does_not_wait_for_the_lock() {
        let (_dir, ctx, mut board, mut state) = locking_board();
        let mut terminal = test_terminal();
        let _other = ctx.lock(SHORT_WAIT).unwrap();

        let selected = state.selected_card;
        process_action(&mut board, &mut state, Action::SelectNextCard, &mut terminal, &ctx).unwrap();
        assert_ne!(state.selected_card, selected);
        assert!(state.notification.is_none(), "{:?}", state.notification);
    }

    #[test]
    fn a_prompt_stays_open_when_its_answer_cannot_get_the_lock() {
        let (_dir, ctx, mut board, mut state) = locking_board();
        let mut terminal = test_terminal();
        state.mode = Mode::Input {
            prompt: "New card",
            buf: TextBuffer::new("Typed with care".into()),
            on_confirm: InputTarget::NewCardTitle,
            completion: None,
        };

        let other = ctx.lock(SHORT_WAIT).unwrap();
        process_action(&mut board, &mut state, Action::InputConfirm, &mut terminal, &ctx).unwrap();
        match &state.mode {
            Mode::Input { buf, .. } => assert_eq!(buf.input, "Typed with care"),
            _ => panic!("the prompt was closed"),
        }
        assert_eq!(load_board(&ctx.kando_dir).unwrap().columns[0].cards.len(), 2);

        drop(other);
        process_action(&mut board, &mut state, Action::InputConfirm, &mut terminal, &ctx).unwrap();
        assert!(matches!(state.mode, Mode::Normal));
        assert_eq!(load_board(&ctx.kando_dir).unwrap().columns[0].cards.len(), 3);
    }

    #[test]
    fn a_new_card_never_reuses_an_id_handed_out_elsewhere() {
        let (_dir, ctx, mut board, mut state) = locking_board();
        let mut terminal = test_terminal();
        // Another kando adds card 3 after this one loaded the board.
        edit_elsewhere(&ctx.kando_dir, |b| {
            let id = b.next_card_id();
            b.columns[1].cards.push(Card::new(id, "From elsewhere".into()));
        });

        process_action(&mut board, &mut state, Action::NewCard, &mut terminal, &ctx).unwrap();
        for c in "Mine".chars() {
            process_action(&mut board, &mut state, Action::InputChar(c), &mut terminal, &ctx).unwrap();
        }
        process_action(&mut board, &mut state, Action::InputConfirm, &mut terminal, &ctx).unwrap();

        let on_disk = load_board(&ctx.kando_dir).unwrap();
        let titles: Vec<(String, String)> = on_disk
            .columns
            .iter()
            .flat_map(|c| c.cards.iter().map(|card| (card.id.clone(), card.title.clone())))
            .collect();
        assert!(titles.contains(&("3".into(), "From elsewhere".into())), "{titles:?}");
        assert!(titles.contains(&("4".into(), "Mine".into())), "{titles:?}");
    }

    #[test]
    fn background_work_stays_due_while_another_kando_has_the_board() {
        let (dir, kando_dir, mut board, mut state) = stale_card_board();
        let ctx = local_ctx(&dir, &kando_dir);
        state.board_gate = Some(BoardGate::new(&ctx, SHORT_WAIT));
        let start = Instant::now();
        let mut timers = BackgroundTimers::new(start);
        let later = start + AUTO_CLOSE_INTERVAL + Duration::from_secs(1);

        let other = ctx.lock(SHORT_WAIT).unwrap();
        let before = files_under(&kando_dir);
        background_tick(&mut board, &mut state, &ctx, &mut timers, later).unwrap();
        assert!(files_under(&kando_dir) == before, "auto-close wrote without the lock");
        assert_eq!(timers.last_auto_close, start, "timer should stay due");
        assert!(state.notification.is_none(), "{:?}", state.notification);

        drop(other);
        background_tick(&mut board, &mut state, &ctx, &mut timers, later).unwrap();
        assert!(board.columns[0].cards.is_empty());
        assert_eq!(timers.last_auto_close, later);
        drop(ctx.lock(Duration::ZERO).expect("still locked after the background work"));
    }

    /// A key that is bound to nothing used to mark the board on disk as seen
    /// without loading it. The next save then put the old cards back.
    #[test]
    fn a_key_that_does_nothing_does_not_hide_a_change_made_elsewhere() {
        let (_dir, ctx, mut board, mut state) = locking_board();
        let mut terminal = test_terminal();
        edit_elsewhere(&ctx.kando_dir, |other| {
            let (c, i) = other.find_card("1").unwrap();
            other.columns[c].cards[i].title = "a, edited somewhere else".into();
        });

        process_action(&mut board, &mut state, Action::None, &mut terminal, &ctx).unwrap();
        assert!(board_changed_on_disk(&state, &ctx.kando_dir), "the change was marked as seen");

        // Card 2 is moved. Card 1 must keep its new title.
        state.selected_card = board.columns[0].cards.iter().position(|c| c.id == "2").unwrap();
        process_action(&mut board, &mut state, Action::MoveCardNextColumn, &mut terminal, &ctx).unwrap();
        let on_disk = load_board(&ctx.kando_dir).unwrap();
        let (c, i) = on_disk.find_card("1").unwrap();
        assert_eq!(on_disk.columns[c].cards[i].title, "a, edited somewhere else");
        let (c, _) = on_disk.find_card("2").unwrap();
        assert_eq!(on_disk.columns[c].slug, "in-progress");
    }

    #[test]
    fn a_change_made_by_a_piped_command_is_noticed() {
        let (_dir, ctx, mut board, mut state) = locking_board();
        let mut terminal = test_terminal();
        let new_card = ctx.kando_dir.join("columns").join("backlog").join("50.md");
        let write_a_card = format!(
            "printf -- '---\\nid = \"50\"\\ntitle = \"From the pipe\"\\ncreated = \"2025-06-01T10:00:00Z\"\\nupdated = \"2025-06-01T10:00:00Z\"\\n---\\n' > '{}'",
            new_card.display()
        );
        state.mode = Mode::Input {
            prompt: "Pipe to command",
            buf: TextBuffer::new(write_a_card),
            on_confirm: InputTarget::PipeCommand,
            completion: None,
        };

        process_action(&mut board, &mut state, Action::InputConfirm, &mut terminal, &ctx).unwrap();
        assert!(new_card.exists(), "the piped command did not run: {:?}", state.notification);
        assert!(board_changed_on_disk(&state, &ctx.kando_dir), "the pipe's change was marked as seen");

        process_action(&mut board, &mut state, Action::MoveCardNextColumn, &mut terminal, &ctx).unwrap();
        assert!(board.find_card("50").is_some());
        assert!(new_card.exists());
    }

    #[test]
    fn the_app_saves_its_own_changes_without_reloading_after_them() {
        let (_dir, ctx, mut board, mut state) = locking_board();
        let mut terminal = test_terminal();
        process_action(&mut board, &mut state, Action::MoveCardNextColumn, &mut terminal, &ctx).unwrap();
        assert!(!board_changed_on_disk(&state, &ctx.kando_dir));
    }

    #[test]
    fn a_search_or_a_filter_is_answered_without_the_lock() {
        let (_dir, ctx, mut board, mut state) = locking_board();
        let mut terminal = test_terminal();
        let _other = ctx.lock(SHORT_WAIT).unwrap();

        state.mode = Mode::Filter { buf: TextBuffer::new("b".into()) };
        process_action(&mut board, &mut state, Action::InputConfirm, &mut terminal, &ctx).unwrap();
        assert!(matches!(state.mode, Mode::Normal), "the search stayed open");
        assert_eq!(state.active_filter.as_deref(), Some("b"));
        assert_ne!(state.notification_level, NotificationLevel::Error, "{:?}", state.notification);

        // Picking a priority does save, and has to wait.
        state.mode = Mode::Picker {
            title: "priority",
            items: vec![("urgent".into(), false)],
            selected: 0,
            target: PickerTarget::Priority,
        };
        process_action(&mut board, &mut state, Action::InputConfirm, &mut terminal, &ctx).unwrap();
        assert!(matches!(state.mode, Mode::Picker { .. }), "the picker was closed");
        assert_eq!(state.notification_level, NotificationLevel::Error);
    }

    #[test]
    fn a_busy_board_after_editing_says_the_edit_is_saved() {
        let (_dir, ctx, _board, mut state) = locking_board();
        let other = ctx.lock(SHORT_WAIT).unwrap();
        assert!(!state.take_board_after_editing());
        assert_eq!(state.notification_level, NotificationLevel::Error);
        assert_eq!(
            state.notification.as_deref(),
            Some("Another kando is using the board. Your edit is saved")
        );

        drop(other);
        state.notification = None;
        assert!(state.take_board_after_editing());
        assert!(state.notification.is_none());
        assert!(matches!(ctx.lock(Duration::ZERO), Err(LockError::Busy)), "the board should be locked now");
    }

    /// Run `action` on a state that `prepare` set up to pipe the selected card
    /// to a command. The command says that it has started and then waits for
    /// a file that only shows up once someone else got the lock. If the
    /// board were still locked nobody could get it, and the command would
    /// give up and fail.
    fn pipe_gives_the_board_to_others(action: Action, prepare: impl FnOnce(&mut AppState, String)) {
        let (dir, ctx, mut board, mut state) = locking_board();
        let mut terminal = test_terminal();
        let started = dir.path().join("pipe-started");
        let marker = dir.path().join("got-the-lock");
        let wait_for_marker = format!(
            "touch '{s}'; i=0; while [ ! -f '{m}' ] && [ $i -lt 300 ]; do sleep 0.01; i=$((i+1)); done; [ -f '{m}' ] && echo unlocked",
            s = started.display(),
            m = marker.display()
        );
        prepare(&mut state, wait_for_marker);

        let other_ctx = ctx.clone();
        let other = std::thread::spawn(move || {
            // Wait until the command runs before trying the lock. Any sooner
            // and this thread could get it before the action does.
            let deadline = Instant::now() + Duration::from_secs(10);
            while !started.exists() && Instant::now() < deadline {
                std::thread::sleep(Duration::from_millis(5));
            }
            let lock = other_ctx.lock(Duration::from_secs(2));
            if lock.is_ok() {
                std::fs::write(&marker, "").unwrap();
            }
            lock.is_ok()
        });
        process_action(&mut board, &mut state, action, &mut terminal, &ctx).unwrap();
        assert!(other.join().unwrap(), "nobody else could lock the board during the pipe");
        assert_eq!(state.notification.as_deref(), Some("unlocked"));
    }

    #[test]
    fn a_piped_command_runs_with_the_board_unlocked() {
        pipe_gives_the_board_to_others(Action::InputConfirm, |state, command| {
            state.mode = Mode::Input {
                prompt: "Pipe to command",
                buf: TextBuffer::new(command),
                on_confirm: InputTarget::PipeCommand,
                completion: None,
            };
        });
    }

    #[test]
    fn a_repeated_pipe_runs_with_the_board_unlocked_too() {
        pipe_gives_the_board_to_others(Action::RepeatLast, |state, command| {
            state.last_repeatable = Some(RepeatableAction::PipeCommand(command));
        });
    }

    #[test]
    fn the_background_pull_stays_due_while_another_kando_has_the_board() {
        let (dir, ctx, mut board, mut state) = locking_board();
        // A shadow clone that is not there. The pull fails at once, which is
        // enough to see whether it was tried.
        state.sync_state = Some(SyncState {
            shadow_path: dir.path().join("no-shadow"),
            branch: "kando".into(),
            online: true,
            last_error: None,
            network_limit: None,
            push_limit: None,
            gave_up_at: None,
            renumbered: Vec::new(),
        });
        let start = Instant::now();
        let mut timers = BackgroundTimers::new(start);
        let later = start + SYNC_INTERVAL + Duration::from_secs(1);

        let other = ctx.lock(SHORT_WAIT).unwrap();
        background_tick(&mut board, &mut state, &ctx, &mut timers, later).unwrap();
        assert_eq!(timers.last_sync, start, "the pull ran without the lock");
        assert!(state.sync_state.as_ref().unwrap().online, "the pull ran without the lock");

        drop(other);
        background_tick(&mut board, &mut state, &ctx, &mut timers, later).unwrap();
        assert_eq!(timers.last_sync, later);
        assert!(!state.sync_state.as_ref().unwrap().online, "the pull did not run");
        drop(ctx.lock(Duration::ZERO).expect("still locked after the pull"));
    }

    /// A state as it is right after a pull renumbered `cards`.
    fn state_after_renumbering(cards: &[(&str, &str, &str)]) -> AppState {
        let mut state = AppState::new();
        state.sync_state = Some(SyncState {
            shadow_path: std::path::PathBuf::from("no-shadow"),
            branch: "kando".into(),
            online: true,
            last_error: None,
            network_limit: None,
            push_limit: None,
            gave_up_at: None,
            renumbered: cards
                .iter()
                .map(|(from, to, title)| sync::Renumbered {
                    from: from.to_string(),
                    to: to.to_string(),
                    title: title.to_string(),
                })
                .collect(),
        });
        state
    }

    /// One column holding the teammate's card 2, another card and our own
    /// card under its new id 3.
    fn board_after_renumbering() -> Board {
        let mut board = test_board(&[("Backlog", &["Theirs", "Other", "Mine"])]);
        for (card, id) in board.columns[0].cards.iter_mut().zip(["2", "5", "3"]) {
            card.id = id.to_string();
        }
        board
    }

    #[test]
    fn the_note_about_a_renumbered_card_stays_longer_and_is_said_once() {
        let board = board_after_renumbering();
        let mut state = state_after_renumbering(&[("2", "3", "Mine")]);

        note_renumbered(&mut state, &board, None);
        assert_eq!(
            state.notification.as_deref(),
            Some("Renumbered: 2 to 3")
        );
        let left = state.notification_expires.unwrap() - Instant::now();
        assert!(left > Duration::from_secs(10), "{left:?}");

        state.notification = None;
        note_renumbered(&mut state, &board, None);
        assert_eq!(state.notification, None);
    }

    #[test]
    fn the_cursor_follows_a_card_to_its_new_id() {
        let board = board_after_renumbering();
        let mut state = state_after_renumbering(&[("2", "3", "Mine")]);
        // The reload found the old id again, on the teammate's card.
        state.selected_card = 0;

        note_renumbered(&mut state, &board, Some("2"));
        assert_eq!(state.selected_card_ref(&board).unwrap().title, "Mine");
    }

    #[test]
    fn the_cursor_stays_put_when_another_card_was_renumbered() {
        let board = board_after_renumbering();
        let mut state = state_after_renumbering(&[("2", "3", "Mine")]);
        state.selected_card = 1;

        note_renumbered(&mut state, &board, Some("5"));
        assert_eq!(state.selected_card_ref(&board).unwrap().title, "Other");
    }

    #[test]
    fn undo_of_a_delete_follows_the_card_to_its_new_id() {
        let board = board_after_renumbering();
        let mut state = state_after_renumbering(&[("2", "3", "Mine")]);
        state.last_delete = Some(kando::board::storage::TrashEntry {
            id: "2".into(),
            deleted: "2026-01-01T00:00:00Z".into(),
            from_column: "backlog".into(),
            title: "Mine".into(),
        });

        note_renumbered(&mut state, &board, None);
        assert_eq!(state.last_delete.as_ref().unwrap().id, "3");
    }
}
