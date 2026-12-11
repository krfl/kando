use ratatui::layout::Rect;
use ratatui::style::{Color, Modifier, Style};
use ratatui::text::{Line, Span};
use ratatui::widgets::Paragraph;
use ratatui::Frame;
use unicode_width::UnicodeWidthStr;

use super::theme::{self, Theme};
use crate::app::{AppState, Mode, NotificationLevel, RiskLevel, TextBuffer};
use kando_core::board::Board;

pub fn render_status_bar(f: &mut Frame, area: Rect, state: &AppState, board: &Board) {
    // Full-line modes (Filter, Input, Confirm) take over the entire bar
    if let Some(mut line) = render_full_line_mode(state) {
        // An error still has to be seen. With a prompt open it usually says
        // why the answer just given did not go through, a busy board for
        // one, and the prompt stays open for another try.
        if let (Some(error), NotificationLevel::Error) = (&state.notification, state.notification_level) {
            line.spans.push(Span::raw("   "));
            line.spans.push(Span::styled(error.as_str(), Style::default().fg(Theme::STATUS_ERROR)));
        }
        let paragraph = Paragraph::new(line).style(Theme::status_style());
        f.render_widget(paragraph, area);
        return;
    }

    // Three-zone layout for all other modes
    let left = build_left_zone(state);
    let right = build_right_zone(state, &board.name);

    let left_width: usize = left.iter().map(|s| s.content.width()).sum();
    let right_width: usize = right.iter().map(|s| s.content.width()).sum();
    let total_width = area.width as usize;

    // Center zone: notification (fills remaining space)
    let center_avail = total_width.saturating_sub(left_width + right_width);
    let center = build_center_zone(state, center_avail);

    let mut spans = left;
    spans.extend(center);
    spans.extend(right);

    let line = Line::from(spans);
    let paragraph = Paragraph::new(line).style(Theme::status_style());
    f.render_widget(paragraph, area);
}

/// Build the left zone: mode badge + active filters.
fn build_left_zone(state: &AppState) -> Vec<Span<'_>> {
    let mode_str = match &state.mode {
        Mode::Normal => "NORMAL",
        Mode::Goto => "GOTO",
        Mode::GotoColumn => "GOTO COL",
        Mode::Space => "SPACE",
        Mode::Column => "COLUMN",
        Mode::ColMove => "MOVE COL",
        Mode::FilterMenu => "FILTER",
        Mode::CardDetail { .. } => "DETAIL",
        Mode::Metrics { .. } => "METRICS",
        Mode::Help { .. } => "HELP",
        Mode::Template => "TEMPLATE",
        Mode::Picker { .. } => "PICKER",
        // Full-line modes handled separately
        Mode::Input { .. } | Mode::Confirm { .. } | Mode::Filter { .. } => "",
    };

    let mut spans = vec![
        Span::styled(
            format!(" {mode_str} "),
            Style::default()
                .fg(Theme::FG)
                .add_modifier(Modifier::BOLD | Modifier::REVERSED),
        ),
        Span::raw(" "),
    ];

    // Show text filter if active
    if let Some(ref filter) = state.active_filter {
        spans.push(Span::styled(
            format!("/{filter} "),
            Style::default().fg(Theme::FG),
        ));
    }

    // Show active tag filters
    for tag in &state.active_tag_filters {
        spans.push(Span::styled(
            format!("@{tag} "),
            Style::default().fg(Theme::tag_color(tag)),
        ));
    }

    // Show active assignee filters
    for assignee in &state.active_assignee_filters {
        spans.push(Span::styled(
            format!("@{assignee} "),
            Style::default().fg(Theme::ASSIGNEE),
        ));
    }

    // Show active staleness filters
    if !state.active_staleness_filters.is_empty() {
        let labels = state.active_staleness_filters.join(",");
        spans.push(Span::styled(
            format!("[{labels}] "),
            Style::default().fg(Theme::FG),
        ));
    }

    spans
}

/// Build the right zone: repeat hint + board name + sync status.
fn build_right_zone<'a>(state: &'a AppState, board_name: &'a str) -> Vec<Span<'a>> {
    let mut spans = Vec::with_capacity(4);

    // Show repeat-last-action hint
    if let Some(ref repeatable) = state.last_repeatable {
        let style = match repeatable.risk_level() {
            RiskLevel::High => Style::default().fg(Color::Yellow).add_modifier(Modifier::BOLD),
            _ => Style::default().fg(Theme::FG),
        };
        spans.push(Span::styled(
            format!(". {}  ", repeatable.hint()),
            style,
        ));
    }

    // Board name
    spans.push(Span::styled(
        board_name,
        Theme::dim_style(),
    ));

    // Sync status (at far right edge)
    if let Some(ref sync_state) = state.sync_state {
        spans.push(Span::raw(" "));
        let icons = theme::icons(state.nerd_font);
        let (sync_icon, sync_color) = if sync_state.online {
            (icons.sync_online, Theme::WIP_OK)
        } else {
            (icons.sync_offline, Theme::WIP_OVER)
        };
        spans.push(Span::styled(sync_icon, Style::default().fg(sync_color)));
    }

    spans.push(Span::raw(" "));
    spans
}

/// Build the center zone: notification text padded to fill available width.
fn build_center_zone<'a>(state: &'a AppState, avail_width: usize) -> Vec<Span<'a>> {
    if let Some(ref notif) = state.notification {
        let notif_width = notif.width();
        let color = match state.notification_level {
            NotificationLevel::Info => Theme::FG,
            NotificationLevel::Error => Theme::STATUS_ERROR,
        };

        if notif_width >= avail_width {
            // Notification wider than available, so just show it truncated
            // The last two cells mark the cut and keep the text off whatever
            // comes next on the line.
            let mut truncated: String = notif.chars().take(avail_width.saturating_sub(2)).collect();
            if avail_width >= 2 {
                truncated.push_str("\u{2026} ");
            }
            return vec![Span::styled(truncated, Style::default().fg(color))];
        }

        // Center the notification in the available space
        let pad_total = avail_width - notif_width;
        let pad_left = pad_total / 2;
        let pad_right = pad_total - pad_left;

        // Hook notifications: prepend icon in DIM, then the message
        if state.notification_is_hook {
            let icons = theme::icons(state.nerd_font);
            let prefix = format!("{}  ", icons.hook);
            let prefix_width = prefix.width();
            // Recalculate padding to account for the prefix
            let full_width = prefix_width + notif_width;
            let pad_total = avail_width.saturating_sub(full_width);
            let pad_left = pad_total / 2;
            let pad_right = pad_total - pad_left;
            return vec![
                Span::raw(" ".repeat(pad_left)),
                Span::styled(prefix, Theme::dim_style()),
                Span::styled(notif.as_str(), Style::default().fg(color)),
                Span::raw(" ".repeat(pad_right)),
            ];
        }

        vec![
            Span::raw(" ".repeat(pad_left)),
            Span::styled(notif.as_str(), Style::default().fg(color)),
            Span::raw(" ".repeat(pad_right)),
        ]
    } else {
        // No notification, so just fill with spaces
        vec![Span::raw(" ".repeat(avail_width))]
    }
}

/// Build spans for text input with a visible block cursor at `buf.cursor`.
///
/// Produces: leading space + text before cursor | reversed char at cursor | text after cursor.
/// When the cursor is at the end, a reversed space serves as the block cursor.
fn cursor_spans(buf: &TextBuffer) -> Vec<Span<'_>> {
    let char_count = buf.input.chars().count();
    let before: String = buf.input.chars().take(buf.cursor).collect();
    let cursor_style = Style::default().add_modifier(Modifier::REVERSED);

    if buf.cursor >= char_count {
        // Cursor at end: show reversed space as block cursor
        vec![
            Span::raw(format!(" {}", before)),
            Span::styled(" ", cursor_style),
        ]
    } else {
        // Cursor in middle: reverse the char under cursor
        let cursor_char: String = buf.input.chars().nth(buf.cursor).unwrap().to_string();
        let after: String = buf.input.chars().skip(buf.cursor + 1).collect();
        vec![
            Span::raw(format!(" {}", before)),
            Span::styled(cursor_char, cursor_style),
            Span::raw(after),
        ]
    }
}

/// Render full-line modes (Filter, Input, Confirm).
fn render_full_line_mode<'a>(state: &'a AppState) -> Option<Line<'a>> {
    match &state.mode {
        Mode::Filter { buf } => {
            let mut spans = vec![
                Span::styled(
                    " / ",
                    Style::default()
                        .fg(Theme::FG)
                        .add_modifier(Modifier::BOLD | Modifier::REVERSED),
                ),
            ];
            spans.extend(cursor_spans(buf));
            Some(Line::from(spans))
        }
        Mode::Input { prompt, buf, .. } => {
            let mut spans = vec![
                Span::styled(
                    format!(" {prompt} "),
                    Style::default()
                        .fg(Theme::FG)
                        .add_modifier(Modifier::BOLD | Modifier::REVERSED),
                ),
            ];
            spans.extend(cursor_spans(buf));
            if let Some(ref ghost) = state.ghost_text {
                spans.push(Span::styled(ghost.as_str(), Theme::dim_style()));
            }
            Some(Line::from(spans))
        }
        Mode::Confirm { prompt, .. } => {
            let spans = vec![Span::styled(
                format!(" {prompt} (y/n) "),
                Style::default()
                    .fg(Theme::FG)
                    .add_modifier(Modifier::BOLD | Modifier::REVERSED),
            )];
            Some(Line::from(spans))
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn buf(input: &str, cursor: usize) -> TextBuffer {
        TextBuffer { input: input.to_string(), cursor }
    }

    #[test]
    fn a_note_too_long_for_the_line_is_cut_with_a_mark_and_a_gap() {
        let mut state = AppState::new();
        state.notify("0123456789");
        let spans = build_center_zone(&state, 6);
        assert_eq!(spans.len(), 1);
        assert_eq!(spans[0].content.as_ref(), "0123\u{2026} ");

        let spans = build_center_zone(&state, 11);
        let line: String = spans.iter().map(|s| s.content.as_ref()).collect();
        assert_eq!(line, "0123456789 ");
    }

    #[test]
    fn cursor_at_end_shows_reversed_space() {
        let b = buf("hello", 5);
        let spans = cursor_spans(&b);
        assert_eq!(spans.len(), 2);
        assert_eq!(spans[0].content.as_ref(), " hello");
        assert_eq!(spans[1].content.as_ref(), " ");
        assert!(spans[1].style.add_modifier.contains(Modifier::REVERSED));
    }

    #[test]
    fn cursor_in_middle_reverses_char() {
        let b = buf("hello", 2);
        let spans = cursor_spans(&b);
        assert_eq!(spans.len(), 3);
        assert_eq!(spans[0].content.as_ref(), " he");
        assert_eq!(spans[1].content.as_ref(), "l");
        assert!(spans[1].style.add_modifier.contains(Modifier::REVERSED));
        assert_eq!(spans[2].content.as_ref(), "lo");
    }

    #[test]
    fn cursor_at_start_reverses_first_char() {
        let b = buf("hello", 0);
        let spans = cursor_spans(&b);
        assert_eq!(spans.len(), 3);
        assert_eq!(spans[0].content.as_ref(), " ");
        assert_eq!(spans[1].content.as_ref(), "h");
        assert!(spans[1].style.add_modifier.contains(Modifier::REVERSED));
        assert_eq!(spans[2].content.as_ref(), "ello");
    }

    #[test]
    fn empty_input_shows_reversed_space() {
        let b = buf("", 0);
        let spans = cursor_spans(&b);
        assert_eq!(spans.len(), 2);
        assert_eq!(spans[0].content.as_ref(), " ");
        assert_eq!(spans[1].content.as_ref(), " ");
        assert!(spans[1].style.add_modifier.contains(Modifier::REVERSED));
    }

    // --- build_left_zone tests ---

    /// Collect span text content into a Vec for semantic assertions.
    fn span_texts<'a>(spans: &'a [Span<'a>]) -> Vec<&'a str> {
        spans.iter().map(|s| s.content.as_ref()).collect()
    }

    #[test]
    fn left_zone_normal_mode_no_filters() {
        let state = AppState::new();
        let spans = build_left_zone(&state);
        assert_eq!(spans.len(), 2);
        assert_eq!(spans[0].content.as_ref(), " NORMAL ");
        assert_eq!(spans[1].content.as_ref(), " ");
    }

    #[test]
    fn left_zone_shows_active_text_filter() {
        let mut state = AppState::new();
        state.active_filter = Some("bug".to_string());
        let spans = build_left_zone(&state);
        assert!(span_texts(&spans).contains(&"/bug "));
    }

    #[test]
    fn left_zone_shows_tag_filters() {
        let mut state = AppState::new();
        state.active_tag_filters = vec!["urgent".to_string()];
        let spans = build_left_zone(&state);
        let tag_span = spans.iter().find(|s| s.content.contains("@urgent")).unwrap();
        assert_eq!(tag_span.style.fg, Some(Theme::tag_color("urgent")));
    }

    #[test]
    fn left_zone_shows_assignee_filters() {
        let mut state = AppState::new();
        state.active_assignee_filters = vec!["alice".to_string()];
        let spans = build_left_zone(&state);
        let assignee_span = spans.iter().find(|s| s.content.contains("@alice")).unwrap();
        assert_eq!(assignee_span.style.fg, Some(Theme::ASSIGNEE));
    }

    #[test]
    fn left_zone_shows_staleness_filters() {
        let mut state = AppState::new();
        state.active_staleness_filters = vec!["stale".to_string(), "very stale".to_string()];
        let spans = build_left_zone(&state);
        assert!(span_texts(&spans).contains(&"[stale,very stale] "));
    }

    #[test]
    fn left_zone_multiple_filters_together() {
        let mut state = AppState::new();
        state.active_filter = Some("bug".to_string());
        state.active_tag_filters = vec!["urgent".to_string()];
        state.active_assignee_filters = vec!["alice".to_string()];
        state.active_staleness_filters = vec!["new".to_string()];
        let spans = build_left_zone(&state);
        let texts = span_texts(&spans);
        assert!(texts.contains(&"/bug "));
        assert!(texts.contains(&"@urgent "));
        assert!(texts.contains(&"@alice "));
        assert!(texts.contains(&"[new] "));
    }

    // --- build_right_zone tests ---

    #[test]
    fn right_zone_shows_board_name() {
        let state = AppState::new();
        let spans = build_right_zone(&state, "my-project");
        assert_eq!(spans[0].content.as_ref(), "my-project");
        // Secondary text recedes by modifier; comparing the colour alone would
        // pass against any foreground.
        assert_eq!(spans[0].style, Theme::dim_style());
    }

    #[test]
    fn right_zone_no_sync_has_two_spans() {
        let state = AppState::new();
        let spans = build_right_zone(&state, "board");
        // board name + trailing space
        assert_eq!(spans.len(), 2);
        assert_eq!(spans[0].content.as_ref(), "board");
        assert_eq!(spans[1].content.as_ref(), " ");
    }

    #[test]
    fn right_zone_sync_online_shows_icon() {
        use std::path::PathBuf;
        use kando_core::board::sync::SyncState;
        let mut state = AppState::new();
        state.sync_state = Some(SyncState {
            shadow_path: PathBuf::new(),
            branch: String::new(),
            online: true,
            last_error: None,
            network_limit: None,
            push_limit: None,
            gave_up_at: None,
            renumbered: Vec::new(),
        });
        let spans = build_right_zone(&state, "board");
        // board name, space, sync icon, trailing space
        assert_eq!(spans.len(), 4);
        let icons = super::super::theme::icons(false);
        assert_eq!(spans[2].content.as_ref(), icons.sync_online);
        assert_eq!(spans[2].style.fg, Some(Theme::WIP_OK));
    }

    #[test]
    fn right_zone_sync_offline_shows_icon() {
        use std::path::PathBuf;
        use kando_core::board::sync::SyncState;
        let mut state = AppState::new();
        state.sync_state = Some(SyncState {
            shadow_path: PathBuf::new(),
            branch: String::new(),
            online: false,
            last_error: None,
            network_limit: None,
            push_limit: None,
            gave_up_at: None,
            renumbered: Vec::new(),
        });
        let spans = build_right_zone(&state, "board");
        let icons = super::super::theme::icons(false);
        assert_eq!(spans[2].content.as_ref(), icons.sync_offline);
        assert_eq!(spans[2].style.fg, Some(Theme::WIP_OVER));
    }

    #[test]
    fn left_zone_template_mode_shows_badge() {
        let mut state = AppState::new();
        state.mode = Mode::Template;
        let spans = build_left_zone(&state);
        assert_eq!(spans[0].content.as_ref(), " TEMPLATE ");
    }

    // --- right zone repeat hint tests ---

    #[test]
    fn right_zone_shows_repeat_hint() {
        use crate::app::RepeatableAction;
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::Archive);
        let spans = build_right_zone(&state, "board");
        let texts = span_texts(&spans);
        assert!(texts.contains(&". archive  "));
    }

    #[test]
    fn right_zone_no_repeat_hint_when_none() {
        let state = AppState::new();
        let spans = build_right_zone(&state, "board");
        let texts = span_texts(&spans);
        assert!(!texts.iter().any(|t| t.starts_with(". ")));
    }

    #[test]
    fn right_zone_repeat_hint_low_risk_fg() {
        use crate::app::RepeatableAction;
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::SetTags(vec![]));
        let spans = build_right_zone(&state, "board");
        let hint_span = spans.iter().find(|s| s.content.starts_with(". ")).unwrap();
        assert_eq!(hint_span.style.fg, Some(Theme::FG));
        assert_eq!(hint_span.style.bg, None);
    }

    #[test]
    fn right_zone_repeat_hint_normal_risk_fg() {
        use crate::app::RepeatableAction;
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::Archive);
        let spans = build_right_zone(&state, "board");
        let hint_span = spans.iter().find(|s| s.content.starts_with(". ")).unwrap();
        assert_eq!(hint_span.style.fg, Some(Theme::FG));
        assert_eq!(hint_span.style.bg, None);
    }

    #[test]
    fn right_zone_repeat_hint_high_risk_bold_yellow() {
        use crate::app::RepeatableAction;
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::DeleteCard);
        let spans = build_right_zone(&state, "board");
        let hint_span = spans.iter().find(|s| s.content.starts_with(". ")).unwrap();
        assert_eq!(hint_span.style.fg, Some(Color::Yellow));
        assert!(hint_span.style.add_modifier.contains(Modifier::BOLD));
    }

    #[test]
    fn right_zone_repeat_hint_delete_text() {
        use crate::app::RepeatableAction;
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::DeleteCard);
        let spans = build_right_zone(&state, "board");
        let texts = span_texts(&spans);
        assert!(texts.contains(&". delete  "));
    }

    #[test]
    fn right_zone_repeat_hint_col_remove_text() {
        use crate::app::RepeatableAction;
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::ColRemove);
        let spans = build_right_zone(&state, "board");
        let texts = span_texts(&spans);
        assert!(texts.contains(&". remove col  "));
    }

    #[test]
    fn right_zone_repeat_hint_ends_with_double_space() {
        use crate::app::RepeatableAction;
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::Archive);
        let spans = build_right_zone(&state, "board");
        let hint_span = spans.iter().find(|s| s.content.starts_with(". ")).unwrap();
        assert!(hint_span.content.ends_with("  "), "hint must end with double space");
    }

    #[test]
    fn right_zone_repeat_hint_with_sync_icon_span_order() {
        use crate::app::RepeatableAction;
        use std::path::PathBuf;
        use kando_core::board::sync::SyncState;
        let mut state = AppState::new();
        state.last_repeatable = Some(RepeatableAction::Archive);
        state.sync_state = Some(SyncState {
            shadow_path: PathBuf::new(),
            branch: String::new(),
            online: true,
            last_error: None,
            network_limit: None,
            push_limit: None,
            gave_up_at: None,
            renumbered: Vec::new(),
        });
        let spans = build_right_zone(&state, "my-project");
        assert_eq!(spans.len(), 5);
        assert!(spans[0].content.starts_with(". "));
        assert_eq!(spans[1].content.as_ref(), "my-project");
    }

    fn status_line(state: &AppState) -> String {
        let board = Board {
            name: "work".into(),
            next_card_id: 1,
            policies: Default::default(),
            sync_branch: None,
            nerd_font: false,
            created_at: None,
            columns: Vec::new(),
        };
        let mut terminal = ratatui::Terminal::new(ratatui::backend::TestBackend::new(100, 1)).unwrap();
        terminal.draw(|f| render_status_bar(f, f.area(), state, &board)).unwrap();
        let buffer = terminal.backend().buffer();
        (0..buffer.area.width).map(|x| buffer[(x, 0)].symbol()).collect()
    }

    #[test]
    fn an_error_is_shown_next_to_an_open_prompt() {
        let prompts = [
            Mode::Input {
                prompt: "New card",
                buf: buf("Typed with care", 15),
                on_confirm: crate::app::InputTarget::NewCardTitle,
                completion: None,
            },
            Mode::Confirm { prompt: "Delete card?", on_confirm: crate::app::ConfirmTarget::DeleteCard("1".into()) },
            Mode::Filter { buf: buf("needle", 6) },
        ];
        for mode in prompts {
            let mut state = AppState::new();
            state.mode = mode;
            let without = status_line(&state);
            state.notify_error("Another kando is using the board");
            let with = status_line(&state);
            assert!(with.contains("Another kando is using the board"), "{with:?}");
            assert!(with.starts_with(without.trim_end()), "the prompt changed: {with:?}");

            // A plain notice does not crowd the prompt.
            state.notify("Card moved");
            assert_eq!(status_line(&state), without);
        }
    }
}
