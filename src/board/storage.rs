use std::fs;
use std::path::{Path, PathBuf};

use chrono::{DateTime, Utc};
use serde::{Deserialize, Serialize};

use super::{slug_to_name, Board, Card, Column, Policies, Template};
use crate::config::{BoardConfig, KandoToml};

#[derive(Debug, Clone)]
pub enum BoardMode {
    Local,
    GitSync {
        #[allow(dead_code)]
        shadow_root: PathBuf,
        branch: String,
    },
}

#[derive(Debug, Clone)]
pub struct BoardContext {
    /// Path to `.kando/` (local dir or shadow dir).
    pub kando_dir: PathBuf,
    /// Project root (parent of `.kando/` or `.kando.toml`).
    pub project_root: PathBuf,
    pub mode: BoardMode,
}

impl BoardContext {
    /// The context for the git-synced board of the repository that
    /// `project_root` is in. Works before the shadow clone has been set up.
    pub fn for_git_sync(project_root: &Path, branch: &str) -> Result<Self, crate::board::sync::SyncError> {
        use crate::board::sync;

        let git_root = sync::find_git_root(project_root).ok_or(sync::SyncError::NotGitRepo)?;
        let remote_url = sync::get_remote_url(&git_root)?;
        let shadow_root = sync::shadow_dir_for(&remote_url);
        Ok(Self {
            kando_dir: shadow_root.join(".kando"),
            project_root: project_root.to_path_buf(),
            mode: BoardMode::GitSync { shadow_root, branch: branch.to_string() },
        })
    }

    pub fn is_git_sync(&self) -> bool {
        matches!(self.mode, BoardMode::GitSync { .. })
    }

    /// Commit the board and push it to the remote. A local board has no
    /// remote, so nothing happens for it.
    pub fn sync_push(&self, ss: &mut crate::board::sync::SyncState, msg: &str) {
        if self.is_git_sync() {
            crate::board::sync::commit_and_push_shadow(ss, msg);
        }
    }

    /// Pull changes from the remote. A local board has none to pull.
    pub fn sync_pull(&self, ss: &mut crate::board::sync::SyncState) -> crate::board::sync::SyncStatus {
        if self.is_git_sync() {
            crate::board::sync::pull_shadow(ss)
        } else {
            crate::board::sync::SyncStatus::AlreadyUpToDate
        }
    }
}

#[derive(Debug, thiserror::Error)]
pub enum StorageError {
    #[error("io error: {0}")]
    Io(#[from] std::io::Error),
    #[error("toml serialization error: {0}")]
    TomlSer(#[from] toml::ser::Error),
    #[error("toml deserialization error: {0}")]
    TomlDe(#[from] toml::de::Error),
    #[error(".kando directory not found (walk up from {0})")]
    NotFound(PathBuf),
    #[error("broken git-sync: .kando.toml found at {toml_path} but {reason}")]
    BrokenGitSync { toml_path: PathBuf, reason: String },
    #[error("invalid card file {path}: {reason}")]
    InvalidCard { path: PathBuf, reason: String },
    #[error("invalid slug: {0:?} (must be lowercase alphanumeric and hyphens)")]
    InvalidSlug(String),
    #[error("trash metadata {path} could not be parsed and was left untouched: {reason}")]
    InvalidTrashMeta { path: PathBuf, reason: String },
}

/// A card file that `load_board_report` could not use.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SkippedCard {
    pub path: PathBuf,
    pub reason: String,
}

/// Validate that a slug is safe for use as a directory name.
/// Must start with an alphanumeric character, then only lowercase alphanumeric and hyphens.
/// Supports Unicode letters (e.g. å, ö, ñ), not just ASCII.
fn validate_slug(slug: &str) -> Result<(), StorageError> {
    let first = match slug.chars().next() {
        None => return Err(StorageError::InvalidSlug(slug.to_string())),
        Some(c) => c,
    };
    if !first.is_alphanumeric()
        || slug.chars().any(|c| (!c.is_alphanumeric() && c != '-') || c.is_uppercase())
    {
        return Err(StorageError::InvalidSlug(slug.to_string()));
    }
    Ok(())
}

/// Find the .kando directory by walking up from `start`.
pub fn find_kando_dir(start: &Path) -> Result<PathBuf, StorageError> {
    use crate::board::sync::{cache_root, default_cache_root};
    find_kando_dir_outside(start, &[cache_root(), default_cache_root()])
}

/// Like `find_kando_dir`, but skips `cache_roots`. The default folder for
/// shadow clones is also named `.kando`, so kando would take it for a board
/// in any folder under its parent.
fn find_kando_dir_outside(start: &Path, cache_roots: &[PathBuf]) -> Result<PathBuf, StorageError> {
    let cache_roots: Vec<PathBuf> = cache_roots.iter().filter_map(|root| fs::canonicalize(root).ok()).collect();
    let is_cache_root = |candidate: &Path| {
        !cache_roots.is_empty() && fs::canonicalize(candidate).is_ok_and(|c| cache_roots.contains(&c))
    };
    let mut dir = start.to_path_buf();
    loop {
        let candidate = dir.join(".kando");
        if candidate.is_dir() && !is_cache_root(&candidate) {
            return Ok(candidate);
        }
        if !dir.pop() {
            return Err(StorageError::NotFound(start.to_path_buf()));
        }
    }
}

/// Find the `.kando.toml` marker by walking up from `start`.
fn find_kando_toml(start: &Path) -> Option<PathBuf> {
    let mut dir = start.to_path_buf();
    loop {
        let candidate = dir.join(".kando.toml");
        if candidate.is_file() {
            return Some(candidate);
        }
        if !dir.pop() {
            return None;
        }
    }
}

/// Check if the current directory's git repo has a `kando` branch (local or remote).
fn has_kando_branch(git_root: &Path) -> Option<String> {
    use std::process::Command;

    // Check local branches
    let output = Command::new("git")
        .args(["branch", "--list", "kando"])
        .current_dir(git_root)
        .output()
        .ok()?;
    let stdout = String::from_utf8_lossy(&output.stdout);
    if stdout.lines().any(|l| {
        let trimmed = l.trim();
        trimmed == "kando" || trimmed == "* kando"
    }) {
        return Some("kando".to_string());
    }

    // Check remote branches
    let output = Command::new("git")
        .args(["branch", "-r", "--list", "origin/kando"])
        .current_dir(git_root)
        .output()
        .ok()?;
    let stdout = String::from_utf8_lossy(&output.stdout);
    if stdout.lines().any(|l| l.trim() == "origin/kando") {
        return Some("kando".to_string());
    }

    None
}

/// Resolve the board context by searching for `.kando.toml` (git-synced) or `.kando/` (local).
///
/// Resolution order:
/// 1. Walk up looking for `.kando.toml` → GitSync mode (shadow-primary)
/// 2. Walk up looking for `.kando/` directory → Local mode
/// 3. Check for `kando` branch in git repo → auto-bootstrap GitSync
/// 4. Error: no board found
pub fn resolve_board(start: &Path) -> Result<BoardContext, StorageError> {
    use crate::board::sync;

    // 1. Look for .kando.toml (git-synced board)
    if let Some(toml_path) = find_kando_toml(start) {
        let project_root = toml_path.parent().unwrap().to_path_buf();
        let toml_str = fs::read_to_string(&toml_path)?;
        let kando_toml: KandoToml = toml::from_str(&toml_str)?;

        let git_root = sync::find_git_root(&project_root)
            .ok_or_else(|| StorageError::BrokenGitSync {
                toml_path: toml_path.clone(),
                reason: "no git repository found".to_string(),
            })?;
        let remote_url = sync::get_remote_url(&git_root).map_err(|_| {
            StorageError::BrokenGitSync {
                toml_path: toml_path.clone(),
                reason: "no git remote configured".to_string(),
            }
        })?;
        let shadow_root = sync::shadow_dir_for(&remote_url);
        let kando_dir = shadow_root.join(".kando");

        return Ok(BoardContext {
            kando_dir,
            project_root,
            mode: BoardMode::GitSync {
                shadow_root,
                branch: kando_toml.branch,
            },
        });
    }

    // 2. Look for .kando/ directory (local board)
    if let Ok(kando_dir) = find_kando_dir(start) {
        let project_root = kando_dir.parent().unwrap().to_path_buf();
        return Ok(BoardContext {
            kando_dir,
            project_root,
            mode: BoardMode::Local,
        });
    }

    // 3. Check for kando branch in git repo (auto-bootstrap)
    if let Some(git_root) = sync::find_git_root(start) {
        if let Some(branch) = has_kando_branch(&git_root) {
            if let Ok(remote_url) = sync::get_remote_url(&git_root) {
                let shadow_root = sync::shadow_dir_for(&remote_url);
                let kando_dir = shadow_root.join(".kando");
                let project_root = git_root.clone();

                // Write .kando.toml for future discovery
                let kando_toml = KandoToml { branch: branch.clone() };
                let toml_str = toml::to_string_pretty(&kando_toml).unwrap_or_else(|_| {
                    format!("branch = \"{branch}\"\n")
                });
                let _ = fs::write(git_root.join(".kando.toml"), toml_str);

                return Ok(BoardContext {
                    kando_dir,
                    project_root,
                    mode: BoardMode::GitSync {
                        shadow_root,
                        branch,
                    },
                });
            }
        }
    }

    // 4. No board found
    Err(StorageError::NotFound(start.to_path_buf()))
}

/// Default column definitions for a new board.
fn default_columns() -> Vec<ColumnConfig> {
    vec![
        ColumnConfig {
            slug: "backlog".into(),
            name: "Backlog".into(),
            order: 0,
            wip_limit: None,
            hidden: None,
        },
        ColumnConfig {
            slug: "in-progress".into(),
            name: "In Progress".into(),
            order: 1,
            wip_limit: Some(3),
            hidden: None,
        },
        ColumnConfig {
            slug: "done".into(),
            name: "Done".into(),
            order: 2,
            wip_limit: None,
            hidden: None,
        },
        ColumnConfig {
            slug: "archive".into(),
            name: "Archive".into(),
            order: 3,
            wip_limit: None,
            hidden: Some(true),
        },
    ]
}

/// Initialize a new .kando directory at a specific target path with default config and columns.
pub fn init_board_at(kando_dir: &Path, name: &str, sync_branch: Option<&str>) -> Result<PathBuf, StorageError> {
    fs::create_dir_all(kando_dir)?;

    let columns_dir = kando_dir.join("columns");
    let cols = default_columns();

    for col in &cols {
        let col_dir = columns_dir.join(&col.slug);
        fs::create_dir_all(&col_dir)?;
    }

    let config = BoardConfig {
        board: BoardSection {
            name: name.to_string(),
            next_card_id: 1,
            policies: Policies::default(),
            sync_branch: sync_branch.map(|s| s.to_string()),
            nerd_font: false,
            created_at: Some(Utc::now().format("%Y-%m-%dT%H:%M:%SZ").to_string()),
        },
        columns: cols,
    };
    let config_str = toml::to_string_pretty(&config)?;
    write_atomic(&kando_dir.join("config.toml"), &config_str)?;

    save_local_config(kando_dir, &crate::config::LocalConfig::default())?;

    Ok(kando_dir.to_path_buf())
}

/// Initialize a new .kando directory with default config and columns.
pub fn init_board(root: &Path, name: &str, sync_branch: Option<&str>) -> Result<PathBuf, StorageError> {
    let kando_dir = init_board_at(&root.join(".kando"), name, sync_branch)?;
    // The lock file of a local board lives in `.kando/`. Listing it now means
    // the ignore file does not change the first time the board is locked.
    let _ = ensure_gitignore_entry(&kando_dir, crate::board::lock::LOCK_FILE); // best-effort
    Ok(kando_dir)
}

/// Load the full board from a .kando directory.
///
/// Card files that cannot be used are skipped with a warning on stderr. Use
/// [`load_board_report`] to get the list instead.
pub fn load_board(kando_dir: &Path) -> Result<Board, StorageError> {
    let (board, skipped) = load_board_report(kando_dir)?;
    for s in &skipped {
        eprintln!("Warning: skipping invalid card {}: {}", s.path.display(), s.reason);
    }
    Ok(board)
}

/// The `.md` files in a directory, sorted by file name so loads are deterministic.
fn sorted_md_files(dir: &Path) -> Result<Vec<PathBuf>, StorageError> {
    let mut paths = Vec::new();
    for entry in fs::read_dir(dir)? {
        let path = entry?.path();
        if path.extension().and_then(|e| e.to_str()) == Some("md") {
            paths.push(path);
        }
    }
    paths.sort_by(|a, b| a.file_name().cmp(&b.file_name()));
    Ok(paths)
}

fn file_stem_is(path: &Path, id: &str) -> bool {
    path.file_stem().and_then(|s| s.to_str()) == Some(id)
}

/// Load the full board and report every card file that was skipped.
///
/// A file is skipped when it does not parse as a card, or when another file
/// already supplied the same card id. For duplicates the file named after the
/// id wins. If both or neither are named that way, the one updated most
/// recently wins, which is the right copy after a move that was cut short. On
/// a tie the first one wins, in column order from `config.toml` and then by
/// file name.
pub fn load_board_report(kando_dir: &Path) -> Result<(Board, Vec<SkippedCard>), StorageError> {
    let config_path = kando_dir.join("config.toml");
    let config_str = fs::read_to_string(&config_path)?;
    let config: BoardConfig = toml::from_str(&config_str)?;

    let columns_dir = kando_dir.join("columns");
    let mut skipped = Vec::new();

    // Load every column first so duplicate ids can be resolved across columns.
    let mut loaded: Vec<Vec<(PathBuf, Card)>> = Vec::new();
    for col_config in &config.columns {
        validate_slug(&col_config.slug)?;
        let col_dir = columns_dir.join(&col_config.slug);
        let mut cards = Vec::new();
        if col_dir.exists() {
            for path in sorted_md_files(&col_dir)? {
                match load_card(&path) {
                    Ok(card) => cards.push((path, card)),
                    Err(e) => {
                        let reason = match e {
                            StorageError::InvalidCard { reason, .. } => reason,
                            other => other.to_string(),
                        };
                        skipped.push(SkippedCard { path, reason });
                    }
                }
            }
        }
        loaded.push(cards);
    }

    // For each id, the (column, index) of the file that is kept.
    let mut winners: std::collections::HashMap<String, (usize, usize)> =
        std::collections::HashMap::new();
    for (ci, cards) in loaded.iter().enumerate() {
        for (i, (path, card)) in cards.iter().enumerate() {
            match winners.get(&card.id) {
                None => {
                    winners.insert(card.id.clone(), (ci, i));
                }
                Some(&(wc, wi)) => {
                    let (current_path, current) = &loaded[wc][wi];
                    let current_rank = (file_stem_is(current_path, &card.id), current.updated);
                    let rank = (file_stem_is(path, &card.id), card.updated);
                    if rank > current_rank {
                        winners.insert(card.id.clone(), (ci, i));
                    }
                }
            }
        }
    }

    let mut columns = Vec::new();
    for (ci, (col_config, cards)) in config.columns.iter().zip(loaded).enumerate() {
        let mut kept = Vec::new();
        for (i, (path, card)) in cards.into_iter().enumerate() {
            if winners.get(&card.id) == Some(&(ci, i)) {
                kept.push(card);
            } else {
                skipped.push(SkippedCard { path, reason: "duplicate id".into() });
            }
        }
        let mut col = Column {
            slug: col_config.slug.clone(),
            name: slug_to_name(&col_config.slug),
            order: col_config.order,
            wip_limit: col_config.wip_limit,
            hidden: col_config.hidden.unwrap_or(false),
            cards: kept,
        };
        col.sort_cards();
        columns.push(col);
    }

    columns.sort_by_key(|c| c.order);

    let created_at = config
        .board
        .created_at
        .as_deref()
        .and_then(|s| s.parse::<DateTime<Utc>>().ok());

    // Never hand out an id that a card on disk or in the trash already uses,
    // even if config.toml fell behind (an older save or a hand edit).
    let mut next_card_id = config.board.next_card_id;
    let trash = load_trash_meta(kando_dir);
    let ids = columns
        .iter()
        .flat_map(|c| c.cards.iter().map(|card| card.id.as_str()))
        .chain(trash.entries.iter().map(|e| e.id.as_str()));
    for id in ids {
        if let Ok(n) = id.parse::<u32>() {
            if n >= next_card_id {
                next_card_id = n.saturating_add(1);
            }
        }
    }

    let board = Board {
        name: config.board.name,
        next_card_id,
        policies: config.board.policies,
        sync_branch: config.board.sync_branch,
        nerd_font: config.board.nerd_font,
        created_at,
        columns,
    };
    Ok((board, skipped))
}

/// Write a file by writing a temp file next to it and renaming it into place,
/// so a crash or a full disk never leaves a half written file behind. The temp
/// name starts with `.` and does not end in `.md`, so it can never be loaded as
/// a card.
fn write_atomic(path: &Path, contents: &str) -> std::io::Result<()> {
    let dir = path.parent().unwrap_or_else(|| Path::new("."));
    let name = path.file_name().map(|n| n.to_string_lossy()).unwrap_or_default();
    let tmp = dir.join(format!(".{name}.{}.tmp", std::process::id()));
    if let Err(e) = fs::write(&tmp, contents) {
        let _ = fs::remove_file(&tmp);
        return Err(e);
    }
    if let Err(e) = fs::rename(&tmp, path) {
        let _ = fs::remove_file(&tmp);
        return Err(e);
    }
    Ok(())
}

/// The `next_card_id` currently in `config.toml`, if it can be read.
fn next_card_id_on_disk(kando_dir: &Path) -> Option<u32> {
    next_card_id_in_config(&fs::read_to_string(kando_dir.join("config.toml")).ok()?)
}

/// `next_card_id` in the text of a `config.toml`.
pub(crate) fn next_card_id_in_config(config: &str) -> Option<u32> {
    let table: toml::Table = toml::from_str(config).ok()?;
    let n = table.get("board")?.get("next_card_id")?.as_integer()?;
    u32::try_from(n).ok()
}

/// Set `next_card_id` in `config.toml` and leave every other line as it is,
/// so the change merges with whatever someone else did to the file. Does
/// nothing when the file or the line is missing.
pub(crate) fn set_next_card_id(kando_dir: &Path, next: u32) -> std::io::Result<()> {
    let path = kando_dir.join("config.toml");
    let content = match fs::read_to_string(&path) {
        Ok(content) => content,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(()),
        Err(e) => return Err(e),
    };
    let mut changed = false;
    let lines: Vec<String> = content
        .split_inclusive('\n')
        .map(|line| {
            let key = line.trim_start().strip_prefix("next_card_id");
            if !changed && key.is_some_and(|rest| rest.trim_start().starts_with('=')) {
                changed = true;
                let ending = if line.ends_with("\r\n") {
                    "\r\n"
                } else if line.ends_with('\n') {
                    "\n"
                } else {
                    ""
                };
                format!("next_card_id = {next}{ending}")
            } else {
                line.to_string()
            }
        })
        .collect();
    if !changed {
        return Ok(());
    }
    write_atomic(&path, &lines.concat())
}

/// Raise `next_card_id` in `config.toml` to `at_least` if it is lower.
pub(crate) fn raise_next_card_id(kando_dir: &Path, at_least: u32) -> std::io::Result<()> {
    match next_card_id_on_disk(kando_dir) {
        Some(current) if current < at_least => set_next_card_id(kando_dir, at_least),
        _ => Ok(()),
    }
}

/// Move a card file to `to` and give the card the id `new_id`. Only the `id`
/// line of the frontmatter changes. Returns the card's title.
pub(crate) fn renumber_card_file(from: &Path, to: &Path, new_id: &str) -> std::io::Result<String> {
    let content = fs::read_to_string(from)?;
    let invalid = |reason: &str| {
        std::io::Error::new(
            std::io::ErrorKind::InvalidData,
            format!("{}: {reason}", from.display()),
        )
    };
    let (frontmatter, _) = parse_frontmatter(&content).ok_or_else(|| invalid("no frontmatter"))?;
    let title = parse_toml_lenient::<toml::Table>(&frontmatter)
        .ok()
        .and_then(|t| t.get("title").and_then(|v| v.as_str()).map(str::to_string))
        .unwrap_or_default();

    let mut changed = false;
    let mut fences = 0;
    let lines: Vec<String> = content
        .split_inclusive('\n')
        .map(|line| {
            if line.trim_end().trim_start_matches('\u{feff}') == "---" {
                fences += 1;
            }
            let key = line.strip_prefix("id");
            if !changed && fences == 1 && key.is_some_and(|rest| rest.trim_start().starts_with('=')) {
                changed = true;
                let ending = if line.ends_with("\r\n") { "\r\n" } else { "\n" };
                format!("id = {}{ending}", toml_string(new_id))
            } else {
                line.to_string()
            }
        })
        .collect();
    if !changed {
        return Err(invalid("no id line"));
    }
    if to.exists() {
        return Err(std::io::Error::new(
            std::io::ErrorKind::AlreadyExists,
            format!("{} already exists", to.display()),
        ));
    }
    write_atomic(to, &lines.concat())?;
    fs::remove_file(from)?;
    Ok(title)
}

/// True when `path` is the leftover file of a card that now lives in another
/// column, which is the only kind of file `save_board` may delete.
fn is_moved_card_leftover(
    path: &Path,
    col_slug: &str,
    card_columns: &std::collections::HashMap<&str, (&str, DateTime<Utc>)>,
) -> bool {
    let Ok(card) = load_card(path) else {
        return false;
    };
    if !file_stem_is(path, &card.id) {
        return false;
    }
    // A copy that is newer than the card in memory was written by someone
    // else after this board was loaded, so it is not ours to remove.
    matches!(
        card_columns.get(card.id.as_str()),
        Some((slug, updated)) if *slug != col_slug && card.updated <= *updated
    )
}

/// Save the full board back to the .kando directory.
///
/// WARNING: every card in `board` is written over what is on disk, so a stale
/// board still overwrites newer edits to the cards it knows about.
///
/// Files `board` does not know about are left alone: unparseable files, other
/// markdown and cards someone else added. The one exception is the old file
/// of a card that moved to another column (see `is_moved_card_leftover`). So
/// dropping a card from `board` does not delete it. Use [`trash_card`] for
/// that, and [`remove_column_dir`] to remove a whole column.
///
/// Cards are written first, then the leftovers of moved cards are removed and
/// `config.toml` is written last, so a failure part way through never leaves a
/// card with no file on disk.
pub fn save_board(kando_dir: &Path, board: &Board) -> Result<(), StorageError> {
    let columns_dir = kando_dir.join("columns");

    // Validate all slugs before doing any work or allocating.
    for col in &board.columns {
        validate_slug(&col.slug)?;
    }

    // Write card files (skip unchanged cards)
    for col in &board.columns {
        let col_dir = columns_dir.join(&col.slug);
        fs::create_dir_all(&col_dir)?;
        for card in &col.cards {
            let card_path = col_dir.join(format!("{}.md", card.id));
            let content = serialize_card(card);
            let needs_write = match fs::read_to_string(&card_path) {
                Ok(existing) => existing.replace("\r\n", "\n") != content,
                Err(_) => true,
            };
            if needs_write {
                write_atomic(&card_path, &content)?;
            }
        }
    }

    // Remove the old files of cards that moved to another column.
    let card_columns: std::collections::HashMap<&str, (&str, DateTime<Utc>)> = board
        .columns
        .iter()
        .flat_map(|col| col.cards.iter().map(move |c| (c.id.as_str(), (col.slug.as_str(), c.updated))))
        .collect();
    for col in &board.columns {
        let col_dir = columns_dir.join(&col.slug);
        let current: std::collections::HashSet<String> =
            col.cards.iter().map(|c| format!("{}.md", c.id)).collect();
        for path in sorted_md_files(&col_dir)? {
            let name = path.file_name().map(|n| n.to_string_lossy().to_string()).unwrap_or_default();
            if !current.contains(&name) && is_moved_card_leftover(&path, &col.slug, &card_columns) {
                fs::remove_file(&path)?;
            }
        }
    }

    // Build config
    let column_configs: Vec<ColumnConfig> = board
        .columns
        .iter()
        .map(|col| ColumnConfig {
            slug: col.slug.clone(),
            name: col.name.clone(),
            order: col.order,
            wip_limit: col.wip_limit,
            hidden: if col.hidden { Some(true) } else { None },
        })
        .collect();

    // Another process may have handed out ids since `board` was loaded.
    let next_card_id = next_card_id_on_disk(kando_dir)
        .map_or(board.next_card_id, |n| n.max(board.next_card_id));

    let config = BoardConfig {
        board: BoardSection {
            name: board.name.clone(),
            next_card_id,
            policies: board.policies.clone(),
            sync_branch: board.sync_branch.clone(),
            nerd_font: board.nerd_font,
            created_at: board.created_at.map(|dt| dt.format("%Y-%m-%dT%H:%M:%SZ").to_string()),
        },
        columns: column_configs,
    };
    let config_str = toml::to_string_pretty(&config)?;
    write_atomic(&kando_dir.join("config.toml"), &config_str)?;

    Ok(())
}

/// A cheap value that changes when the board on disk changes.
///
/// Hashes the modified time and length of `config.toml` and the name, modified
/// time and length of every `*.md` file in each directory under `columns/`. No
/// file contents are read. Entries that cannot be read are hashed as a fixed
/// marker, so a missing board still gives a stable value.
pub fn board_fingerprint(kando_dir: &Path) -> u64 {
    use std::hash::{Hash, Hasher};

    fn hash_meta(path: &Path, h: &mut impl Hasher) {
        match fs::metadata(path) {
            Ok(meta) => {
                meta.len().hash(h);
                meta.modified().ok().hash(h);
            }
            Err(_) => u8::MAX.hash(h),
        }
    }

    fn sorted_entries(dir: &Path) -> Option<Vec<PathBuf>> {
        let mut paths: Vec<PathBuf> = fs::read_dir(dir)
            .ok()?
            .filter_map(|e| e.ok().map(|e| e.path()))
            .collect();
        paths.sort();
        Some(paths)
    }

    let mut h = std::collections::hash_map::DefaultHasher::new();
    hash_meta(&kando_dir.join("config.toml"), &mut h);

    let Some(col_dirs) = sorted_entries(&kando_dir.join("columns")) else {
        u8::MAX.hash(&mut h);
        return h.finish();
    };
    for col_dir in col_dirs.iter().filter(|p| p.is_dir()) {
        col_dir.file_name().hash(&mut h);
        let Some(files) = sorted_entries(col_dir) else {
            u8::MAX.hash(&mut h);
            continue;
        };
        for file in files.iter().filter(|p| p.extension().and_then(|e| e.to_str()) == Some("md")) {
            file.file_name().hash(&mut h);
            hash_meta(file, &mut h);
        }
    }
    h.finish()
}

/// Remove a column's on-disk directory (.kando/columns/{slug}/).
///
/// Callers must call `save_board` **before** this function so the column config
/// is removed from config.toml and stale card files are written out first.
/// The slug is validated before any I/O is attempted.
pub fn remove_column_dir(kando_dir: &Path, slug: &str) -> Result<(), StorageError> {
    validate_slug(slug)?;
    let col_dir = kando_dir.join("columns").join(slug);
    if col_dir.exists() {
        fs::remove_dir_all(&col_dir)?;
    }
    Ok(())
}

/// Rename a column's on-disk directory from `old_slug` to `new_slug`.
///
/// Both slugs are validated before any I/O is attempted.
/// If the old directory does not exist the function is a no-op (idempotent).
pub fn rename_column_dir(kando_dir: &Path, old_slug: &str, new_slug: &str) -> Result<(), StorageError> {
    validate_slug(old_slug)?;
    validate_slug(new_slug)?;
    if old_slug == new_slug {
        return Ok(()); // same path, no-op
    }
    let old_dir = kando_dir.join("columns").join(old_slug);
    let new_dir = kando_dir.join("columns").join(new_slug);
    if new_dir.exists() {
        return Err(StorageError::Io(std::io::Error::new(
            std::io::ErrorKind::AlreadyExists,
            format!("column directory '{}' already exists", new_slug),
        )));
    }
    if old_dir.exists() {
        fs::rename(&old_dir, &new_dir)?;
    }
    Ok(())
}

/// Parse a card .md file with TOML frontmatter.
fn load_card(path: &Path) -> Result<Card, StorageError> {
    let content = fs::read_to_string(path)?;
    let (frontmatter, body) = parse_frontmatter(&content).ok_or_else(|| {
        StorageError::InvalidCard {
            path: path.to_path_buf(),
            reason: "missing or invalid TOML frontmatter".into(),
        }
    })?;

    let mut card: Card = parse_toml_lenient(&frontmatter).map_err(|e| StorageError::InvalidCard {
        path: path.to_path_buf(),
        reason: format!("invalid TOML: {e}"),
    })?;
    // Validate card ID is safe for use as a filename
    if card.id.is_empty()
        || !card.id.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'-' || b == b'_')
    {
        return Err(StorageError::InvalidCard {
            path: path.to_path_buf(),
            reason: format!("unsafe card id: {:?}", card.id),
        });
    }
    card.body = body;
    Ok(card)
}

/// Parse frontmatter TOML, retrying once with the escapes older versions
/// wrote rewritten into valid TOML. The next save writes the file back in the
/// correct form. If the retry fails too, the original error is returned.
fn parse_toml_lenient<T: serde::de::DeserializeOwned>(frontmatter: &str) -> Result<T, toml::de::Error> {
    match toml::from_str(frontmatter) {
        Ok(v) => Ok(v),
        Err(e) => match fix_legacy_escapes(frontmatter) {
            Some(fixed) => toml::from_str(&fixed).map_err(|_| e),
            None => Err(e),
        },
    }
}

/// Rewrite the Rust Debug escapes that older versions wrote into strings
/// (`\u{fe0f}` and `\0`) as TOML escapes. An escaped backslash is skipped as
/// a pair, so `\\u{41}` stays a literal backslash followed by `u{41}`.
/// Returns `None` when there was nothing to rewrite.
fn fix_legacy_escapes(s: &str) -> Option<String> {
    let mut out = String::with_capacity(s.len());
    let mut changed = false;
    let mut rest = s;
    while let Some(pos) = rest.find('\\') {
        out.push_str(&rest[..pos]);
        let after = &rest[pos + 1..];
        if let Some(tail) = after.strip_prefix('\\') {
            out.push_str("\\\\");
            rest = tail;
        } else if let Some(tail) = after.strip_prefix('0') {
            out.push_str("\\u0000");
            changed = true;
            rest = tail;
        } else if let Some((code, tail)) = legacy_unicode_escape(after) {
            if code <= 0xFFFF {
                out.push_str(&format!("\\u{code:04X}"));
            } else {
                out.push_str(&format!("\\U{code:08X}"));
            }
            changed = true;
            rest = tail;
        } else {
            out.push('\\');
            rest = after;
        }
    }
    out.push_str(rest);
    changed.then_some(out)
}

/// Parse `u{H..H}` (1 to 6 hex digits) at the start of `s`, returning the code
/// point and the text after the closing brace.
fn legacy_unicode_escape(s: &str) -> Option<(u32, &str)> {
    let inner = s.strip_prefix("u{")?;
    let end = inner.find('}')?;
    let hex = &inner[..end];
    if hex.is_empty() || hex.len() > 6 || !hex.bytes().all(|b| b.is_ascii_hexdigit()) {
        return None;
    }
    let code = u32::from_str_radix(hex, 16).ok()?;
    Some((code, &inner[end + 1..]))
}

/// Quote `s` as a TOML basic string. Quotes, backslashes and control
/// characters are escaped; everything else, including emoji, combining marks
/// and other invisible characters, is written as is. Rust's `{:?}` is not a
/// substitute: it writes `\u{fe0f}` style escapes that TOML rejects.
fn toml_string(s: &str) -> String {
    let mut out = String::with_capacity(s.len() + 2);
    out.push('"');
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\u{8}' => out.push_str("\\b"),
            '\t' => out.push_str("\\t"),
            '\n' => out.push_str("\\n"),
            '\u{c}' => out.push_str("\\f"),
            '\r' => out.push_str("\\r"),
            c if (c as u32) < 0x20 || c == '\u{7f}' => {
                out.push_str(&format!("\\u{:04X}", c as u32));
            }
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

fn toml_string_array(items: &[String]) -> String {
    let quoted: Vec<String> = items.iter().map(|s| toml_string(s)).collect();
    format!("[{}]", quoted.join(", "))
}

/// Serialize a card to the frontmatter + markdown body format.
///
/// The frontmatter is written by hand rather than through `toml::to_string` on
/// purpose. It keeps the field order fixed so real boards on disk get small,
/// readable diffs. When you add a field, append it here and leave the existing
/// ones where they are; a renamed field needs a serde alias on the read path so
/// older files still load.
fn serialize_card(card: &Card) -> String {
    // Build frontmatter by hand to keep the field order stable (see fn doc).
    let mut fm = String::new();
    fm.push_str(&format!("id = {}\n", toml_string(&card.id)));
    fm.push_str(&format!("title = {}\n", toml_string(&card.title)));
    fm.push_str(&format!(
        "created = \"{}\"\n",
        card.created.format("%Y-%m-%dT%H:%M:%SZ")
    ));
    fm.push_str(&format!(
        "updated = \"{}\"\n",
        card.updated.format("%Y-%m-%dT%H:%M:%SZ")
    ));
    fm.push_str(&format!("priority = {}\n", toml_string(card.priority.as_str())));
    fm.push_str(&format!("tags = {}\n", toml_string_array(&card.tags)));
    if !card.assignees.is_empty() {
        fm.push_str(&format!("assignees = {}\n", toml_string_array(&card.assignees)));
    }
    if let Some(reason) = &card.blocked {
        fm.push_str(&format!("blocked = {}\n", toml_string(reason)));
    }
    if let Some(due) = card.due {
        fm.push_str(&format!("due = \"{}\"\n", due.format("%Y-%m-%d")));
    }
    if let Some(started) = card.started {
        fm.push_str(&format!(
            "started = \"{}\"\n",
            started.format("%Y-%m-%dT%H:%M:%SZ")
        ));
    }
    if let Some(completed) = card.completed {
        fm.push_str(&format!(
            "completed = \"{}\"\n",
            completed.format("%Y-%m-%dT%H:%M:%SZ")
        ));
    }

    let mut out = String::new();
    out.push_str("---\n");
    out.push_str(&fm);
    out.push_str("---\n");
    if !card.body.is_empty() {
        out.push('\n');
        out.push_str(&card.body);
        if !card.body.ends_with('\n') {
            out.push('\n');
        }
    }
    out
}

/// Parse `---` delimited TOML frontmatter from a string.
/// Returns (frontmatter, body).
///
/// Normalizes `\r\n` to `\n` so files edited on Windows parse correctly, and
/// ignores a leading byte order mark, which some editors add.
///
/// Only leading blank lines and trailing whitespace are dropped from the body,
/// so a body that starts with an indented code block keeps its indent.
fn parse_frontmatter(content: &str) -> Option<(String, String)> {
    let content = content.replace("\r\n", "\n");
    let content = content.strip_prefix('\u{feff}').unwrap_or(&content);
    let content = content.trim_start();
    if !content.starts_with("---") {
        return None;
    }
    let after_first = &content[3..];
    let after_first = after_first.strip_prefix('\n').unwrap_or(after_first);
    let end = after_first.find("\n---")?;
    let frontmatter = after_first[..end].to_string();
    let rest = &after_first[end + 4..];
    let body = rest.strip_prefix('\n').unwrap_or(rest).trim_end();
    let mut start = 0;
    for line in body.split_inclusive('\n') {
        if !line.trim().is_empty() {
            break;
        }
        start += line.len();
    }
    Some((frontmatter, body[start..].to_string()))
}

// ── Serialization helpers for config/meta files ──

#[derive(Debug, Serialize, Deserialize)]
pub struct BoardSection {
    pub name: String,
    pub next_card_id: u32,
    #[serde(default)]
    pub policies: Policies,
    /// Git branch to sync with. None = no sync.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub sync_branch: Option<String>,
    /// Use Nerd Font glyphs instead of ASCII icons. Written when it is off
    /// as well, so the switch can be seen in the file.
    #[serde(default)]
    pub nerd_font: bool,
    /// When the board was created (ISO-8601 string).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub created_at: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ColumnConfig {
    // `#[serde(default)]` allows forward-compatible parsing; the resulting
    // empty string is caught immediately by `validate_slug` in `load_board`,
    // so no silent bad state persists.
    #[serde(default)]
    pub slug: String,
    /// Legacy field: column names are always derived from the slug via
    /// [`slug_to_name`] at load time. Kept only for backwards-compatible
    /// deserialization of existing `config.toml` files; never written back
    /// to disk (`skip_serializing`).
    #[serde(default, skip_serializing)]
    #[allow(dead_code)]
    pub name: String,
    pub order: u32,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub wip_limit: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub hidden: Option<bool>,
}

// ── Trash (soft-delete) ──

/// A single entry in `.kando/trash/_meta.toml`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TrashEntry {
    pub id: String,
    pub deleted: String, // ISO-8601 string, quoted for serde/toml compat
    pub from_column: String,
    pub title: String,
}

#[derive(Debug, Default, Serialize, Deserialize)]
struct TrashMeta {
    #[serde(default)]
    entries: Vec<TrashEntry>,
}

/// Path to the trash directory.
fn trash_dir(kando_dir: &Path) -> PathBuf {
    kando_dir.join("trash")
}

/// Path to the trash metadata file.
fn trash_meta_path(kando_dir: &Path) -> PathBuf {
    trash_dir(kando_dir).join("_meta.toml")
}

/// Move a card file to `trash/` and record metadata.
/// Returns the `TrashEntry` (for undo tracking).
pub fn trash_card(
    kando_dir: &Path,
    col_slug: &str,
    card_id: &str,
    card_title: &str,
) -> Result<TrashEntry, StorageError> {
    let src = kando_dir
        .join("columns")
        .join(col_slug)
        .join(format!("{card_id}.md"));
    // Read the metadata before moving anything, so a corrupt file stops the
    // delete instead of being overwritten.
    let mut meta = load_trash_meta_for_write(kando_dir)?;

    let dst_dir = trash_dir(kando_dir);
    fs::create_dir_all(&dst_dir)?;
    let dst = dst_dir.join(format!("{card_id}.md"));

    // Move file (rename if same filesystem, else copy+delete)
    if fs::rename(&src, &dst).is_err() {
        fs::copy(&src, &dst)?;
        fs::remove_file(&src)?;
    }

    let entry = TrashEntry {
        id: card_id.to_string(),
        deleted: Utc::now().format("%Y-%m-%dT%H:%M:%SZ").to_string(),
        from_column: col_slug.to_string(),
        title: card_title.to_string(),
    };

    // Append entry to _meta.toml
    meta.entries.push(entry.clone());
    save_trash_meta(kando_dir, &meta)?;

    Ok(entry)
}

/// True when some column holds a card file named after `card_id`.
fn id_is_on_the_board(kando_dir: &Path, card_id: &str) -> Result<bool, StorageError> {
    let columns = kando_dir.join("columns");
    if !columns.is_dir() {
        return Ok(false);
    }
    for entry in fs::read_dir(columns)? {
        if entry?.path().join(format!("{card_id}.md")).is_file() {
            return Ok(true);
        }
    }
    Ok(false)
}

/// Restore a card from `trash/` back to a column directory and remove its
/// entry from `_meta.toml`. Returns the id the card has on the board.
///
/// That is its old id unless a card on the board has taken it in the
/// meantime. Then the restored card gets the next free id, because two
/// cards with one id would hide one of them.
pub fn restore_card(
    kando_dir: &Path,
    card_id: &str,
    target_col_slug: &str,
) -> Result<String, StorageError> {
    let src = trash_dir(kando_dir).join(format!("{card_id}.md"));
    let dst_dir = kando_dir.join("columns").join(target_col_slug);
    let mut meta = load_trash_meta_for_write(kando_dir)?;

    let restored_id = if id_is_on_the_board(kando_dir, card_id)? {
        let next = load_board_report(kando_dir)?.0.next_card_id;
        let new_id = next.to_string();
        fs::create_dir_all(&dst_dir)?;
        let title = renumber_card_file(&src, &dst_dir.join(format!("{new_id}.md")), &new_id)?;
        raise_next_card_id(kando_dir, next.saturating_add(1))?;
        log_activity(kando_dir, "renumber", &new_id, &title, &[("from", card_id)]);
        new_id
    } else {
        fs::create_dir_all(&dst_dir)?;
        let dst = dst_dir.join(format!("{card_id}.md"));
        if fs::rename(&src, &dst).is_err() {
            fs::copy(&src, &dst)?;
            fs::remove_file(&src)?;
        }
        card_id.to_string()
    };

    // Remove from _meta.toml
    meta.entries.retain(|e| e.id != card_id);
    save_trash_meta(kando_dir, &meta)?;

    Ok(restored_id)
}

/// Load all trash entries from `_meta.toml`.
pub fn load_trash(kando_dir: &Path) -> Vec<TrashEntry> {
    load_trash_meta(kando_dir).entries
}

/// Purge trash entries older than `max_age_days`. Returns IDs of purged cards.
pub fn purge_trash(kando_dir: &Path, max_age_days: u32) -> Result<Vec<String>, StorageError> {
    if max_age_days == 0 {
        return Ok(Vec::new());
    }

    let mut meta = load_trash_meta_for_write(kando_dir)?;
    let now = Utc::now();
    let mut purged = Vec::new();
    let tdir = trash_dir(kando_dir);

    meta.entries.retain(|entry| {
        let keep = match entry.deleted.parse::<DateTime<Utc>>() {
            Ok(deleted) => (now - deleted).num_days() < i64::from(max_age_days),
            Err(_) => true, // keep entries with unparseable dates
        };
        if !keep {
            let card_file = tdir.join(format!("{}.md", entry.id));
            let _ = fs::remove_file(card_file);
            purged.push(entry.id.clone());
        }
        keep
    });

    if !purged.is_empty() {
        save_trash_meta(kando_dir, &meta)?;
    }

    Ok(purged)
}

/// Internal: load trash metadata, returning empty on missing/corrupt file.
fn load_trash_meta(kando_dir: &Path) -> TrashMeta {
    let path = trash_meta_path(kando_dir);
    match fs::read_to_string(&path) {
        Ok(content) => toml::from_str(&content).unwrap_or_default(),
        Err(_) => TrashMeta::default(),
    }
}

/// Internal: load trash metadata before changing it. A missing file is an
/// empty list, but a file that does not parse is an error, because writing an
/// empty list back would orphan every card already in the trash.
fn load_trash_meta_for_write(kando_dir: &Path) -> Result<TrashMeta, StorageError> {
    let path = trash_meta_path(kando_dir);
    match fs::read_to_string(&path) {
        Ok(content) => toml::from_str(&content).map_err(|e| StorageError::InvalidTrashMeta {
            path,
            reason: e.to_string(),
        }),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(TrashMeta::default()),
        Err(e) => Err(e.into()),
    }
}

/// Give the trash entry for card `old_id` the id `new_id`. The card file
/// itself is moved by `renumber_card_file`.
pub(crate) fn renumber_trash_entry(kando_dir: &Path, old_id: &str, new_id: &str) -> Result<(), StorageError> {
    let mut meta = load_trash_meta_for_write(kando_dir)?;
    let mut changed = false;
    for entry in meta.entries.iter_mut().filter(|e| e.id == old_id) {
        entry.id = new_id.to_string();
        changed = true;
    }
    if changed {
        save_trash_meta(kando_dir, &meta)?;
    }
    Ok(())
}

/// Internal: write trash metadata to disk.
fn save_trash_meta(kando_dir: &Path, meta: &TrashMeta) -> Result<(), StorageError> {
    let dir = trash_dir(kando_dir);
    fs::create_dir_all(&dir)?;
    let content = toml::to_string_pretty(meta)?;
    write_atomic(&trash_meta_path(kando_dir), &content)?;
    Ok(())
}

// ---------------------------------------------------------------------------
// Activity log (.kando/activity.log: committed, append-only JSONL)
// ---------------------------------------------------------------------------

/// Escape a string as a JSON-encoded string value (including surrounding quotes).
///
/// ASCII control characters (U+0000–U+001F) are written as `\uXXXX`.
/// All other characters, including non-ASCII Unicode, are written as raw UTF-8,
/// which is valid JSON per RFC 8259 §8.1.  Surrogate-pair encoding for code
/// points above U+FFFF is intentionally not performed; standard JSON parsers
/// handle raw UTF-8 correctly.
fn json_escape(s: &str) -> String {
    let mut out = String::with_capacity(s.len() + 2);
    out.push('"');
    for c in s.chars() {
        match c {
            '"'  => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if (c as u32) < 0x20 => {
                out.push_str(&format!("\\u{:04x}", c as u32));
            }
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

/// Append a single JSONL event to `.kando/activity.log`.
///
/// The common fields are `ts`, `action`, `id`, and `title`.  `extras` is a
/// slice of `(key, value)` pairs that are appended after them.  The write is
/// best-effort: any I/O error is silently discarded so a log failure never
/// interrupts normal board operations.
pub fn append_activity(
    kando_dir: &Path,
    action: &str,
    card_id: &str,
    card_title: &str,
    extras: &[(&str, &str)],
) {
    let _ = try_append_activity(kando_dir, action, card_id, card_title, extras);
    super::hooks::fire_hook(kando_dir, action, card_id, card_title, extras);
}

/// Add a line to the activity log without running a hook for it.
pub(crate) fn log_activity(
    kando_dir: &Path,
    action: &str,
    card_id: &str,
    card_title: &str,
    extras: &[(&str, &str)],
) {
    let _ = try_append_activity(kando_dir, action, card_id, card_title, extras);
}

fn try_append_activity(
    kando_dir: &Path,
    action: &str,
    card_id: &str,
    card_title: &str,
    extras: &[(&str, &str)],
) -> std::io::Result<()> {
    use std::io::Write;
    let ts = chrono::Utc::now().format("%Y-%m-%dT%H:%M:%SZ").to_string();
    let mut line = format!(
        "{{\"ts\":{},\"action\":{},\"id\":{},\"title\":{}",
        json_escape(&ts),
        json_escape(action),
        json_escape(card_id),
        json_escape(card_title),
    );
    for (k, v) in extras {
        line.push(',');
        line.push_str(&json_escape(k));
        line.push(':');
        line.push_str(&json_escape(v));
    }
    line.push('}');

    let path = kando_dir.join("activity.log");
    let mut file = std::fs::OpenOptions::new()
        .append(true)
        .create(true)
        .open(&path)?;
    writeln!(file, "{line}")?;
    Ok(())
}

// ---------------------------------------------------------------------------
// Local config (.kando/local.toml: gitignored, per-user preferences)
// ---------------------------------------------------------------------------

/// Load per-user local preferences from `.kando/local.toml`.
/// Returns `Ok(default)` if the file is absent; surfaces a `StorageError`
/// if the file exists but cannot be parsed, so callers can warn the user.
pub fn load_local_config(kando_dir: &Path) -> Result<crate::config::LocalConfig, StorageError> {
    let path = kando_dir.join("local.toml");
    if !path.exists() {
        return Ok(crate::config::LocalConfig::default());
    }
    let content = fs::read_to_string(&path)?;
    Ok(toml::from_str(&content)?)
}

/// Persist per-user local preferences to `.kando/local.toml`.
/// A best-effort attempt is made to add `local.toml` to `.kando/.gitignore`;
/// gitignore failures are intentionally ignored so they never block the save.
pub fn save_local_config(kando_dir: &Path, config: &crate::config::LocalConfig) -> Result<(), StorageError> {
    let content = toml::to_string_pretty(config)?;
    write_atomic(&kando_dir.join("local.toml"), &content)?;
    let _ = ensure_gitignore_entry(kando_dir, "local.toml"); // best-effort
    Ok(())
}

/// Add `entry` to `.kando/.gitignore` on a line of its own, unless it is
/// already there.
/// Opens the file once with read+write access to avoid a TOCTOU window.
pub(crate) fn ensure_gitignore_entry(kando_dir: &Path, entry: &str) -> Result<(), StorageError> {
    use std::io::{Read, Seek, Write};
    let path = kando_dir.join(".gitignore");
    let mut file = std::fs::OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(&path)?;
    let mut content = String::new();
    file.read_to_string(&mut content)?;
    if content.lines().any(|l| l.trim() == entry) {
        return Ok(());
    }
    file.seek(std::io::SeekFrom::End(0))?;
    if !content.is_empty() && !content.ends_with('\n') {
        file.write_all(b"\n")?;
    }
    writeln!(file, "{entry}")?;
    Ok(())
}

// ---------------------------------------------------------------------------
// Template storage
// ---------------------------------------------------------------------------

/// Load all templates from `.kando/templates/`, sorted by slug.
/// Returns `(slug, Template)` pairs. Skips invalid files with a warning.
pub fn load_templates(kando_dir: &Path) -> Vec<(String, Template)> {
    let templates_dir = kando_dir.join("templates");
    if !templates_dir.is_dir() {
        return Vec::new();
    }
    let mut entries: Vec<(String, Template)> = Vec::new();
    let Ok(read_dir) = fs::read_dir(&templates_dir) else {
        return Vec::new();
    };
    for entry in read_dir {
        let Ok(entry) = entry else { continue };
        let path = entry.path();
        if path.extension().and_then(|e| e.to_str()) != Some("md") {
            continue;
        }
        let slug = path.file_stem()
            .and_then(|s| s.to_str())
            .unwrap_or("")
            .to_string();
        if slug.is_empty() {
            continue;
        }
        match load_template(&path) {
            Ok(tmpl) => entries.push((slug, tmpl)),
            Err(e) => {
                eprintln!("Warning: skipping invalid template {}: {e}", path.display());
            }
        }
    }
    entries.sort_by(|a, b| a.0.cmp(&b.0));
    entries
}

/// Load a single template from a `.md` file with TOML frontmatter.
pub fn load_template(path: &Path) -> Result<Template, StorageError> {
    let content = fs::read_to_string(path)?;
    let (frontmatter, body) = parse_frontmatter(&content).ok_or_else(|| {
        StorageError::InvalidCard {
            path: path.to_path_buf(),
            reason: "missing or invalid TOML frontmatter".into(),
        }
    })?;
    let mut tmpl: Template = parse_toml_lenient(&frontmatter).map_err(|e| StorageError::InvalidCard {
        path: path.to_path_buf(),
        reason: format!("invalid TOML: {e}"),
    })?;
    tmpl.body = body;
    Ok(tmpl)
}

/// Serialize a template to the frontmatter + markdown body format.
pub fn serialize_template(tmpl: &Template) -> String {
    let mut fm = String::new();
    fm.push_str(&format!("priority = {}\n", toml_string(tmpl.priority.as_str())));
    fm.push_str(&format!("tags = {}\n", toml_string_array(&tmpl.tags)));
    fm.push_str(&format!("assignees = {}\n", toml_string_array(&tmpl.assignees)));
    if let Some(reason) = &tmpl.blocked {
        fm.push_str(&format!("blocked = {}\n", toml_string(reason)));
    }
    if let Some(offset) = tmpl.due_offset_days {
        fm.push_str(&format!("due_offset_days = {offset}\n"));
    }

    let mut out = String::new();
    out.push_str("---\n");
    out.push_str(&fm);
    out.push_str("---\n");
    if !tmpl.body.is_empty() {
        out.push('\n');
        out.push_str(&tmpl.body);
        if !tmpl.body.ends_with('\n') {
            out.push('\n');
        }
    }
    out
}

/// Save a template to `.kando/templates/<slug>.md`. Creates the directory if needed.
pub fn save_template(kando_dir: &Path, slug: &str, tmpl: &Template) -> Result<PathBuf, StorageError> {
    validate_slug(slug)?;
    let templates_dir = kando_dir.join("templates");
    fs::create_dir_all(&templates_dir)?;
    let path = templates_dir.join(format!("{slug}.md"));
    let content = serialize_template(tmpl);
    write_atomic(&path, &content)?;
    Ok(path)
}

/// Delete a template file.
pub fn delete_template(kando_dir: &Path, slug: &str) -> Result<(), StorageError> {
    validate_slug(slug)?;
    let path = kando_dir.join("templates").join(format!("{slug}.md"));
    if path.exists() {
        fs::remove_file(&path)?;
    }
    Ok(())
}

/// Rename a template from `old_slug` to `new_slug`.
///
/// Both slugs are validated. If the new slug already exists on disk the
/// operation is rejected. The old file is only removed after the new one
/// has been written successfully.
pub fn rename_template(kando_dir: &Path, old_slug: &str, new_slug: &str) -> Result<(), StorageError> {
    validate_slug(old_slug)?;
    validate_slug(new_slug)?;
    if old_slug == new_slug {
        return Ok(());
    }
    let templates_dir = kando_dir.join("templates");
    let old_path = templates_dir.join(format!("{old_slug}.md"));
    let new_path = templates_dir.join(format!("{new_slug}.md"));
    if new_path.exists() {
        return Err(StorageError::Io(std::io::Error::new(
            std::io::ErrorKind::AlreadyExists,
            format!("template '{new_slug}' already exists"),
        )));
    }
    let tmpl = load_template(&old_path)?;
    let content = serialize_template(&tmpl);
    write_atomic(&new_path, &content)?;
    if let Err(e) = fs::remove_file(&old_path) {
        // Clean up the new file to avoid duplicates.
        let _ = fs::remove_file(&new_path);
        return Err(e.into());
    }
    Ok(())
}

/// Find a template by slug (exact) or derived name (case-insensitive).
pub fn find_template(kando_dir: &Path, name_or_slug: &str) -> Option<(String, Template)> {
    use crate::board::slug_to_name;
    let templates = load_templates(kando_dir);
    // Exact slug match first
    if let Some(entry) = templates.iter().find(|(slug, _)| slug == name_or_slug) {
        return Some(entry.clone());
    }
    // Case-insensitive derived-name match
    let lower = name_or_slug.to_lowercase();
    templates.into_iter().find(|(slug, _)| slug_to_name(slug).to_lowercase() == lower)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::board::Priority;
    use std::fs;

    #[test]
    fn test_parse_frontmatter() {
        let content = "---\nid = \"001\"\ntitle = \"Test\"\n---\n\nBody text here.\n";
        let (fm, body) = parse_frontmatter(content).unwrap();
        assert!(fm.contains("id = \"001\""));
        assert_eq!(body, "Body text here.");
    }

    #[test]
    fn test_parse_frontmatter_crlf() {
        let content = "---\r\nid = \"001\"\r\ntitle = \"Test\"\r\n---\r\n\r\nBody text here.\r\n";
        let (fm, body) = parse_frontmatter(content).unwrap();
        assert!(fm.contains("id = \"001\""));
        assert_eq!(body, "Body text here.");
    }

    #[test]
    fn test_parse_frontmatter_no_body() {
        let content = "---\nid = \"001\"\ntitle = \"Test\"\n---\n";
        let (fm, body) = parse_frontmatter(content).unwrap();
        assert!(fm.contains("id = \"001\""));
        assert!(body.is_empty());
    }

    #[test]
    fn test_card_roundtrip() {
        let mut card = Card::new("042".into(), "Test roundtrip".into());
        card.tags = vec!["bug".into(), "ui".into()];
        card.priority = Priority::High;
        card.body = "Some description here.".into();

        let serialized = serialize_card(&card);
        let (fm, body) = parse_frontmatter(&serialized).unwrap();
        let deserialized: Card = toml::from_str(&fm).unwrap();

        assert_eq!(deserialized.id, "042");
        assert_eq!(deserialized.title, "Test roundtrip");
        assert_eq!(deserialized.priority, Priority::High);
        assert_eq!(deserialized.tags, vec!["bug", "ui"]);
        assert_eq!(body, "Some description here.");
    }

    #[test]
    fn test_init_and_load_board() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test Project", None).unwrap();

        let kando_dir = dir.path().join(".kando");
        assert!(kando_dir.exists());
        assert!(kando_dir.join("config.toml").exists());
        assert!(kando_dir.join("columns/backlog").is_dir());
        assert!(kando_dir.join("columns/in-progress").is_dir());
        assert!(kando_dir.join("columns/done").is_dir());
        assert!(kando_dir.join("columns/archive").is_dir());

        let board = load_board(&kando_dir).unwrap();
        assert_eq!(board.name, "Test Project");
        assert_eq!(board.columns.len(), 4);
        assert_eq!(board.columns[0].slug, "backlog");
        assert_eq!(board.columns[1].slug, "in-progress");
        assert_eq!(board.columns[1].wip_limit, Some(3));
        assert!(board.columns[3].hidden);
    }

    #[test]
    fn test_save_and_load_with_cards() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        let mut board = load_board(&kando_dir).unwrap();
        let id = board.next_card_id();
        let mut card = Card::new(id, "Test card".into());
        card.tags = vec!["test".into()];
        board.columns[0].cards.push(card);

        save_board(&kando_dir, &board).unwrap();

        let reloaded = load_board(&kando_dir).unwrap();
        assert_eq!(reloaded.columns[0].cards.len(), 1);
        assert_eq!(reloaded.columns[0].cards[0].title, "Test card");
        assert_eq!(reloaded.columns[0].cards[0].tags, vec!["test"]);
        assert_eq!(
            reloaded.columns[0].cards[0].body,
            "<!-- add body content here -->"
        );
        assert_eq!(reloaded.next_card_id, 2);
    }

    #[test]
    fn test_find_kando_dir() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();

        // Create a nested directory
        let nested = dir.path().join("src/deep/nested");
        fs::create_dir_all(&nested).unwrap();

        let found = find_kando_dir(&nested).unwrap();
        assert_eq!(found, dir.path().join(".kando"));
    }

    /// A cache folder laid out the way kando's is: `<cache>/.kando/<hash>`.
    fn cache_with_a_shadow(parent: &Path) -> (PathBuf, PathBuf) {
        let cache_root = parent.join("cache").join(".kando");
        let shadow = cache_root.join("0123456789abcdef");
        fs::create_dir_all(&shadow).unwrap();
        (cache_root, shadow)
    }

    #[test]
    fn the_cache_folder_is_not_taken_for_a_board() {
        let dir = tempfile::tempdir().unwrap();
        let (cache_root, _) = cache_with_a_shadow(dir.path());
        let project = dir.path().join("cache/project/src");
        fs::create_dir_all(&project).unwrap();

        let found = find_kando_dir_outside(&project, &[cache_root]);
        assert!(matches!(found, Err(StorageError::NotFound(_))), "found {found:?}");
    }

    #[test]
    fn the_cache_folder_is_skipped_when_reached_by_another_path() {
        // The cache root is canonical here and the project path is not. They
        // differ on macOS, where /var is a symlink, and on Windows, where the
        // canonical path starts with \\?\. On Linux they are usually the same.
        let dir = tempfile::tempdir().unwrap();
        let real = fs::canonicalize(dir.path()).unwrap();
        let (cache_root, _) = cache_with_a_shadow(&real);
        let project = dir.path().join("cache/project");
        fs::create_dir_all(&project).unwrap();

        let found = find_kando_dir_outside(&project, &[cache_root]);
        assert!(matches!(found, Err(StorageError::NotFound(_))), "found {found:?}");
    }

    #[test]
    fn the_default_cache_folder_is_skipped_when_another_one_is_in_use() {
        let dir = tempfile::tempdir().unwrap();
        let (default_root, _) = cache_with_a_shadow(dir.path());
        let chosen = dir.path().join("chosen");
        fs::create_dir_all(&chosen).unwrap();
        let project = dir.path().join("cache/project");
        fs::create_dir_all(&project).unwrap();

        let found = find_kando_dir_outside(&project, &[chosen, default_root]);
        assert!(matches!(found, Err(StorageError::NotFound(_))), "found {found:?}");
    }

    #[test]
    fn a_board_above_the_cache_folder_is_still_found() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let (cache_root, _) = cache_with_a_shadow(dir.path());
        let project = dir.path().join("cache/project");
        fs::create_dir_all(&project).unwrap();

        let found = find_kando_dir_outside(&project, &[cache_root]).unwrap();
        assert_eq!(found, dir.path().join(".kando"));
    }

    #[test]
    fn a_board_inside_a_shadow_clone_is_still_found() {
        let dir = tempfile::tempdir().unwrap();
        let (cache_root, shadow) = cache_with_a_shadow(dir.path());
        init_board(&shadow, "Test", None).unwrap();
        let nested = shadow.join("src");
        fs::create_dir_all(&nested).unwrap();

        let found = find_kando_dir_outside(&nested, &[cache_root]).unwrap();
        assert_eq!(found, shadow.join(".kando"));
    }

    // -----------------------------------------------------------------------
    // Trash (soft-delete) tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_trash_card_moves_file_and_records_meta() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        // Create a card on disk
        let mut board = load_board(&kando_dir).unwrap();
        let id = board.next_card_id();
        board.columns[0].cards.push(Card::new(id.clone(), "Trash me".into()));
        save_board(&kando_dir, &board).unwrap();

        let col_slug = &board.columns[0].slug;
        let src = kando_dir.join("columns").join(col_slug).join(format!("{id}.md"));
        assert!(src.exists());

        // Trash it
        let entry = trash_card(&kando_dir, col_slug, &id, "Trash me").unwrap();
        assert_eq!(entry.id, id);
        assert_eq!(entry.from_column, col_slug.as_str());
        assert_eq!(entry.title, "Trash me");

        // Source gone, trash file present
        assert!(!src.exists());
        let trash_file = kando_dir.join("trash").join(format!("{id}.md"));
        assert!(trash_file.exists());

        // Meta records the entry
        let entries = load_trash(&kando_dir);
        assert_eq!(entries.len(), 1);
        assert_eq!(entries[0].id, id);
    }

    #[test]
    fn test_restore_card_moves_file_back() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        let mut board = load_board(&kando_dir).unwrap();
        let id = board.next_card_id();
        board.columns[0].cards.push(Card::new(id.clone(), "Restore me".into()));
        save_board(&kando_dir, &board).unwrap();

        let col_slug = board.columns[0].slug.clone();
        trash_card(&kando_dir, &col_slug, &id, "Restore me").unwrap();

        // Restore to same column
        restore_card(&kando_dir, &id, &col_slug).unwrap();

        // File is back in the column directory
        let restored = kando_dir.join("columns").join(&col_slug).join(format!("{id}.md"));
        assert!(restored.exists());

        // Trash file gone, meta cleared
        let trash_file = kando_dir.join("trash").join(format!("{id}.md"));
        assert!(!trash_file.exists());
        assert!(load_trash(&kando_dir).is_empty());
    }

    #[test]
    fn test_restore_card_to_different_column() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        let mut board = load_board(&kando_dir).unwrap();
        let id = board.next_card_id();
        board.columns[0].cards.push(Card::new(id.clone(), "Move me".into()));
        save_board(&kando_dir, &board).unwrap();

        let from_slug = board.columns[0].slug.clone();
        let to_slug = board.columns[1].slug.clone();
        trash_card(&kando_dir, &from_slug, &id, "Move me").unwrap();

        // Restore to a different column
        restore_card(&kando_dir, &id, &to_slug).unwrap();

        let restored = kando_dir.join("columns").join(&to_slug).join(format!("{id}.md"));
        assert!(restored.exists());
        let old_loc = kando_dir.join("columns").join(&from_slug).join(format!("{id}.md"));
        assert!(!old_loc.exists());
    }

    #[test]
    fn test_purge_trash_removes_old_entries() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        let mut board = load_board(&kando_dir).unwrap();
        let id = board.next_card_id();
        board.columns[0].cards.push(Card::new(id.clone(), "Old card".into()));
        save_board(&kando_dir, &board).unwrap();

        let col_slug = board.columns[0].slug.clone();
        trash_card(&kando_dir, &col_slug, &id, "Old card").unwrap();

        // Manually backdate the entry to 60 days ago
        let mut meta = load_trash_meta(&kando_dir);
        let old_date = (Utc::now() - chrono::TimeDelta::days(60))
            .format("%Y-%m-%dT%H:%M:%SZ")
            .to_string();
        meta.entries[0].deleted = old_date;
        save_trash_meta(&kando_dir, &meta).unwrap();

        // Purge with 30-day limit
        let purged = purge_trash(&kando_dir, 30).unwrap();
        assert_eq!(purged, vec![id.clone()]);

        // File removed, meta empty
        let trash_file = kando_dir.join("trash").join(format!("{id}.md"));
        assert!(!trash_file.exists());
        assert!(load_trash(&kando_dir).is_empty());
    }

    #[test]
    fn test_purge_trash_keeps_recent_entries() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        let mut board = load_board(&kando_dir).unwrap();
        let id = board.next_card_id();
        board.columns[0].cards.push(Card::new(id.clone(), "Recent".into()));
        save_board(&kando_dir, &board).unwrap();

        let col_slug = board.columns[0].slug.clone();
        trash_card(&kando_dir, &col_slug, &id, "Recent").unwrap();

        // Purge with 30 days; card was just trashed, so it should survive
        let purged = purge_trash(&kando_dir, 30).unwrap();
        assert!(purged.is_empty());

        // Entry still present
        assert_eq!(load_trash(&kando_dir).len(), 1);
    }

    #[test]
    fn test_purge_trash_zero_days_is_disabled() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        let mut board = load_board(&kando_dir).unwrap();
        let id = board.next_card_id();
        board.columns[0].cards.push(Card::new(id.clone(), "Safe".into()));
        save_board(&kando_dir, &board).unwrap();

        let col_slug = board.columns[0].slug.clone();
        trash_card(&kando_dir, &col_slug, &id, "Safe").unwrap();

        // Backdate to 100 days ago
        let mut meta = load_trash_meta(&kando_dir);
        let old_date = (Utc::now() - chrono::TimeDelta::days(100))
            .format("%Y-%m-%dT%H:%M:%SZ")
            .to_string();
        meta.entries[0].deleted = old_date;
        save_trash_meta(&kando_dir, &meta).unwrap();

        // max_age_days == 0 means never purge
        let purged = purge_trash(&kando_dir, 0).unwrap();
        assert!(purged.is_empty());
        assert_eq!(load_trash(&kando_dir).len(), 1);
    }

    #[test]
    fn test_load_trash_empty_when_no_trash_dir() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        // No trash directory exists yet
        assert!(load_trash(&kando_dir).is_empty());
    }

    #[test]
    fn test_trash_card_missing_source_file() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        // Try to trash a card that doesn't exist on disk
        let result = trash_card(&kando_dir, "backlog", "nonexistent", "Ghost");
        assert!(result.is_err());
    }

    #[test]
    fn test_restore_card_missing_trash_file() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        // Create trash dir and _meta.toml with an entry but no actual file
        let trash = kando_dir.join("trash");
        fs::create_dir_all(&trash).unwrap();
        let meta = TrashMeta {
            entries: vec![TrashEntry {
                id: "orphan".into(),
                deleted: "2025-01-01T00:00:00Z".into(),
                from_column: "backlog".into(),
                title: "Orphan".into(),
            }],
        };
        save_trash_meta(&kando_dir, &meta).unwrap();

        // Restore should fail because the .md file is missing
        let result = restore_card(&kando_dir, "orphan", "backlog");
        assert!(result.is_err());
    }

    #[test]
    fn test_board_created_at_set_on_init() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        let board = load_board(&kando_dir).unwrap();
        assert!(board.created_at.is_some(), "init_board should set created_at");
        // Should be recent (within last 5 seconds)
        let age = (Utc::now() - board.created_at.unwrap()).num_seconds();
        assert!(age < 5, "created_at should be recent, but was {age}s ago");
    }

    #[test]
    fn test_board_created_at_roundtrip() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        let board = load_board(&kando_dir).unwrap();
        let original_created_at = board.created_at.unwrap();

        // Save and reload, expecting created_at to be preserved
        save_board(&kando_dir, &board).unwrap();
        let reloaded = load_board(&kando_dir).unwrap();
        assert!(reloaded.created_at.is_some());
        let delta = (reloaded.created_at.unwrap() - original_created_at).num_seconds().abs();
        assert!(delta <= 1, "created_at should roundtrip within 1 second, delta was {delta}s");
    }

    #[test]
    fn test_board_created_at_none_for_legacy_config() {
        // Simulate a legacy config.toml without created_at
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        // Read config, remove created_at, write back
        let config_path = kando_dir.join("config.toml");
        let config_str = fs::read_to_string(&config_path).unwrap();
        let cleaned: String = config_str.lines()
            .filter(|line| !line.starts_with("created_at"))
            .collect::<Vec<_>>()
            .join("\n");
        fs::write(&config_path, cleaned).unwrap();

        let board = load_board(&kando_dir).unwrap();
        assert!(board.created_at.is_none(), "legacy board without created_at should load as None");
    }

    #[test]
    fn test_card_completed_roundtrip() {
        let mut card = Card::new("100".into(), "Completed card".into());
        let completed_time = Utc::now();
        card.completed = Some(completed_time);

        let serialized = serialize_card(&card);
        assert!(serialized.contains("completed = \""));

        let (fm, _body) = parse_frontmatter(&serialized).unwrap();
        let deserialized: Card = toml::from_str(&fm).unwrap();
        assert!(deserialized.completed.is_some());
        // Timestamps lose sub-second precision through serialization
        let delta = (deserialized.completed.unwrap() - completed_time).num_seconds().abs();
        assert!(delta <= 1, "completed timestamp should roundtrip within 1 second");
    }

    #[test]
    fn test_card_without_completed_deserializes_as_none() {
        let card = Card::new("101".into(), "Pending card".into());
        let serialized = serialize_card(&card);
        assert!(!serialized.contains("completed"));

        let (fm, _body) = parse_frontmatter(&serialized).unwrap();
        let deserialized: Card = toml::from_str(&fm).unwrap();
        assert!(deserialized.completed.is_none());
    }

    #[test]
    fn test_card_started_roundtrip() {
        let mut card = Card::new("102".into(), "Started card".into());
        let started_time = Utc::now();
        card.started = Some(started_time);

        let serialized = serialize_card(&card);
        assert!(serialized.contains("started = \""));

        let (fm, _body) = parse_frontmatter(&serialized).unwrap();
        let deserialized: Card = toml::from_str(&fm).unwrap();
        assert!(deserialized.started.is_some());
        let delta = (deserialized.started.unwrap() - started_time).num_seconds().abs();
        assert!(delta <= 1, "started timestamp should roundtrip within 1 second");
    }

    #[test]
    fn test_card_without_started_deserializes_as_none() {
        let card = Card::new("103".into(), "New card".into());
        let serialized = serialize_card(&card);
        assert!(!serialized.contains("started"));

        let (fm, _body) = parse_frontmatter(&serialized).unwrap();
        let deserialized: Card = toml::from_str(&fm).unwrap();
        assert!(deserialized.started.is_none());
    }

    #[test]
    fn test_purge_trash_keeps_entry_with_unparseable_date() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        // Create a trash entry with a garbage date
        let trash = kando_dir.join("trash");
        fs::create_dir_all(&trash).unwrap();
        fs::write(trash.join("bad.md"), "---\nid = \"bad\"\ntitle = \"Bad date\"\n---\n").unwrap();
        let meta = TrashMeta {
            entries: vec![TrashEntry {
                id: "bad".into(),
                deleted: "not-a-date".into(),
                from_column: "backlog".into(),
                title: "Bad date".into(),
            }],
        };
        save_trash_meta(&kando_dir, &meta).unwrap();

        // Purge should keep the entry (unparseable date ⇒ keep, not delete)
        let purged = purge_trash(&kando_dir, 1).unwrap();
        assert!(purged.is_empty());
        assert_eq!(load_trash(&kando_dir).len(), 1);
    }

    #[test]
    fn test_trash_two_cards_restore_one() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        let mut board = load_board(&kando_dir).unwrap();
        board.columns[0].cards.push(Card::new("001".into(), "First".into()));
        board.columns[0].cards.push(Card::new("002".into(), "Second".into()));
        save_board(&kando_dir, &board).unwrap();

        let col_slug = board.columns[0].slug.clone();
        trash_card(&kando_dir, &col_slug, "001", "First").unwrap();
        trash_card(&kando_dir, &col_slug, "002", "Second").unwrap();

        // Both in trash
        assert_eq!(load_trash(&kando_dir).len(), 2);

        // Restore only the first
        restore_card(&kando_dir, "001", &col_slug).unwrap();

        // First is back, second still in trash
        let entries = load_trash(&kando_dir);
        assert_eq!(entries.len(), 1);
        assert_eq!(entries[0].id, "002");

        let restored = kando_dir.join("columns").join(&col_slug).join("001.md");
        assert!(restored.exists());
        let still_trashed = kando_dir.join("trash/002.md");
        assert!(still_trashed.exists());
    }

    // ── validate_slug tests ──

    #[test]
    fn validate_slug_valid_simple() {
        assert!(validate_slug("backlog").is_ok());
    }

    #[test]
    fn validate_slug_valid_with_hyphens() {
        assert!(validate_slug("in-progress").is_ok());
    }

    #[test]
    fn validate_slug_valid_with_digits() {
        assert!(validate_slug("col1").is_ok());
        assert!(validate_slug("1col").is_ok());
    }

    #[test]
    fn validate_slug_empty_returns_err() {
        assert!(validate_slug("").is_err());
    }

    #[test]
    fn validate_slug_uppercase_returns_err() {
        assert!(validate_slug("MyColumn").is_err());
    }

    #[test]
    fn validate_slug_spaces_returns_err() {
        assert!(validate_slug("my column").is_err());
    }

    #[test]
    fn validate_slug_special_chars_returns_err() {
        assert!(validate_slug("col@name").is_err());
    }

    #[test]
    fn validate_slug_leading_hyphen_returns_err() {
        assert!(validate_slug("-col").is_err());
    }

    #[test]
    fn validate_slug_underscore_returns_err() {
        assert!(validate_slug("my_col").is_err());
    }

    #[test]
    fn validate_slug_unicode_letters_accepted() {
        assert!(validate_slug("kamelåså").is_ok());
        assert!(validate_slug("日本語").is_ok());
        assert!(validate_slug("hello-世界").is_ok());
    }

    #[test]
    fn validate_slug_unicode_uppercase_returns_err() {
        assert!(validate_slug("Kamelåså").is_err());
        assert!(validate_slug("ÅNGSTRÖM").is_err());
        assert!(validate_slug("naïVé").is_err());
    }

    // ── parse_frontmatter edge cases ──

    #[test]
    fn renumbering_a_card_without_an_id_line_leaves_its_body_alone() {
        let dir = tempfile::tempdir().unwrap();
        let from = dir.path().join("2.md");
        let content = "---\ntitle = \"No id\"\n---\n\nid = \"2\"\n";
        fs::write(&from, content).unwrap();

        let result = renumber_card_file(&from, &dir.path().join("3.md"), "3");

        assert!(result.is_err());
        assert_eq!(fs::read_to_string(&from).unwrap(), content);
        assert!(!dir.path().join("3.md").exists());
    }

    #[test]
    fn renumbering_a_card_does_not_overwrite_another_file() {
        let dir = tempfile::tempdir().unwrap();
        let from = dir.path().join("2.md");
        let to = dir.path().join("3.md");
        fs::write(&from, "---\nid = \"2\"\ntitle = \"Two\"\n---\n").unwrap();
        fs::write(&to, "taken").unwrap();

        assert!(renumber_card_file(&from, &to, "3").is_err());
        assert_eq!(fs::read_to_string(&to).unwrap(), "taken");
        assert!(from.exists());
    }

    #[test]
    fn renumbering_keeps_windows_line_endings() {
        let dir = tempfile::tempdir().unwrap();
        let from = dir.path().join("2.md");
        let to = dir.path().join("3.md");
        fs::write(&from, "---\r\nid = \"2\"\r\ntitle = \"Two\"\r\n---\r\n").unwrap();

        assert_eq!(renumber_card_file(&from, &to, "3").unwrap(), "Two");
        assert_eq!(
            fs::read_to_string(&to).unwrap(),
            "---\r\nid = \"3\"\r\ntitle = \"Two\"\r\n---\r\n"
        );
    }

    #[test]
    fn setting_the_next_card_id_changes_only_that_line() {
        let dir = tempfile::tempdir().unwrap();
        let config = "[board]\nname = \"B\"\n  next_card_id=4\r\nother = 1\n";
        fs::write(dir.path().join("config.toml"), config).unwrap();

        set_next_card_id(dir.path(), 9).unwrap();
        assert_eq!(
            fs::read_to_string(dir.path().join("config.toml")).unwrap(),
            "[board]\nname = \"B\"\nnext_card_id = 9\r\nother = 1\n"
        );
        // No file, no error and no new file.
        let empty = tempfile::tempdir().unwrap();
        set_next_card_id(empty.path(), 9).unwrap();
        assert!(!empty.path().join("config.toml").exists());
    }

    #[test]
    fn parse_frontmatter_empty_returns_none() {
        assert!(parse_frontmatter("").is_none());
    }

    #[test]
    fn parse_frontmatter_no_closing_delimiter() {
        assert!(parse_frontmatter("---\nid = \"1\"\ntitle = \"X\"\n").is_none());
    }

    #[test]
    fn parse_frontmatter_only_delimiters_returns_none() {
        // "---\n---\n" has no content between delimiters; parse requires "\n---" which
        // needs at least one line of frontmatter content.
        assert!(parse_frontmatter("---\n---\n").is_none());
    }

    #[test]
    fn parse_frontmatter_minimal_content() {
        let result = parse_frontmatter("---\nkey = \"val\"\n---\n");
        assert!(result.is_some());
        let (fm, body) = result.unwrap();
        assert!(fm.contains("key"));
        assert!(body.is_empty());
    }

    #[test]
    fn parse_frontmatter_no_opening_delimiter() {
        assert!(parse_frontmatter("id = \"1\"\n---\n").is_none());
    }

    // ── serialize_card edge cases ──

    #[test]
    fn serialize_card_blocked_roundtrip() {
        let mut card = Card::new("001".into(), "Blocked".into());
        card.blocked = Some(String::new());
        let text = serialize_card(&card);
        assert!(text.contains("blocked = "));
        // Roundtrip
        let (fm, _body) = parse_frontmatter(&text).unwrap();
        let loaded: Card = toml::from_str(&fm).unwrap();
        assert!(loaded.is_blocked());
    }

    #[test]
    fn serialize_card_blocked_with_reason_roundtrip() {
        let mut card = Card::new("001".into(), "Blocked".into());
        card.blocked = Some("waiting on API".into());
        let text = serialize_card(&card);
        assert!(text.contains("blocked = \"waiting on API\""));
        let (fm, _body) = parse_frontmatter(&text).unwrap();
        let loaded: Card = toml::from_str(&fm).unwrap();
        assert_eq!(loaded.blocked, Some("waiting on API".to_string()));
    }

    #[test]
    fn serialize_card_blocked_none_omits_field() {
        let card = Card::new("001".into(), "Normal card".into());
        let text = serialize_card(&card);
        assert!(!text.contains("blocked ="));
    }

    #[test]
    fn serialize_card_with_assignees_roundtrip() {
        let mut card = Card::new("001".into(), "Team".into());
        card.assignees = vec!["alice".into(), "bob".into()];
        let text = serialize_card(&card);
        assert!(text.contains("assignees = "));
        let (fm, _body) = parse_frontmatter(&text).unwrap();
        let loaded: Card = toml::from_str(&fm).unwrap();
        assert_eq!(loaded.assignees, vec!["alice", "bob"]);
    }

    #[test]
    fn serialize_card_with_started_completed_roundtrip() {
        use chrono::TimeZone;
        let mut card = Card::new("001".into(), "Done".into());
        card.started = Some(Utc.with_ymd_and_hms(2025, 6, 1, 10, 0, 0).unwrap());
        card.completed = Some(Utc.with_ymd_and_hms(2025, 6, 10, 10, 0, 0).unwrap());
        let text = serialize_card(&card);
        assert!(text.contains("started = "));
        assert!(text.contains("completed = "));
        let (fm, _body) = parse_frontmatter(&text).unwrap();
        let loaded: Card = toml::from_str(&fm).unwrap();
        assert!(loaded.started.is_some());
        assert!(loaded.completed.is_some());
    }

    #[test]
    fn serialize_card_empty_body_no_trailing_content() {
        let mut card = Card::new("001".into(), "No body".into());
        card.body = String::new();
        let text = serialize_card(&card);
        // Should end right after the closing ---
        assert!(text.ends_with("---\n"));
    }

    #[test]
    fn serialize_card_body_gets_trailing_newline() {
        let mut card = Card::new("001".into(), "Has body".into());
        card.body = "Some text".into();
        let text = serialize_card(&card);
        assert!(text.ends_with("Some text\n"));
    }

    #[test]
    fn serialize_card_all_fields_roundtrip() {
        use chrono::TimeZone;
        let mut card = Card::new("999".into(), "Full card".into());
        card.priority = Priority::Urgent;
        card.tags = vec!["bug".into(), "critical".into()];
        card.assignees = vec!["alice".into()];
        card.blocked = Some(String::new());
        card.started = Some(Utc.with_ymd_and_hms(2025, 5, 1, 0, 0, 0).unwrap());
        card.completed = Some(Utc.with_ymd_and_hms(2025, 6, 1, 0, 0, 0).unwrap());
        card.body = "Full description.\n\nMultiple paragraphs.".into();

        let text = serialize_card(&card);
        let (fm, body) = parse_frontmatter(&text).unwrap();
        let loaded: Card = toml::from_str(&fm).unwrap();
        assert_eq!(loaded.id, "999");
        assert_eq!(loaded.title, "Full card");
        assert_eq!(loaded.priority, Priority::Urgent);
        assert_eq!(loaded.tags, vec!["bug", "critical"]);
        assert_eq!(loaded.assignees, vec!["alice"]);
        assert!(loaded.is_blocked());
        assert!(loaded.started.is_some());
        assert!(loaded.completed.is_some());
        assert_eq!(body, card.body);
    }

    #[test]
    fn serialize_card_due_date_roundtrip() {
        let mut card = Card::new("1".into(), "Due test".into());
        card.due = Some(chrono::NaiveDate::from_ymd_opt(2025, 12, 31).unwrap());

        let text = serialize_card(&card);
        let (fm, _) = parse_frontmatter(&text).unwrap();
        let loaded: Card = toml::from_str(&fm).unwrap();
        assert_eq!(loaded.due, Some(chrono::NaiveDate::from_ymd_opt(2025, 12, 31).unwrap()));
    }

    #[test]
    fn serialize_card_no_due_date_omitted() {
        let card = Card::new("1".into(), "No due".into());
        let text = serialize_card(&card);
        // Verify structurally
        let (fm, _) = parse_frontmatter(&text).unwrap();
        let loaded: Card = toml::from_str(&fm).unwrap();
        assert!(loaded.due.is_none());
        // Also verify field is literally absent from serialized text
        assert!(!text.contains("due ="), "due field should be omitted when None");
    }

    #[test]
    fn serialize_card_due_date_format_is_yyyy_mm_dd() {
        let mut card = Card::new("1".into(), "Format test".into());
        card.due = Some(chrono::NaiveDate::from_ymd_opt(2025, 1, 15).unwrap());
        let text = serialize_card(&card);
        assert!(text.contains(r#"due = "2025-01-15""#));
    }

    // -----------------------------------------------------------------------
    // LocalConfig / local.toml
    // -----------------------------------------------------------------------

    #[test]
    fn load_local_config_absent_file_returns_default() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let _cfg = load_local_config(&kando_dir).unwrap();
    }

    #[test]
    fn load_local_config_invalid_toml_returns_err() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::write(kando_dir.join("local.toml"), "bad = !!!\n").unwrap();
        assert!(load_local_config(&kando_dir).is_err());
    }

    #[test]
    fn load_local_config_empty_file_uses_serde_default() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::write(kando_dir.join("local.toml"), "").unwrap();
        let _cfg = load_local_config(&kando_dir).unwrap();
    }

    #[test]
    fn load_local_config_legacy_focus_mode_field_is_ignored() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::write(kando_dir.join("local.toml"), "focus_mode = true\n").unwrap();
        let _cfg = load_local_config(&kando_dir).unwrap();
    }

    #[test]
    fn load_local_config_extra_fields_are_ignored() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::write(kando_dir.join("local.toml"), "unknown_future_key = 42\n").unwrap();
        let _cfg = load_local_config(&kando_dir).unwrap();
    }

    #[test]
    fn load_local_config_nonexistent_kando_dir_returns_default() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando"); // never created
        let _cfg = load_local_config(&kando_dir).unwrap();
    }

    #[test]
    fn save_local_config_creates_file() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let cfg = crate::config::LocalConfig::default();
        save_local_config(&kando_dir, &cfg).unwrap();
        assert!(kando_dir.join("local.toml").exists());
    }

    #[test]
    fn save_local_config_roundtrip() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let original = crate::config::LocalConfig::default();
        save_local_config(&kando_dir, &original).unwrap();
        let _loaded = load_local_config(&kando_dir).unwrap();
    }

    #[test]
    fn save_local_config_creates_gitignore_with_entry() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        save_local_config(&kando_dir, &crate::config::LocalConfig::default()).unwrap();
        let gitignore = fs::read_to_string(kando_dir.join(".gitignore")).unwrap();
        assert!(gitignore.lines().any(|l| l.trim() == "local.toml"));
    }

    #[test]
    fn save_local_config_gitignore_entry_not_duplicated() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let cfg = crate::config::LocalConfig::default();
        save_local_config(&kando_dir, &cfg).unwrap();
        save_local_config(&kando_dir, &cfg).unwrap();
        let gitignore = fs::read_to_string(kando_dir.join(".gitignore")).unwrap();
        let count = gitignore.lines().filter(|l| l.trim() == "local.toml").count();
        assert_eq!(count, 1);
    }

    #[test]
    fn save_local_config_gitignore_entry_appended_to_existing_content() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::write(kando_dir.join(".gitignore"), "*.log\n").unwrap();
        save_local_config(&kando_dir, &crate::config::LocalConfig::default()).unwrap();
        let gitignore = fs::read_to_string(kando_dir.join(".gitignore")).unwrap();
        assert_eq!(gitignore, "*.log\nlocal.toml\n");
    }

    #[test]
    fn save_local_config_gitignore_separator_added_when_no_trailing_newline() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        // Write without trailing newline
        fs::write(kando_dir.join(".gitignore"), "*.log").unwrap();
        save_local_config(&kando_dir, &crate::config::LocalConfig::default()).unwrap();
        let gitignore = fs::read_to_string(kando_dir.join(".gitignore")).unwrap();
        assert_eq!(gitignore, "*.log\nlocal.toml\n");
    }

    // ── init_board local.toml tests ──

    #[test]
    fn a_new_board_has_auto_close_off() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = init_board(dir.path(), "Test", None).unwrap();
        assert_eq!(load_board(&kando_dir).unwrap().policies.auto_close_days, 0);
        let config = fs::read_to_string(kando_dir.join("config.toml")).unwrap();
        assert!(config.contains("auto_close_days = 0"), "{config}");
    }

    #[test]
    fn a_board_that_asks_for_auto_close_keeps_it() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = init_board(dir.path(), "Test", None).unwrap();
        let path = kando_dir.join("config.toml");
        // What kando 1.x wrote into every new board.
        let config = fs::read_to_string(&path).unwrap().replace("auto_close_days = 0", "auto_close_days = 30");
        fs::write(&path, config).unwrap();
        assert_eq!(load_board(&kando_dir).unwrap().policies.auto_close_days, 30);
    }

    #[test]
    fn a_config_that_does_not_mention_auto_close_has_it_off() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = init_board(dir.path(), "Test", None).unwrap();
        let path = kando_dir.join("config.toml");
        let config: String = fs::read_to_string(&path)
            .unwrap()
            .lines()
            .filter(|line| !line.starts_with("auto_close_days"))
            .map(|line| format!("{line}\n"))
            .collect();
        assert!(!config.contains("auto_close_days"));
        fs::write(&path, config).unwrap();
        assert_eq!(load_board(&kando_dir).unwrap().policies.auto_close_days, 0);
    }

    #[test]
    fn a_new_board_shows_the_nerd_font_switch_in_its_config() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = init_board(dir.path(), "Test", None).unwrap();
        let config = fs::read_to_string(kando_dir.join("config.toml")).unwrap();
        assert!(config.contains("nerd_font = false"), "{config}");
        // It belongs to the board, so it has to come before the policies.
        assert!(config.find("nerd_font").unwrap() < config.find("[board.policies]").unwrap(), "{config}");
    }

    #[test]
    fn a_config_from_before_the_nerd_font_switch_was_written_gets_it_on_the_next_save() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = init_board(dir.path(), "Test", None).unwrap();
        let path = kando_dir.join("config.toml");
        let old: String = fs::read_to_string(&path)
            .unwrap()
            .lines()
            .filter(|line| !line.starts_with("nerd_font"))
            .map(|line| format!("{line}\n"))
            .collect();
        fs::write(&path, old).unwrap();

        let board = load_board(&kando_dir).unwrap();
        assert!(!board.nerd_font);
        save_board(&kando_dir, &board).unwrap();
        assert!(fs::read_to_string(&path).unwrap().contains("nerd_font = false"));
    }

    #[test]
    fn test_init_board_creates_local_toml() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        assert!(kando_dir.join("local.toml").exists());
    }

    #[test]
    fn test_init_board_local_toml_has_default_help_hint_shown() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let cfg = load_local_config(&kando_dir).unwrap();
        assert!(!cfg.help_hint_shown);
    }

    #[test]
    fn test_init_board_creates_gitignore_with_local_toml() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let gitignore = fs::read_to_string(kando_dir.join(".gitignore")).unwrap();
        assert!(gitignore.lines().any(|l| l.trim() == "local.toml"));
    }

    #[test]
    fn test_load_board_ignores_legacy_tutorial_shown_in_config() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        // Inject legacy tutorial_shown into config.toml's [board] section
        let config_path = kando_dir.join("config.toml");
        let config_str = fs::read_to_string(&config_path).unwrap();
        let patched = config_str.replace(
            "[board]",
            "[board]\ntutorial_shown = true",
        );
        fs::write(&config_path, patched).unwrap();

        // load_board must not error on the unknown field
        let board = load_board(&kando_dir).unwrap();
        assert_eq!(board.name, "Test");
    }

    #[test]
    fn save_local_config_help_hint_shown_true_roundtrip() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let cfg = crate::config::LocalConfig { help_hint_shown: true };
        save_local_config(&kando_dir, &cfg).unwrap();
        let loaded = load_local_config(&kando_dir).unwrap();
        assert!(loaded.help_hint_shown);
    }

    #[test]
    fn load_local_config_legacy_tutorial_shown_on_disk() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::write(kando_dir.join("local.toml"), "tutorial_shown = true\n").unwrap();
        let cfg = load_local_config(&kando_dir).unwrap();
        assert!(cfg.help_hint_shown);
    }

    // ── json_escape tests ──

    #[test]
    fn json_escape_empty_string() {
        assert_eq!(super::json_escape(""), "\"\"");
    }

    #[test]
    fn json_escape_plain_ascii() {
        assert_eq!(super::json_escape("hello"), "\"hello\"");
    }

    #[test]
    fn json_escape_double_quote() {
        assert_eq!(super::json_escape("say \"hi\""), "\"say \\\"hi\\\"\"");
    }

    #[test]
    fn json_escape_backslash() {
        // One backslash → JSON-escaped as two backslashes, wrapped in quotes
        assert_eq!(super::json_escape("\\"), "\"\\\\\"");
    }

    #[test]
    fn json_escape_newline_cr_tab() {
        assert_eq!(super::json_escape("a\nb\rc\td"), "\"a\\nb\\rc\\td\"");
    }

    #[test]
    fn json_escape_control_char_x01() {
        assert_eq!(super::json_escape("\x01"), "\"\\u0001\"");
    }

    #[test]
    fn json_escape_nul_byte() {
        assert_eq!(super::json_escape("\x00"), "\"\\u0000\"");
    }

    #[test]
    fn json_escape_non_ascii_unicode_passthrough() {
        assert_eq!(super::json_escape("héllo"), "\"héllo\"");
        assert_eq!(super::json_escape("日本語"), "\"日本語\"");
        assert_eq!(super::json_escape("🎉"), "\"🎉\"");
    }

    #[test]
    fn json_escape_mixed_special_chars() {
        // tab + double-quote + backslash + newline
        assert_eq!(
            super::json_escape("\t\"a\\b\"\n"),
            "\"\\t\\\"a\\\\b\\\"\\n\""
        );
    }

    // ── append_activity / try_append_activity tests ──

    #[test]
    fn append_activity_creates_log_file() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::create_dir(&kando_dir).unwrap();

        append_activity(&kando_dir, "create", "42", "My Task", &[]);

        assert!(kando_dir.join("activity.log").exists());
    }

    #[test]
    fn append_activity_line_contains_required_fields() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::create_dir(&kando_dir).unwrap();

        append_activity(&kando_dir, "create", "42", "My Task", &[]);

        let content = fs::read_to_string(kando_dir.join("activity.log")).unwrap();
        let line = content.trim();
        assert!(line.starts_with('{'), "line should be a JSON object");
        assert!(line.ends_with('}'), "line should be a JSON object");
        assert!(line.contains("\"action\":\"create\""), "missing action");
        assert!(line.contains("\"id\":\"42\""), "missing id");
        assert!(line.contains("\"title\":\"My Task\""), "missing title");
        assert!(line.contains("\"ts\":\""), "missing ts");
    }

    #[test]
    fn append_activity_second_call_appends_new_line() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::create_dir(&kando_dir).unwrap();

        append_activity(&kando_dir, "create", "1", "First", &[]);
        append_activity(&kando_dir, "delete", "2", "Second", &[]);

        let content = fs::read_to_string(kando_dir.join("activity.log")).unwrap();
        let lines: Vec<&str> = content.lines().collect();
        assert_eq!(lines.len(), 2);
        assert!(lines[0].contains("\"action\":\"create\""));
        assert!(lines[1].contains("\"action\":\"delete\""));
    }

    #[test]
    fn append_activity_extras_appear_in_output() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::create_dir(&kando_dir).unwrap();

        append_activity(&kando_dir, "move", "1", "Task", &[("from", "Backlog"), ("to", "Done")]);

        let content = fs::read_to_string(kando_dir.join("activity.log")).unwrap();
        assert!(content.contains("\"from\":\"Backlog\""));
        assert!(content.contains("\"to\":\"Done\""));
    }

    #[test]
    fn append_activity_special_chars_in_title_escaped() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::create_dir(&kando_dir).unwrap();

        append_activity(&kando_dir, "create", "1", "Task \"with\" quotes", &[]);

        let content = fs::read_to_string(kando_dir.join("activity.log")).unwrap();
        assert!(content.contains("\"title\":\"Task \\\"with\\\" quotes\""));
    }

    #[test]
    fn append_activity_io_error_is_silently_swallowed() {
        // Non-existent parent directory, should not panic
        let dir = tempfile::tempdir().unwrap();
        let nonexistent = dir.path().join("no-such-dir").join(".kando");
        append_activity(&nonexistent, "create", "1", "Task", &[]);
        // If we reach here without panicking the test passes
    }

    #[test]
    fn append_activity_empty_extras_produces_four_keys() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::create_dir(&kando_dir).unwrap();

        append_activity(&kando_dir, "action", "id-val", "title-val", &[]);

        let content = fs::read_to_string(kando_dir.join("activity.log")).unwrap();
        let line = content.trim();
        let key_count = ["\"ts\":", "\"action\":", "\"id\":", "\"title\":"]
            .iter()
            .filter(|&&k| line.contains(k))
            .count();
        assert_eq!(key_count, 4, "all four required fields (ts, action, id, title) should be present");
    }

    #[test]
    fn append_activity_timestamp_is_iso8601() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::create_dir(&kando_dir).unwrap();

        append_activity(&kando_dir, "test", "1", "T", &[]);

        let content = fs::read_to_string(kando_dir.join("activity.log")).unwrap();
        // Extract the value of "ts":"..."
        let prefix = "\"ts\":\"";
        let ts_start = content.find(prefix).unwrap() + prefix.len();
        let ts_end = ts_start + content[ts_start..].find('"').unwrap();
        let ts = &content[ts_start..ts_end];
        assert_eq!(ts.len(), 20, "timestamp should be YYYY-MM-DDTHH:MM:SSZ");
        assert!(ts.contains('T'), "timestamp should contain T separator");
        assert!(ts.ends_with('Z'), "timestamp should end with Z");
    }

    // ── append_activity integration: one entry per auto-closed card ──

    #[test]
    fn append_activity_auto_close_entries_per_card() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::create_dir(&kando_dir).unwrap();

        // Simulate what handle_auto_close does: one append_activity per closed card
        let cards = [("1", "Alpha", "backlog"), ("2", "Beta", "in-progress")];
        for (id, title, from) in &cards {
            append_activity(&kando_dir, "auto-close", id, title, &[("from", from)]);
        }

        let content = fs::read_to_string(kando_dir.join("activity.log")).unwrap();
        let lines: Vec<&str> = content.lines().collect();
        assert_eq!(lines.len(), 2, "one log entry per auto-closed card");
        assert!(lines[0].contains("\"action\":\"auto-close\""));
        assert!(lines[0].contains("\"id\":\"1\""));
        assert!(lines[0].contains("\"from\":\"backlog\""));
        assert!(lines[1].contains("\"action\":\"auto-close\""));
        assert!(lines[1].contains("\"id\":\"2\""));
        assert!(lines[1].contains("\"from\":\"in-progress\""));
    }

    // ── rename_column_dir ──

    #[test]
    fn rename_column_dir_happy_path() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        // Write a card into backlog so we can verify it moves.
        let card_path = kando_dir.join("columns/backlog/001.md");
        fs::write(&card_path, "---\nid = \"001\"\ntitle = \"Card\"\n---\n").unwrap();

        rename_column_dir(&kando_dir, "backlog", "queue").unwrap();

        assert!(!kando_dir.join("columns/backlog").exists(), "old dir should be gone");
        assert!(kando_dir.join("columns/queue").exists(), "new dir should exist");
        assert!(kando_dir.join("columns/queue/001.md").exists(), "card should have moved");
    }

    #[test]
    fn rename_column_dir_old_does_not_exist_is_noop() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        // "nonexistent-col" directory was never created.
        let result = rename_column_dir(&kando_dir, "nonexistent-col", "new-col");
        assert!(result.is_ok(), "missing old dir should be a no-op, got: {result:?}");
        assert!(!kando_dir.join("columns/new-col").exists());
    }

    #[test]
    fn rename_column_dir_new_already_exists_returns_err() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        // Both "backlog" and "done" exist after init_board.
        let result = rename_column_dir(&kando_dir, "backlog", "done");
        assert!(result.is_err(), "should fail when new dir already exists");
        // Old dir must be untouched.
        assert!(kando_dir.join("columns/backlog").exists());
        assert!(kando_dir.join("columns/done").exists());
    }

    #[test]
    fn rename_column_dir_same_slug_is_noop() {
        // When old_slug == new_slug the function short-circuits before any I/O.
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let result = rename_column_dir(&kando_dir, "backlog", "backlog");
        assert!(result.is_ok(), "same-slug rename should be a no-op, got: {result:?}");
        assert!(kando_dir.join("columns/backlog").exists(), "directory must remain intact");
    }

    #[test]
    fn rename_column_dir_invalid_slug_rejected_before_io() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        // "INVALID!" contains upper-case and a special char, so validate_slug should reject it.
        let result = rename_column_dir(&kando_dir, "INVALID!", "valid");
        assert!(result.is_err(), "invalid old slug should be rejected");

        let result2 = rename_column_dir(&kando_dir, "valid", "INVALID!");
        assert!(result2.is_err(), "invalid new slug should be rejected");
    }

    // ── ColumnConfig: name not written to disk ──

    #[test]
    fn column_config_name_not_written_to_config() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        let board = load_board(&kando_dir).unwrap();
        save_board(&kando_dir, &board).unwrap();

        let config_content = fs::read_to_string(kando_dir.join("config.toml")).unwrap();
        // The `name` field on ColumnConfig has skip_serializing, so it should
        // not appear inside [[columns]] sections. (It *does* appear as
        // `name = "Test"` in [board], so we search specifically in column blocks.)
        for section in config_content.split("[[columns]]").skip(1) {
            assert!(
                !section.contains("name ="),
                "`name` field should not be written to [[columns]], got:\n{section}"
            );
        }
    }

    #[test]
    fn init_board_does_not_create_meta_toml() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        for slug in &["backlog", "in-progress", "done", "archive"] {
            let meta_path = kando_dir.join("columns").join(slug).join("_meta.toml");
            assert!(!meta_path.exists(), "_meta.toml should not be created in '{slug}'");
        }
    }

    #[test]
    fn save_board_does_not_create_meta_toml() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        let mut board = load_board(&kando_dir).unwrap();
        let id = board.next_card_id();
        board.columns[0].cards.push(Card::new(id, "Task".into()));
        save_board(&kando_dir, &board).unwrap();

        for col in &board.columns {
            let meta_path = kando_dir.join("columns").join(&col.slug).join("_meta.toml");
            assert!(!meta_path.exists(), "_meta.toml should not exist in '{}'", col.slug);
        }
    }

    #[test]
    fn load_board_ignores_leftover_meta_toml() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        // Simulate legacy _meta.toml files left on disk
        for slug in &["backlog", "in-progress", "done", "archive"] {
            let meta_path = kando_dir.join("columns").join(slug).join("_meta.toml");
            fs::write(&meta_path, format!("slug = \"{slug}\"\norder = 0\n")).unwrap();
        }

        let board = load_board(&kando_dir).unwrap();
        assert_eq!(board.columns.len(), 4);
        for col in &board.columns {
            assert!(col.cards.is_empty(), "{} should have no cards from _meta.toml", col.slug);
        }
    }

    #[test]
    fn round_trip_column_metadata_preserved() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        let mut board = load_board(&kando_dir).unwrap();
        board.columns[0].wip_limit = Some(5);
        board.columns[1].wip_limit = None;
        board.columns[2].hidden = true;
        board.columns[3].hidden = false;
        save_board(&kando_dir, &board).unwrap();

        let reloaded = load_board(&kando_dir).unwrap();
        assert_eq!(reloaded.columns[0].wip_limit, Some(5));
        assert_eq!(reloaded.columns[1].wip_limit, None);
        assert!(reloaded.columns[2].hidden);
        assert!(!reloaded.columns[3].hidden);
        assert_eq!(reloaded.columns[0].name, "Backlog");
        assert_eq!(reloaded.columns[1].name, "In Progress");
    }

    #[test]
    fn load_board_column_names_match_slugs() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");

        let board = load_board(&kando_dir).unwrap();
        // Verify all four default columns have names derived from their slugs.
        let expected = [
            ("backlog", "Backlog"),
            ("in-progress", "In Progress"),
            ("done", "Done"),
            ("archive", "Archive"),
        ];
        for (slug, expected_name) in &expected {
            let col = board.columns.iter().find(|c| c.slug == *slug).unwrap();
            assert_eq!(&col.name, expected_name, "slug={slug}");
        }
    }

    // ── Template storage tests ──

    fn make_test_template() -> Template {
        Template {
            priority: Priority::Normal,
            tags: Vec::new(),
            assignees: Vec::new(),
            blocked: None,
            due_offset_days: None,
            body: String::new(),
        }
    }

    #[test]
    fn template_serialize_roundtrip() {
        let tmpl = Template {
            priority: Priority::High,
            tags: vec!["bug".into(), "critical".into()],
            assignees: vec!["alice".into()],
            blocked: Some(String::new()),
            due_offset_days: Some(7),
            body: "## Steps\n\n1. Do X\n2. Do Y".to_string(),
        };
        let text = serialize_template(&tmpl);
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("test.md");
        fs::write(&path, &text).unwrap();
        let loaded = load_template(&path).unwrap();
        assert_eq!(loaded.priority, Priority::High);
        assert_eq!(loaded.tags, vec!["bug", "critical"]);
        assert_eq!(loaded.assignees, vec!["alice"]);
        assert!(loaded.blocked.is_some());
        assert_eq!(loaded.due_offset_days, Some(7));
        assert_eq!(loaded.body, "## Steps\n\n1. Do X\n2. Do Y");
    }

    #[test]
    fn template_serialize_roundtrip_minimal() {
        let tmpl = make_test_template();
        let text = serialize_template(&tmpl);
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("test.md");
        fs::write(&path, &text).unwrap();
        let loaded = load_template(&path).unwrap();
        assert_eq!(loaded.priority, Priority::Normal);
        assert!(loaded.tags.is_empty());
        assert!(loaded.assignees.is_empty());
        assert!(loaded.blocked.is_none());
        assert!(loaded.due_offset_days.is_none());
        assert!(loaded.body.is_empty());
    }

    #[test]
    fn template_blocked_with_reason_roundtrip() {
        let tmpl = Template {
            priority: Priority::Normal,
            tags: Vec::new(),
            assignees: Vec::new(),
            blocked: Some("needs design review".into()),
            due_offset_days: None,
            body: String::new(),
        };
        let text = serialize_template(&tmpl);
        assert!(text.contains("blocked = \"needs design review\""));
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("test.md");
        fs::write(&path, &text).unwrap();
        let loaded = load_template(&path).unwrap();
        assert_eq!(loaded.blocked, Some("needs design review".to_string()));
    }

    #[test]
    fn template_serialize_empty_body() {
        let tmpl = make_test_template();
        let text = serialize_template(&tmpl);
        assert!(text.ends_with("---\n"));
        // Nothing follows the closing delimiter
        let after_close = text.rsplit_once("---\n").unwrap().1;
        assert!(after_close.is_empty());
    }

    #[test]
    fn save_template_creates_templates_dir() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let tmpl = make_test_template();
        save_template(&kando_dir, "bug", &tmpl).unwrap();
        assert!(kando_dir.join("templates").join("bug.md").exists());
    }

    #[test]
    fn save_and_load_template() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let tmpl = Template {
            priority: Priority::Low,
            tags: vec!["feat".into()],
            assignees: vec!["bob".into()],
            blocked: None,
            due_offset_days: Some(14),
            body: "Description here".to_string(),
        };
        let path = save_template(&kando_dir, "feature", &tmpl).unwrap();
        let loaded = load_template(&path).unwrap();
        assert_eq!(loaded.priority, Priority::Low);
        assert_eq!(loaded.tags, vec!["feat"]);
        assert_eq!(loaded.assignees, vec!["bob"]);
        assert_eq!(loaded.due_offset_days, Some(14));
        assert_eq!(loaded.body, "Description here");
    }

    #[test]
    fn delete_template_removes_file() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let tmpl = make_test_template();
        save_template(&kando_dir, "bug", &tmpl).unwrap();
        assert!(kando_dir.join("templates").join("bug.md").exists());
        delete_template(&kando_dir, "bug").unwrap();
        assert!(!kando_dir.join("templates").join("bug.md").exists());
    }

    #[test]
    fn delete_template_nonexistent_is_ok() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        assert!(delete_template(&kando_dir, "nonexistent").is_ok());
    }

    #[test]
    fn delete_template_invalid_slug_returns_error() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        assert!(delete_template(&kando_dir, "UPPER").is_err());
    }

    #[test]
    fn save_template_invalid_slug_returns_error() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let tmpl = make_test_template();
        assert!(save_template(&kando_dir, "has spaces", &tmpl).is_err());
    }

    #[test]
    fn load_templates_empty_dir() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::create_dir_all(kando_dir.join("templates")).unwrap();
        let templates = load_templates(&kando_dir);
        assert!(templates.is_empty());
    }

    #[test]
    fn load_templates_no_templates_dir() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let templates = load_templates(&kando_dir);
        assert!(templates.is_empty());
    }

    #[test]
    fn load_templates_sorted_by_slug() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        save_template(&kando_dir, "zebra", &make_test_template()).unwrap();
        save_template(&kando_dir, "alpha", &make_test_template()).unwrap();
        save_template(&kando_dir, "middle", &make_test_template()).unwrap();
        let templates = load_templates(&kando_dir);
        let slugs: Vec<&str> = templates.iter().map(|(s, _)| s.as_str()).collect();
        assert_eq!(slugs, vec!["alpha", "middle", "zebra"]);
    }

    #[test]
    fn load_templates_skips_non_md_files() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        save_template(&kando_dir, "bug", &make_test_template()).unwrap();
        fs::write(kando_dir.join("templates").join("notes.txt"), "not a template").unwrap();
        let templates = load_templates(&kando_dir);
        assert_eq!(templates.len(), 1);
        assert_eq!(templates[0].0, "bug");
    }

    #[test]
    fn load_templates_skips_invalid_frontmatter() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        save_template(&kando_dir, "good", &make_test_template()).unwrap();
        fs::write(kando_dir.join("templates").join("bad.md"), "no frontmatter here").unwrap();
        let templates = load_templates(&kando_dir);
        assert_eq!(templates.len(), 1);
        assert_eq!(templates[0].0, "good");
    }

    #[test]
    fn find_template_by_slug() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        save_template(&kando_dir, "bug-report", &make_test_template()).unwrap();
        let result = find_template(&kando_dir, "bug-report");
        assert!(result.is_some());
        assert_eq!(result.unwrap().0, "bug-report");
    }

    #[test]
    fn find_template_by_derived_name_case_insensitive() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        save_template(&kando_dir, "bug-report", &make_test_template()).unwrap();
        // slug "bug-report" derives to "Bug Report"; case-insensitive lookup
        let result = find_template(&kando_dir, "bug report");
        assert!(result.is_some());
        assert_eq!(result.unwrap().0, "bug-report");
    }

    #[test]
    fn find_template_not_found() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        assert!(find_template(&kando_dir, "nonexistent").is_none());
    }

    #[test]
    fn find_template_slug_takes_precedence_over_derived_name() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        // slug "alpha" derives to "Alpha", slug "beta" derives to "Beta"
        save_template(&kando_dir, "alpha", &make_test_template()).unwrap();
        save_template(&kando_dir, "beta", &make_test_template()).unwrap();
        // Searching "alpha" should match slug "alpha" exactly, not derived name
        let result = find_template(&kando_dir, "alpha");
        assert!(result.is_some());
        let (slug, _) = result.unwrap();
        assert_eq!(slug, "alpha");
    }

    #[test]
    fn template_with_all_default_fields() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("test.md");
        // Only priority specified; everything else falls back to defaults
        fs::write(&path, "---\npriority = \"normal\"\n---\n").unwrap();
        let loaded = load_template(&path).unwrap();
        assert_eq!(loaded.priority, Priority::Normal);
        assert!(loaded.tags.is_empty());
        assert!(loaded.assignees.is_empty());
        assert!(loaded.blocked.is_none());
        assert!(loaded.due_offset_days.is_none());
        assert!(loaded.body.is_empty());
    }

    #[test]
    fn save_template_slug_with_leading_hyphen_rejected() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let tmpl = make_test_template();
        assert!(save_template(&kando_dir, "-bug", &tmpl).is_err());
    }

    #[test]
    fn save_template_overwrites_existing() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let mut tmpl = make_test_template();
        save_template(&kando_dir, "bug", &tmpl).unwrap();
        // Overwrite with different priority
        tmpl.priority = crate::board::Priority::Urgent;
        save_template(&kando_dir, "bug", &tmpl).unwrap();
        let (_, loaded) = find_template(&kando_dir, "bug").unwrap();
        assert_eq!(loaded.priority, crate::board::Priority::Urgent);
    }

    #[test]
    fn template_body_with_frontmatter_delimiter_roundtrips() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let mut tmpl = make_test_template();
        tmpl.body = "Above\n---\nBelow".to_string();
        save_template(&kando_dir, "tricky", &tmpl).unwrap();
        let (_, loaded) = find_template(&kando_dir, "tricky").unwrap();
        assert_eq!(loaded.body, "Above\n---\nBelow");
    }

    #[test]
    fn load_template_with_legacy_name_field_in_frontmatter() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("test.md");
        // Old-format template file that still has a `name` field, should load fine
        fs::write(&path, "---\nname = \"Bug Report\"\npriority = \"high\"\ntags = [\"bug\"]\n---\nBody text\n").unwrap();
        let loaded = load_template(&path).unwrap();
        assert_eq!(loaded.priority, Priority::High);
        assert_eq!(loaded.tags, vec!["bug"]);
        assert_eq!(loaded.body, "Body text");
    }

    #[test]
    fn serialize_template_does_not_contain_name_field() {
        let tmpl = make_test_template();
        let text = serialize_template(&tmpl);
        assert!(!text.contains("name ="), "serialized template should not contain a name field");
    }

    #[test]
    fn find_template_partial_name_does_not_match() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        save_template(&kando_dir, "bug-report", &make_test_template()).unwrap();
        // "bug" is neither the slug nor the full derived name "Bug Report"
        assert!(find_template(&kando_dir, "bug").is_none());
    }

    #[test]
    fn save_template_file_does_not_contain_name_field() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let tmpl = make_test_template();
        save_template(&kando_dir, "bug", &tmpl).unwrap();
        let content = fs::read_to_string(kando_dir.join("templates").join("bug.md")).unwrap();
        assert!(!content.contains("name ="), "template file on disk should not contain a name field");
    }

    // ── rename_template tests ──

    #[test]
    fn rename_template_moves_file() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        save_template(&kando_dir, "bug", &make_test_template()).unwrap();
        rename_template(&kando_dir, "bug", "defect").unwrap();
        assert!(kando_dir.join("templates").join("defect.md").exists());
        assert!(!kando_dir.join("templates").join("bug.md").exists());
    }

    #[test]
    fn rename_template_preserves_content() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let mut tmpl = make_test_template();
        tmpl.priority = Priority::High;
        tmpl.tags = vec!["rust".into(), "tui".into()];
        tmpl.assignees = vec!["alice".into()];
        tmpl.blocked = Some(String::new());
        tmpl.body = "Template body content".into();
        tmpl.due_offset_days = Some(7);
        save_template(&kando_dir, "bug", &tmpl).unwrap();
        rename_template(&kando_dir, "bug", "defect").unwrap();
        let loaded = load_template(&kando_dir.join("templates").join("defect.md")).unwrap();
        assert_eq!(loaded.priority, Priority::High);
        assert_eq!(loaded.tags, vec!["rust", "tui"]);
        assert_eq!(loaded.assignees, vec!["alice"]);
        assert!(loaded.blocked.is_some());
        assert_eq!(loaded.body, "Template body content");
        assert_eq!(loaded.due_offset_days, Some(7));
    }

    #[test]
    fn rename_template_same_slug_is_noop() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        save_template(&kando_dir, "bug", &make_test_template()).unwrap();
        rename_template(&kando_dir, "bug", "bug").unwrap();
        assert!(kando_dir.join("templates").join("bug.md").exists());
    }

    #[test]
    fn rename_template_target_already_exists_returns_error() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        save_template(&kando_dir, "bug", &make_test_template()).unwrap();
        save_template(&kando_dir, "defect", &make_test_template()).unwrap();
        let result = rename_template(&kando_dir, "bug", "defect");
        let err_msg = result.unwrap_err().to_string();
        assert!(err_msg.contains("already exists"), "expected 'already exists' in: {err_msg}");
        // Both original files must survive.
        assert!(kando_dir.join("templates").join("bug.md").exists());
        assert!(kando_dir.join("templates").join("defect.md").exists());
    }

    #[test]
    fn rename_template_invalid_old_slug_returns_error() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        assert!(rename_template(&kando_dir, "UPPER", "valid").is_err());
    }

    #[test]
    fn rename_template_invalid_new_slug_returns_error() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        save_template(&kando_dir, "bug", &make_test_template()).unwrap();
        assert!(rename_template(&kando_dir, "bug", "HAS SPACES").is_err());
    }

    #[test]
    fn rename_template_old_slug_not_found_returns_error() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let result = rename_template(&kando_dir, "nonexistent", "new-name");
        assert!(result.is_err());
        assert!(!kando_dir.join("templates").join("new-name.md").exists());
    }

    #[test]
    fn rename_template_multi_word_slug() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        save_template(&kando_dir, "bug-report", &make_test_template()).unwrap();
        rename_template(&kando_dir, "bug-report", "defect-report").unwrap();
        assert!(kando_dir.join("templates").join("defect-report.md").exists());
        assert!(!kando_dir.join("templates").join("bug-report.md").exists());
    }

    #[test]
    fn rename_template_body_with_frontmatter_delimiter_preserved() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let mut tmpl = make_test_template();
        tmpl.body = "Above\n---\nBelow".into();
        save_template(&kando_dir, "tricky", &tmpl).unwrap();
        rename_template(&kando_dir, "tricky", "renamed").unwrap();
        let loaded = load_template(&kando_dir.join("templates").join("renamed.md")).unwrap();
        assert_eq!(loaded.body, "Above\n---\nBelow");
    }

    #[test]
    fn rename_template_no_templates_dir_returns_error() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        // templates directory does not exist, so rename should fail gracefully.
        let result = rename_template(&kando_dir, "bug", "defect");
        assert!(result.is_err());
    }

    // -----------------------------------------------------------------------
    // find_kando_toml tests
    // -----------------------------------------------------------------------

    #[test]
    fn find_kando_toml_at_start_dir() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join(".kando.toml"), "branch = \"kando\"\n").unwrap();
        let result = find_kando_toml(dir.path());
        assert_eq!(result, Some(dir.path().join(".kando.toml")));
    }

    #[test]
    fn find_kando_toml_walks_up() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join(".kando.toml"), "branch = \"kando\"\n").unwrap();
        let nested = dir.path().join("src/deep/nested");
        fs::create_dir_all(&nested).unwrap();
        let result = find_kando_toml(&nested);
        assert_eq!(result, Some(dir.path().join(".kando.toml")));
    }

    #[test]
    fn find_kando_toml_not_found() {
        let dir = tempfile::tempdir().unwrap();
        let result = find_kando_toml(dir.path());
        assert!(result.is_none());
    }

    #[test]
    fn find_kando_toml_is_directory_not_file() {
        let dir = tempfile::tempdir().unwrap();
        fs::create_dir(dir.path().join(".kando.toml")).unwrap();
        let result = find_kando_toml(dir.path());
        assert!(result.is_none());
    }

    #[test]
    fn find_kando_toml_prefers_nearest_ancestor() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join(".kando.toml"), "branch = \"outer\"\n").unwrap();
        let inner = dir.path().join("sub");
        fs::create_dir(&inner).unwrap();
        fs::write(inner.join(".kando.toml"), "branch = \"inner\"\n").unwrap();
        let child = inner.join("deep");
        fs::create_dir(&child).unwrap();
        let result = find_kando_toml(&child);
        assert_eq!(result, Some(inner.join(".kando.toml")));
    }

    // -----------------------------------------------------------------------
    // BoardContext tests
    // -----------------------------------------------------------------------

    #[test]
    fn board_context_is_git_sync_true_for_gitsync() {
        let ctx = BoardContext {
            kando_dir: PathBuf::from("/tmp/shadow/.kando"),
            project_root: PathBuf::from("/tmp/project"),
            mode: BoardMode::GitSync {
                shadow_root: PathBuf::from("/tmp/shadow"),
                branch: "kando".to_string(),
            },
        };
        assert!(ctx.is_git_sync());
    }

    #[test]
    fn board_context_is_git_sync_false_for_local() {
        let ctx = BoardContext {
            kando_dir: PathBuf::from("/tmp/project/.kando"),
            project_root: PathBuf::from("/tmp/project"),
            mode: BoardMode::Local,
        };
        assert!(!ctx.is_git_sync());
    }

    // -----------------------------------------------------------------------
    // init_board_at tests
    // -----------------------------------------------------------------------

    #[test]
    fn init_board_at_creates_kando_dir() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join("custom/.kando");
        init_board_at(&kando_dir, "Test", None).unwrap();
        assert!(kando_dir.is_dir());
    }

    #[test]
    fn init_board_at_creates_default_columns() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        init_board_at(&kando_dir, "Test", None).unwrap();
        let columns = kando_dir.join("columns");
        assert!(columns.join("backlog").is_dir());
        assert!(columns.join("in-progress").is_dir());
        assert!(columns.join("done").is_dir());
        assert!(columns.join("archive").is_dir());
    }

    #[test]
    fn init_board_at_creates_config_toml() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        init_board_at(&kando_dir, "MyBoard", None).unwrap();
        assert!(kando_dir.join("config.toml").is_file());
        let content = fs::read_to_string(kando_dir.join("config.toml")).unwrap();
        assert!(content.contains("MyBoard"));
    }

    #[test]
    fn init_board_at_with_sync_branch() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        init_board_at(&kando_dir, "Test", Some("kando")).unwrap();
        let content = fs::read_to_string(kando_dir.join("config.toml")).unwrap();
        assert!(content.contains("sync_branch = \"kando\""));
    }

    #[test]
    fn init_board_at_without_sync_branch() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        init_board_at(&kando_dir, "Test", None).unwrap();
        let content = fs::read_to_string(kando_dir.join("config.toml")).unwrap();
        assert!(!content.contains("sync_branch"));
    }

    #[test]
    fn init_board_at_board_is_loadable() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        init_board_at(&kando_dir, "Test", None).unwrap();
        let board = load_board(&kando_dir).unwrap();
        assert_eq!(board.name, "Test");
        assert_eq!(board.columns.len(), 4);
    }

    #[test]
    fn init_board_at_returns_correct_path() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        let result = init_board_at(&kando_dir, "Test", None).unwrap();
        assert_eq!(result, kando_dir);
    }

    #[test]
    fn init_board_at_and_init_board_produce_equivalent_boards() {
        let dir1 = tempfile::tempdir().unwrap();
        let dir2 = tempfile::tempdir().unwrap();

        init_board(dir1.path(), "Test", None).unwrap();
        init_board_at(&dir2.path().join(".kando"), "Test", None).unwrap();

        let board1 = load_board(&dir1.path().join(".kando")).unwrap();
        let board2 = load_board(&dir2.path().join(".kando")).unwrap();

        assert_eq!(board1.name, board2.name);
        assert_eq!(board1.next_card_id, board2.next_card_id);
        assert_eq!(board1.nerd_font, board2.nerd_font);
        assert_eq!(board1.sync_branch, board2.sync_branch);
        assert_eq!(board1.columns.len(), board2.columns.len());
        for (c1, c2) in board1.columns.iter().zip(board2.columns.iter()) {
            assert_eq!(c1.slug, c2.slug);
            assert_eq!(c1.name, c2.name);
            assert_eq!(c1.order, c2.order);
            assert_eq!(c1.wip_limit, c2.wip_limit);
            assert_eq!(c1.hidden, c2.hidden);
            assert_eq!(c1.cards.len(), c2.cards.len());
        }
    }

    #[test]
    fn init_board_at_double_init_overwrites() {
        let dir = tempfile::tempdir().unwrap();
        let kando_dir = dir.path().join(".kando");
        init_board_at(&kando_dir, "First", None).unwrap();
        init_board_at(&kando_dir, "Second", None).unwrap();
        let board = load_board(&kando_dir).unwrap();
        assert_eq!(board.name, "Second");
    }

    // -----------------------------------------------------------------------
    // resolve_board tests (local mode only, GitSync requires git remote)
    // -----------------------------------------------------------------------

    #[test]
    fn resolve_board_local_mode() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let ctx = resolve_board(dir.path()).unwrap();
        assert!(!ctx.is_git_sync());
        assert_eq!(ctx.kando_dir, dir.path().join(".kando"));
        assert_eq!(ctx.project_root, dir.path());
    }

    #[test]
    fn resolve_board_local_from_nested_dir() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let nested = dir.path().join("src/deep/nested");
        fs::create_dir_all(&nested).unwrap();
        let ctx = resolve_board(&nested).unwrap();
        assert_eq!(ctx.kando_dir, dir.path().join(".kando"));
    }

    #[test]
    fn resolve_board_no_board_found() {
        let dir = tempfile::tempdir().unwrap();
        let result = resolve_board(dir.path());
        assert!(result.is_err());
        match result.unwrap_err() {
            StorageError::NotFound(_) => {}
            other => panic!("Expected NotFound, got: {other:?}"),
        }
    }

    #[test]
    fn resolve_board_broken_git_sync_no_git_repo() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join(".kando.toml"), "branch = \"kando\"\n").unwrap();
        let result = resolve_board(dir.path());
        assert!(result.is_err());
        match result.unwrap_err() {
            StorageError::BrokenGitSync { toml_path, reason } => {
                assert!(reason.contains("no git repository"), "reason: {reason}");
                assert_eq!(toml_path, dir.path().join(".kando.toml"));
            }
            other => panic!("Expected BrokenGitSync, got: {other:?}"),
        }
    }

    #[test]
    fn resolve_board_broken_git_sync_no_remote() {
        let dir = tempfile::tempdir().unwrap();
        // Init a git repo with no remote
        std::process::Command::new("git")
            .args(["init"])
            .current_dir(dir.path())
            .output()
            .unwrap();
        fs::write(dir.path().join(".kando.toml"), "branch = \"kando\"\n").unwrap();
        let result = resolve_board(dir.path());
        assert!(result.is_err());
        match result.unwrap_err() {
            StorageError::BrokenGitSync { reason, .. } => {
                assert!(reason.contains("no git remote"), "reason: {reason}");
            }
            other => panic!("Expected BrokenGitSync, got: {other:?}"),
        }
    }

    #[test]
    fn resolve_board_malformed_kando_toml_returns_toml_error() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join(".kando.toml"), "branch = !!!\n").unwrap();
        let result = resolve_board(dir.path());
        assert!(result.is_err());
        match result.unwrap_err() {
            StorageError::TomlDe(_) => {}
            other => panic!("Expected TomlDe, got: {other:?}"),
        }
    }

    #[test]
    fn resolve_board_empty_kando_toml_uses_default_branch_then_fails() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join(".kando.toml"), "").unwrap();
        let result = resolve_board(dir.path());
        assert!(result.is_err());
        match result.unwrap_err() {
            StorageError::BrokenGitSync { reason, .. } => {
                assert!(reason.contains("no git repository"), "reason: {reason}");
            }
            other => panic!("Expected BrokenGitSync, got: {other:?}"),
        }
    }

    #[test]
    fn resolve_board_broken_git_sync_from_nested_dir() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join(".kando.toml"), "branch = \"kando\"\n").unwrap();
        let nested = dir.path().join("src/deep/nested");
        fs::create_dir_all(&nested).unwrap();
        let result = resolve_board(&nested);
        assert!(result.is_err());
        match result.unwrap_err() {
            StorageError::BrokenGitSync { toml_path, reason } => {
                assert!(reason.contains("no git repository"), "reason: {reason}");
                assert_eq!(toml_path, dir.path().join(".kando.toml"));
            }
            other => panic!("Expected BrokenGitSync, got: {other:?}"),
        }
    }

    #[test]
    fn broken_git_sync_error_display_is_actionable() {
        let err = StorageError::BrokenGitSync {
            toml_path: PathBuf::from("/project/.kando.toml"),
            reason: "no git remote configured".to_string(),
        };
        let msg = err.to_string();
        assert!(msg.contains(".kando.toml"), "should mention toml file: {msg}");
        assert!(msg.contains("no git remote"), "should mention reason: {msg}");
    }

    #[test]
    fn resolve_board_prefers_kando_toml_over_kando_dir() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        fs::write(dir.path().join(".kando.toml"), "branch = \"kando\"\n").unwrap();
        let result = resolve_board(dir.path());
        assert!(result.is_err());
        match result.unwrap_err() {
            StorageError::BrokenGitSync { .. } => {}
            other => panic!("Expected BrokenGitSync, got: {other:?}"),
        }
    }

    // -----------------------------------------------------------------------
    // Storage integrity
    // -----------------------------------------------------------------------

    /// Strings that Rust's Debug escaping turns into something TOML rejects,
    /// plus the characters TOML itself needs escaped.
    fn awkward_strings() -> Vec<&'static str> {
        vec![
            "Fix \u{26a0}\u{fe0f} warning",
            "caf\u{65}\u{301}",
            "\u{1f468}\u{200d}\u{1f469}\u{200d}\u{1f467}",
            "no\u{a0}break",
            "zero\u{200b}width",
            "esc\u{1b}[0m",
            "del\u{7f}",
            "nul\0byte",
            "say \"hi\"",
            "back\\slash",
            "two\nlines",
            "tab\there",
        ]
    }

    fn board_with_one_card(title: &str) -> (tempfile::TempDir, PathBuf) {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let mut board = load_board(&kando_dir).unwrap();
        let id = board.next_card_id();
        board.columns[0].cards.push(Card::new(id, title.into()));
        save_board(&kando_dir, &board).unwrap();
        (dir, kando_dir)
    }

    fn write_card_file(kando_dir: &Path, col: &str, file: &str, id: &str, title: &str) {
        let content = format!(
            "---\nid = \"{id}\"\ntitle = \"{title}\"\ncreated = \"2025-01-01T00:00:00Z\"\nupdated = \"2025-01-01T00:00:00Z\"\n---\n"
        );
        fs::write(kando_dir.join("columns").join(col).join(file), content).unwrap();
    }

    #[test]
    fn serialize_card_writes_valid_toml_for_awkward_strings() {
        for s in awkward_strings() {
            let mut card = Card::new("1".into(), s.into());
            card.tags = vec![s.into(), "plain".into()];
            card.assignees = vec![s.into()];
            card.blocked = Some(s.into());
            let serialized = serialize_card(&card);
            let (fm, _) = parse_frontmatter(&serialized).unwrap();
            // Plain toml::from_str, not the lenient reader, so the output
            // itself has to be valid TOML.
            let parsed: Card = toml::from_str(&fm)
                .unwrap_or_else(|e| panic!("{s:?} wrote invalid TOML: {e}\n{fm}"));
            assert_eq!(parsed.title, s);
            assert_eq!(parsed.tags, vec![s.to_string(), "plain".to_string()]);
            assert_eq!(parsed.assignees, vec![s.to_string()]);
            assert_eq!(parsed.blocked.as_deref(), Some(s));
        }
    }

    #[test]
    fn serialize_template_writes_valid_toml_for_awkward_strings() {
        for s in awkward_strings() {
            let tmpl = Template {
                priority: Priority::High,
                tags: vec![s.into()],
                assignees: vec![s.into(), "bob".into()],
                blocked: Some(s.into()),
                due_offset_days: None,
                body: String::new(),
            };
            let serialized = serialize_template(&tmpl);
            let (fm, _) = parse_frontmatter(&serialized).unwrap();
            let parsed: Template = toml::from_str(&fm)
                .unwrap_or_else(|e| panic!("{s:?} wrote invalid TOML: {e}\n{fm}"));
            assert_eq!(parsed.tags, vec![s.to_string()]);
            assert_eq!(parsed.assignees, vec![s.to_string(), "bob".to_string()]);
            assert_eq!(parsed.blocked.as_deref(), Some(s));
        }
    }

    #[test]
    fn toml_string_writes_visible_chars_literally() {
        assert_eq!(toml_string("\u{26a0}\u{fe0f}"), "\"\u{26a0}\u{fe0f}\"");
        assert_eq!(toml_string("a\u{1b}b\u{7f}\0"), "\"a\\u001Bb\\u007F\\u0000\"");
        assert_eq!(toml_string("\u{8}\t\n\u{c}\r"), "\"\\b\\t\\n\\f\\r\"");
    }

    #[test]
    fn card_with_emoji_title_survives_the_next_save() {
        // What `kando add "Fix ⚠️ warning"` then `kando add x` does. The first
        // card has to be read back for the second save to keep it.
        let (_dir, kando_dir) = board_with_one_card("Fix \u{26a0}\u{fe0f} warning");
        let mut board = load_board(&kando_dir).unwrap();
        assert_eq!(board.columns[0].cards.len(), 1);
        let id = board.next_card_id();
        board.columns[0].cards.push(Card::new(id, "x".into()));
        save_board(&kando_dir, &board).unwrap();

        let (reloaded, skipped) = load_board_report(&kando_dir).unwrap();
        assert!(skipped.is_empty(), "{skipped:?}");
        let mut titles: Vec<&str> = reloaded.columns[0].cards.iter().map(|c| c.title.as_str()).collect();
        titles.sort();
        assert_eq!(titles, vec!["Fix \u{26a0}\u{fe0f} warning", "x"]);
    }

    #[test]
    fn save_and_load_board_round_trips_awkward_strings() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let mut board = load_board(&kando_dir).unwrap();
        for s in awkward_strings() {
            let id = board.next_card_id();
            let mut card = Card::new(id, s.into());
            card.tags = vec![s.into()];
            card.assignees = vec![s.into()];
            card.blocked = Some(s.into());
            board.columns[0].cards.push(card);
        }
        save_board(&kando_dir, &board).unwrap();

        let (reloaded, skipped) = load_board_report(&kando_dir).unwrap();
        assert!(skipped.is_empty(), "{skipped:?}");
        assert_eq!(reloaded.columns[0].cards.len(), awkward_strings().len());
        for card in &reloaded.columns[0].cards {
            assert_eq!(card.tags, vec![card.title.clone()]);
            assert_eq!(card.assignees, vec![card.title.clone()]);
            assert_eq!(card.blocked.as_deref(), Some(card.title.as_str()));
        }
    }

    #[test]
    fn load_card_reads_debug_escapes_written_by_older_versions() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("5.md");
        fs::write(
            &path,
            "---\nid = \"5\"\ntitle = \"Fix \u{26a0}\\u{fe0f} warning\"\ncreated = \"2025-01-01T00:00:00Z\"\nupdated = \"2025-01-01T00:00:00Z\"\ntags = [\"a\\0b\", \"\\u{1f468}\"]\n---\n",
        )
        .unwrap();
        let card = load_card(&path).unwrap();
        assert_eq!(card.title, "Fix \u{26a0}\u{fe0f} warning");
        assert_eq!(card.tags, vec!["a\0b".to_string(), "\u{1f468}".to_string()]);
    }

    #[test]
    fn legacy_card_is_rewritten_as_valid_toml_on_save() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let path = kando_dir.join("columns/backlog/1.md");
        fs::write(
            &path,
            "---\nid = \"1\"\ntitle = \"Fix \u{26a0}\\u{fe0f} warning\"\ncreated = \"2025-01-01T00:00:00Z\"\nupdated = \"2025-01-01T00:00:00Z\"\n---\n",
        )
        .unwrap();
        let board = load_board(&kando_dir).unwrap();
        save_board(&kando_dir, &board).unwrap();
        let content = fs::read_to_string(&path).unwrap();
        assert!(content.contains("title = \"Fix \u{26a0}\u{fe0f} warning\""), "{content}");
        let (fm, _) = parse_frontmatter(&content).unwrap();
        assert!(toml::from_str::<Card>(&fm).is_ok());
    }

    #[test]
    fn fix_legacy_escapes_skips_escaped_backslashes() {
        assert_eq!(fix_legacy_escapes(r#"a = "x\u{fe0f}""#).unwrap(), r#"a = "x\uFE0F""#);
        assert_eq!(fix_legacy_escapes(r#"a = "\u{1f468}""#).unwrap(), r#"a = "\U0001F468""#);
        // `\\u{41}` is a literal backslash followed by `u{41}`.
        assert_eq!(fix_legacy_escapes(r#"a = "\\u{41}\u{41}""#).unwrap(), r#"a = "\\u{41}\u0041""#);
        assert_eq!(fix_legacy_escapes(r#"a = "\\u{41}""#), None);
        // More than six hex digits is not an escape Debug ever wrote.
        assert_eq!(fix_legacy_escapes(r#"a = "\u{1234567}""#), None);
    }

    #[test]
    fn load_card_returns_original_error_when_retry_fails() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("5.md");
        fs::write(&path, "---\nid = \"5\"\ntitle = \"x\\u{fe0f}\" oops\n---\n").unwrap();
        assert!(load_card(&path).is_err());
    }

    #[test]
    fn load_template_reads_debug_escapes_written_by_older_versions() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("bug.md");
        fs::write(&path, "---\npriority = \"high\"\ntags = [\"\u{26a0}\\u{fe0f}\"]\n---\n").unwrap();
        let tmpl = load_template(&path).unwrap();
        assert_eq!(tmpl.tags, vec!["\u{26a0}\u{fe0f}".to_string()]);
    }

    #[test]
    fn card_file_with_bom_loads() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        fs::write(
            kando_dir.join("columns/backlog/1.md"),
            "\u{feff}---\nid = \"1\"\ntitle = \"Bom\"\ncreated = \"2025-01-01T00:00:00Z\"\nupdated = \"2025-01-01T00:00:00Z\"\n---\n\nBody\n",
        )
        .unwrap();
        let (board, skipped) = load_board_report(&kando_dir).unwrap();
        assert!(skipped.is_empty(), "{skipped:?}");
        assert_eq!(board.columns[0].cards[0].title, "Bom");
        assert_eq!(board.columns[0].cards[0].body, "Body");
    }

    #[test]
    fn indented_first_body_line_survives_round_trip() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let mut board = load_board(&kando_dir).unwrap();
        let mut card = Card::new("1".into(), "Code".into());
        card.body = "    fn main() {}\n    // indented\n\nText".into();
        board.columns[0].cards.push(card);
        save_board(&kando_dir, &board).unwrap();

        let path = kando_dir.join("columns/backlog/1.md");
        let first = fs::read_to_string(&path).unwrap();
        let reloaded = load_board(&kando_dir).unwrap();
        assert_eq!(reloaded.columns[0].cards[0].body, "    fn main() {}\n    // indented\n\nText");

        // Saving what was loaded must not change the file.
        save_board(&kando_dir, &reloaded).unwrap();
        assert_eq!(fs::read_to_string(&path).unwrap(), first);
    }

    #[test]
    fn parse_frontmatter_drops_leading_blank_lines_only() {
        let (_, body) = parse_frontmatter("---\nid = \"1\"\n---\n\n  \n\n  indented\nnext  \n\n").unwrap();
        assert_eq!(body, "  indented\nnext");
    }

    #[test]
    fn load_board_report_lists_unparseable_and_duplicate_files() {
        let (_dir, kando_dir) = board_with_one_card("Real");
        fs::write(kando_dir.join("columns/backlog/broken.md"), "---\nid = \n---\n").unwrap();
        write_card_file(&kando_dir, "done", "copy.md", "1", "Copy");

        let (board, skipped) = load_board_report(&kando_dir).unwrap();
        let all: Vec<&Card> = board.columns.iter().flat_map(|c| c.cards.iter()).collect();
        assert_eq!(all.len(), 1);
        assert_eq!(all[0].title, "Real");
        assert_eq!(board.columns[0].cards.len(), 1);

        assert_eq!(skipped.len(), 2, "{skipped:?}");
        let broken = skipped.iter().find(|s| s.path.ends_with("backlog/broken.md")).unwrap();
        assert!(broken.reason.contains("invalid TOML"), "{}", broken.reason);
        let dup = skipped.iter().find(|s| s.path.ends_with("done/copy.md")).unwrap();
        assert_eq!(dup.reason, "duplicate id");
    }

    #[test]
    fn duplicate_id_prefers_file_named_after_the_id() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        // "0-copy.md" sorts before "5.md" but is not named after the id.
        write_card_file(&kando_dir, "backlog", "0-copy.md", "5", "Copy");
        write_card_file(&kando_dir, "backlog", "5.md", "5", "Real");

        let (board, skipped) = load_board_report(&kando_dir).unwrap();
        assert_eq!(board.columns[0].cards.len(), 1);
        assert_eq!(board.columns[0].cards[0].title, "Real");
        assert_eq!(skipped.len(), 1);
        assert!(skipped[0].path.ends_with("0-copy.md"));
    }

    #[test]
    fn duplicate_id_with_no_named_file_keeps_first_by_name() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        write_card_file(&kando_dir, "backlog", "b.md", "x9", "Second");
        write_card_file(&kando_dir, "backlog", "a.md", "x9", "First");

        let (board, skipped) = load_board_report(&kando_dir).unwrap();
        assert_eq!(board.columns[0].cards.len(), 1);
        assert_eq!(board.columns[0].cards[0].title, "First");
        assert_eq!(skipped.len(), 1);
        assert!(skipped[0].path.ends_with("b.md"));
    }

    fn write_card_file_updated(kando_dir: &Path, col: &str, id: &str, title: &str, updated: &str) {
        let content = format!(
            "---\nid = \"{id}\"\ntitle = \"{title}\"\ncreated = \"2025-01-01T00:00:00Z\"\nupdated = \"{updated}\"\n---\n"
        );
        fs::write(kando_dir.join("columns").join(col).join(format!("{id}.md")), content).unwrap();
    }

    #[test]
    fn duplicate_id_in_two_columns_keeps_the_newer_copy() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        // What a move that was cut short leaves behind: the old file in the
        // first column and the newer one in the second.
        write_card_file_updated(&kando_dir, "backlog", "5", "Old place", "2025-01-01T00:00:00Z");
        write_card_file_updated(&kando_dir, "in-progress", "5", "New place", "2025-02-01T00:00:00Z");

        let (board, skipped) = load_board_report(&kando_dir).unwrap();
        assert!(board.columns[0].cards.is_empty());
        assert_eq!(board.columns[1].cards[0].title, "New place");
        assert_eq!(skipped.len(), 1);
        assert!(skipped[0].path.ends_with("backlog/5.md"));

        // Saving finishes the move.
        save_board(&kando_dir, &board).unwrap();
        assert!(!kando_dir.join("columns/backlog/5.md").exists());
        assert!(kando_dir.join("columns/in-progress/5.md").exists());
    }

    #[test]
    fn save_board_keeps_a_copy_newer_than_the_card_in_memory() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        write_card_file_updated(&kando_dir, "backlog", "5", "Mine", "2025-01-01T00:00:00Z");
        let board = load_board(&kando_dir).unwrap();

        // Another process moves the card and edits it after `board` was loaded.
        fs::remove_file(kando_dir.join("columns/backlog/5.md")).unwrap();
        write_card_file_updated(&kando_dir, "in-progress", "5", "Theirs", "2025-02-01T00:00:00Z");

        save_board(&kando_dir, &board).unwrap();
        let theirs = fs::read_to_string(kando_dir.join("columns/in-progress/5.md")).unwrap();
        assert!(theirs.contains("Theirs"), "the newer copy must survive a stale save");
    }

    #[test]
    fn save_board_leaves_files_it_does_not_own() {
        let (_dir, kando_dir) = board_with_one_card("Mine");
        let board = load_board(&kando_dir).unwrap();

        let col = kando_dir.join("columns/backlog");
        fs::write(col.join("broken.md"), "---\nnot toml at all\n---\n").unwrap();
        fs::write(col.join("README.md"), "# Notes about this column\n").unwrap();
        // A card another process added after `board` was loaded.
        write_card_file(&kando_dir, "backlog", "42.md", "42", "Theirs");
        // A file not named after its id, whose id is a card in another column.
        let mut other = board.clone();
        let id = other.next_card_id();
        other.columns[1].cards.push(Card::new(id.clone(), "Elsewhere".into()));
        write_card_file(&kando_dir, "backlog", "renamed.md", &id, "Renamed copy");

        save_board(&kando_dir, &board).unwrap();
        save_board(&kando_dir, &other).unwrap();

        for name in ["broken.md", "README.md", "42.md", "renamed.md", "1.md"] {
            assert!(col.join(name).exists(), "{name} was deleted");
        }
    }

    #[test]
    fn save_board_moved_card_leaves_exactly_one_file() {
        let (_dir, kando_dir) = board_with_one_card("Move me");
        let mut board = load_board(&kando_dir).unwrap();
        board.move_card(0, 0, 1);
        save_board(&kando_dir, &board).unwrap();

        assert!(!kando_dir.join("columns/backlog/1.md").exists());
        assert!(kando_dir.join("columns/in-progress/1.md").exists());
        let count: usize = board
            .columns
            .iter()
            .map(|c| sorted_md_files(&kando_dir.join("columns").join(&c.slug)).unwrap().len())
            .sum();
        assert_eq!(count, 1);
    }

    #[test]
    fn save_board_after_trash_card_leaves_no_file() {
        let (_dir, kando_dir) = board_with_one_card("Bin me");
        let mut board = load_board(&kando_dir).unwrap();
        trash_card(&kando_dir, "backlog", "1", "Bin me").unwrap();
        board.columns[0].cards.remove(0);
        save_board(&kando_dir, &board).unwrap();
        assert!(sorted_md_files(&kando_dir.join("columns/backlog")).unwrap().is_empty());
        assert!(kando_dir.join("trash/1.md").exists());
    }

    #[test]
    fn save_board_failure_keeps_moved_card_original_file() {
        let (_dir, kando_dir) = board_with_one_card("Move me");
        let mut board = load_board(&kando_dir).unwrap();
        board.move_card(0, 0, 1);
        // A later column directory that cannot be created.
        let archive = kando_dir.join("columns/archive");
        fs::remove_dir_all(&archive).unwrap();
        fs::write(&archive, "not a directory").unwrap();
        let config_before = fs::read_to_string(kando_dir.join("config.toml")).unwrap();

        assert!(save_board(&kando_dir, &board).is_err());
        assert!(kando_dir.join("columns/backlog/1.md").exists());
        assert_eq!(fs::read_to_string(kando_dir.join("config.toml")).unwrap(), config_before);
    }

    #[test]
    fn save_board_leaves_no_temp_files() {
        let (_dir, kando_dir) = board_with_one_card("Card");
        for dir in [kando_dir.clone(), kando_dir.join("columns/backlog")] {
            let names: Vec<String> = fs::read_dir(&dir)
                .unwrap()
                .map(|e| e.unwrap().file_name().to_string_lossy().to_string())
                .collect();
            assert!(!names.iter().any(|n| n.ends_with(".tmp")), "{names:?}");
        }
    }

    #[test]
    fn write_atomic_replaces_contents() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("f.md");
        fs::write(&path, "old").unwrap();
        write_atomic(&path, "new").unwrap();
        assert_eq!(fs::read_to_string(&path).unwrap(), "new");
        assert_eq!(fs::read_dir(dir.path()).unwrap().count(), 1);
    }

    #[test]
    fn write_atomic_removes_temp_file_on_failure() {
        let dir = tempfile::tempdir().unwrap();
        // Renaming a file over a non-empty directory fails.
        let target = dir.path().join("1.md");
        fs::create_dir(&target).unwrap();
        fs::write(target.join("inner"), "x").unwrap();
        assert!(write_atomic(&target, "new").is_err());
        let names: Vec<String> = fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name().to_string_lossy().to_string())
            .collect();
        assert_eq!(names, vec!["1.md".to_string()]);
    }

    #[test]
    fn load_board_moves_next_card_id_past_existing_cards() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let mut board = load_board(&kando_dir).unwrap();
        board.next_card_id = 3;
        board.columns[0].cards.push(Card::new("7".into(), "Seven".into()));
        save_board(&kando_dir, &board).unwrap();
        assert!(fs::read_to_string(kando_dir.join("config.toml")).unwrap().contains("next_card_id = 3"));

        assert_eq!(load_board(&kando_dir).unwrap().next_card_id, 8);
    }

    #[test]
    fn load_board_moves_next_card_id_past_trashed_cards() {
        let (_dir, kando_dir) = board_with_one_card("Card");
        save_trash_meta(
            &kando_dir,
            &TrashMeta {
                entries: vec![TrashEntry {
                    id: "12".into(),
                    deleted: "2025-01-01T00:00:00Z".into(),
                    from_column: "backlog".into(),
                    title: "Old".into(),
                }],
            },
        )
        .unwrap();
        assert_eq!(load_board(&kando_dir).unwrap().next_card_id, 13);
    }

    #[test]
    fn save_board_keeps_larger_next_card_id_on_disk() {
        let dir = tempfile::tempdir().unwrap();
        init_board(dir.path(), "Test", None).unwrap();
        let kando_dir = dir.path().join(".kando");
        let mut stale = load_board(&kando_dir).unwrap();
        stale.next_card_id = 3;

        let mut fresh = load_board(&kando_dir).unwrap();
        fresh.next_card_id = 9;
        save_board(&kando_dir, &fresh).unwrap();

        save_board(&kando_dir, &stale).unwrap();
        let content = fs::read_to_string(kando_dir.join("config.toml")).unwrap();
        assert!(content.contains("next_card_id = 9"), "{content}");
    }

    fn corrupt_trash_meta(kando_dir: &Path) -> Vec<u8> {
        fs::create_dir_all(kando_dir.join("trash")).unwrap();
        let bytes = b"[[entries]\nid = \"3\" this is not toml\n".to_vec();
        fs::write(trash_meta_path(kando_dir), &bytes).unwrap();
        bytes
    }

    #[test]
    fn trash_card_with_corrupt_meta_errors_and_changes_nothing() {
        let (_dir, kando_dir) = board_with_one_card("Keep me");
        let bytes = corrupt_trash_meta(&kando_dir);

        let err = trash_card(&kando_dir, "backlog", "1", "Keep me").unwrap_err();
        assert!(matches!(err, StorageError::InvalidTrashMeta { .. }), "{err:?}");
        assert_eq!(fs::read(trash_meta_path(&kando_dir)).unwrap(), bytes);
        assert!(kando_dir.join("columns/backlog/1.md").exists());
        assert!(!kando_dir.join("trash/1.md").exists());
    }

    #[test]
    fn restore_and_purge_with_corrupt_meta_error() {
        let (_dir, kando_dir) = board_with_one_card("Card");
        trash_card(&kando_dir, "backlog", "1", "Card").unwrap();
        let bytes = corrupt_trash_meta(&kando_dir);

        assert!(matches!(
            restore_card(&kando_dir, "1", "backlog"),
            Err(StorageError::InvalidTrashMeta { .. })
        ));
        assert!(kando_dir.join("trash/1.md").exists());
        assert!(matches!(purge_trash(&kando_dir, 1), Err(StorageError::InvalidTrashMeta { .. })));
        assert_eq!(fs::read(trash_meta_path(&kando_dir)).unwrap(), bytes);
        // The read-only listing still degrades to empty.
        assert!(load_trash(&kando_dir).is_empty());
    }

    #[test]
    fn restoring_a_card_whose_id_was_taken_gives_it_the_next_free_id() {
        let (_dir, kando_dir) = board_with_one_card("Original");
        trash_card(&kando_dir, "backlog", "1", "Original").unwrap();
        write_card_file(&kando_dir, "backlog", "1.md", "1", "Newer card with the same id");
        let before = fs::read_to_string(kando_dir.join("columns/backlog/1.md")).unwrap();

        assert_eq!(restore_card(&kando_dir, "1", "backlog").unwrap(), "2");

        assert_eq!(fs::read_to_string(kando_dir.join("columns/backlog/1.md")).unwrap(), before);
        assert!(!kando_dir.join("trash/1.md").exists());
        assert!(load_trash(&kando_dir).is_empty());
        let board = load_board(&kando_dir).unwrap();
        let cards: Vec<(&str, &str)> = board.columns[0]
            .cards
            .iter()
            .map(|c| (c.id.as_str(), c.title.as_str()))
            .collect();
        assert!(cards.contains(&("1", "Newer card with the same id")), "{cards:?}");
        assert!(cards.contains(&("2", "Original")), "{cards:?}");
        assert_eq!(cards.len(), 2);
        // The next new card does not get the id just handed out.
        assert_eq!(next_card_id_on_disk(&kando_dir), Some(3));
        let log = fs::read_to_string(kando_dir.join("activity.log")).unwrap();
        assert!(log.contains(r#""action":"renumber","id":"2","title":"Original","from":"1""#), "{log}");
    }

    #[test]
    fn restoring_a_card_whose_id_sits_in_another_column_renumbers_it_too() {
        let (_dir, kando_dir) = board_with_one_card("Original");
        trash_card(&kando_dir, "backlog", "1", "Original").unwrap();
        write_card_file(&kando_dir, "done", "1.md", "1", "Other card");

        assert_eq!(restore_card(&kando_dir, "1", "backlog").unwrap(), "2");
        assert!(kando_dir.join("columns/done/1.md").exists());
        assert!(kando_dir.join("columns/backlog/2.md").exists());
        assert!(!kando_dir.join("columns/backlog/1.md").exists());
    }

    #[test]
    fn restoring_a_card_whose_id_is_free_keeps_the_id() {
        let (_dir, kando_dir) = board_with_one_card("Original");
        trash_card(&kando_dir, "backlog", "1", "Original").unwrap();

        assert_eq!(restore_card(&kando_dir, "1", "backlog").unwrap(), "1");
        assert!(kando_dir.join("columns/backlog/1.md").exists());
        assert!(!kando_dir.join("activity.log").exists());
    }

    #[test]
    fn board_fingerprint_is_stable_for_an_unchanged_board() {
        let (_dir, kando_dir) = board_with_one_card("Card");
        assert_eq!(board_fingerprint(&kando_dir), board_fingerprint(&kando_dir));
        let missing = kando_dir.join("nope");
        assert_eq!(board_fingerprint(&missing), board_fingerprint(&missing));
    }

    #[test]
    fn board_fingerprint_changes_on_add_remove_and_resize() {
        let (_dir, kando_dir) = board_with_one_card("Card");
        let start = board_fingerprint(&kando_dir);

        write_card_file(&kando_dir, "done", "2.md", "2", "New");
        let added = board_fingerprint(&kando_dir);
        assert_ne!(added, start);

        fs::remove_file(kando_dir.join("columns/done/2.md")).unwrap();
        let removed = board_fingerprint(&kando_dir);
        assert_ne!(removed, added);

        let path = kando_dir.join("columns/backlog/1.md");
        let mut content = fs::read_to_string(&path).unwrap();
        content.push_str("more\n");
        fs::write(&path, content).unwrap();
        assert_ne!(board_fingerprint(&kando_dir), removed);
    }
}
