use std::collections::HashSet;
use std::env;
use std::ffi::{OsStr, OsString};
use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};
use std::sync::atomic::{AtomicBool, Ordering};

#[derive(Debug)]
pub struct SyncState {
    /// Path to the shadow clone in XDG cache.
    pub shadow_path: PathBuf,
    /// Branch to sync on.
    pub branch: String,
    /// Whether we're currently online (last git op succeeded).
    pub online: bool,
    /// Last error message from a git operation, shown in the status bar.
    pub last_error: Option<String>,
}

#[derive(Debug, PartialEq, Eq)]
pub enum SyncStatus {
    Updated,
    AlreadyUpToDate,
    Offline,
    /// Local and remote changes to the board conflict. Nothing was merged and
    /// `last_error` says so.
    Conflict,
}

/// What a push function did.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PushOutcome {
    /// New commits reached the remote.
    Pushed,
    /// There was nothing to commit and nothing waiting to be pushed.
    NothingToPush,
    /// Copying, staging, committing or pushing failed. `last_error` says why.
    Failed,
}

#[derive(Debug, thiserror::Error)]
pub enum SyncError {
    #[error("io error: {0}")]
    Io(#[from] std::io::Error),
    #[error("not a git repository")]
    NotGitRepo,
    #[error("no remote configured")]
    NoRemote,
    #[error("git command failed: {0}")]
    GitFailed(String),
    #[error("invalid sync branch name {branch:?}: {reason}")]
    InvalidBranch { branch: String, reason: String },
    /// The shadow clone could not be locked for a sync.
    #[error("{0}")]
    ShadowInUse(String),
}

const CONFLICT_MESSAGE: &str = "Local and remote changes to the board conflict. Nothing was merged.";

/// Commit message for local edits committed in the shadow before a pull.
const LOCAL_CHANGES_MESSAGE: &str = "Local changes";

/// File in the shadow's `.git` that lists, one per line, the board directories
/// that have synced with the shadow at least once. It is
/// per directory because two checkouts of one repo share a shadow, and a
/// checkout that has never synced must not push its stale board over the
/// remote one.
///
/// A new shadow starts with an empty list. A shadow with no list was cloned
/// by a version that kept none, and its board counts as synced: it has been
/// syncing with that shadow all along.
const SYNCED_MARKER: &str = "kando-synced";

/// Both sides only ever append to the activity log, so a union merge keeps
/// every line instead of conflicting on each concurrent edit.
const ACTIVITY_LOG_ATTRIBUTE: &str = ".kando/activity.log merge=union";

/// Names under `.kando/` that stay on this machine even when no ignore file
/// says so: the per-user preferences and the lock file.
const ALWAYS_LOCAL: [&str; 2] = ["local.toml", crate::board::lock::LOCK_FILE];

/// Variables that would point git at some other repository. A git hook runs
/// with these set, so kando started from one would otherwise operate on the
/// user's own repo instead of the shadow.
const SCRUBBED_GIT_ENV: [&str; 5] = [
    "GIT_DIR",
    "GIT_WORK_TREE",
    "GIT_INDEX_FILE",
    "GIT_COMMON_DIR",
    "GIT_OBJECT_DIRECTORY",
];

static INTERACTIVE: AtomicBool = AtomicBool::new(true);

/// Allow or forbid git and ssh to prompt on the terminal. On by default. The
/// TUI turns it off because a prompt under the UI cannot be answered.
pub fn set_interactive(interactive: bool) {
    INTERACTIVE.store(interactive, Ordering::Relaxed);
}

fn is_interactive() -> bool {
    INTERACTIVE.load(Ordering::Relaxed)
}

/// Check if a path is inside a git repository.
pub fn find_git_root(start: &Path) -> Option<PathBuf> {
    let mut dir = start.to_path_buf();
    loop {
        if dir.join(".git").exists() {
            return Some(dir);
        }
        if !dir.pop() {
            return None;
        }
    }
}

/// Check if the remote uses SSH and warn if no ssh-agent is running.
/// Returns true if the user should be warned.
pub fn check_ssh_agent(remote_url: &str) -> bool {
    let is_ssh = remote_url.starts_with("git@")
        || remote_url.starts_with("ssh://")
        || remote_url.contains("@") && !remote_url.starts_with("http");

    if !is_ssh {
        return false;
    }

    // Check if ssh-agent is available
    match env::var("SSH_AUTH_SOCK") {
        Ok(sock) if !sock.is_empty() => {
            // Agent socket exists, check if it has keys loaded
            let output = Command::new("ssh-add").arg("-l").output();
            match output {
                Ok(out) if out.status.success() => false, // keys loaded, all good
                _ => true,                                // no keys loaded
            }
        }
        _ => true, // no agent running
    }
}

/// Base `git` command with output pinned to the C locale.
///
/// pull() and pull_shadow() decide online/offline by matching git's own
/// messages ("Already up to date", "no tracking information"), which git
/// localizes. Every git invocation goes through here so that text stays in
/// English no matter what LANG the user happens to have set. Commands that only
/// check exit codes don't strictly need it, but routing them through the same
/// helper keeps things uniform and safe if someone later matches their output.
fn git_base() -> Command {
    git_base_with(is_interactive())
}

fn git_base_with(interactive: bool) -> Command {
    let mut cmd = Command::new("git");
    cmd.env("LC_ALL", "C");
    for var in SCRUBBED_GIT_ENV {
        cmd.env_remove(var);
    }
    if !interactive {
        cmd.env("GIT_TERMINAL_PROMPT", "0");
        cmd.env("GIT_SSH_COMMAND", "ssh -o BatchMode=yes");
    }
    cmd
}

/// Build a git Command with SSH connection multiplexing enabled.
/// This reuses a single SSH connection for multiple git operations,
/// avoiding repeated passphrase prompts within the same session.
fn git_cmd(shadow_path: &Path) -> Command {
    git_cmd_with(shadow_path, is_interactive())
}

fn git_cmd_with(shadow_path: &Path, interactive: bool) -> Command {
    let mut cmd = git_base_with(interactive);
    cmd.current_dir(shadow_path);

    // Set up SSH ControlMaster for connection reuse.
    // Socket path must be short (< 104 bytes on macOS), so use /tmp.
    let hash = djb2(&shadow_path.to_string_lossy());
    let mut ssh_cmd = format!(
        "ssh -o ControlMaster=auto -o ControlPath=/tmp/kando-ssh-{hash:016x} -o ControlPersist=600",
    );
    if !interactive {
        ssh_cmd.push_str(" -o BatchMode=yes");
    }
    cmd.env("GIT_SSH_COMMAND", ssh_cmd);

    cmd
}

/// Get the remote URL of the git repo.
pub fn get_remote_url(repo_root: &Path) -> Result<String, SyncError> {
    let output = git_base()
        .args(["remote", "get-url", "origin"])
        .current_dir(repo_root)
        .output()?;

    if !output.status.success() {
        return Err(SyncError::NoRemote);
    }

    Ok(String::from_utf8_lossy(&output.stdout).trim().to_string())
}

/// DJB2 hash. Stable across Rust versions, unlike `DefaultHasher`.
fn djb2(s: &str) -> u64 {
    let mut hash: u64 = 5381;
    for b in s.bytes() {
        hash = hash.wrapping_mul(33).wrapping_add(u64::from(b));
    }
    hash
}

/// The folder that holds every shadow clone: `KANDO_CACHE_DIR` when it is set
/// to an absolute path, otherwise `.kando` in the system cache folder.
pub(crate) fn cache_root() -> PathBuf {
    cache_root_from(env::var_os("KANDO_CACHE_DIR"), dirs::cache_dir())
}

/// Where the shadow clones live when `KANDO_CACHE_DIR` is not set. It can
/// still hold clones from before the variable was set.
pub(crate) fn default_cache_root() -> PathBuf {
    cache_root_from(None, dirs::cache_dir())
}

/// A relative path would mean a different cache in every folder, so it is
/// ignored here. The kando binary does not get this far with one. See
/// [`cache_dir_problem`].
fn cache_root_from(setting: Option<OsString>, system_cache: Option<PathBuf>) -> PathBuf {
    match setting.map(PathBuf::from) {
        Some(dir) if dir.is_absolute() => dir,
        _ => system_cache.unwrap_or_else(|| PathBuf::from("/tmp")).join(".kando"),
    }
}

/// What is wrong with `KANDO_CACHE_DIR`, or `None` when it is fine.
///
/// Unset and empty both mean "use the default". Anything else has to be an
/// absolute path. A value like `~/cache` gets here unchanged when it was
/// quoted or came from a file, since only a shell expands the `~`.
pub fn cache_dir_problem() -> Option<String> {
    cache_dir_problem_from(env::var_os("KANDO_CACHE_DIR"))
}

fn cache_dir_problem_from(setting: Option<OsString>) -> Option<String> {
    let dir = PathBuf::from(setting.filter(|value| !value.is_empty())?);
    if dir.is_absolute() {
        return None;
    }
    Some(format!("KANDO_CACHE_DIR must be an absolute path, got \"{}\"", dir.display()))
}

/// Compute a stable shadow path for a given repo based on its remote URL.
pub fn shadow_dir_for(remote_url: &str) -> PathBuf {
    let hash = djb2(remote_url);
    cache_root().join(format!("{hash:016x}"))
}

/// Reject branch names git would read as an option or refuse as a ref.
///
/// The branch is passed as a positional argument to `checkout` and `push`, so
/// this check is what keeps a name like `--force` from becoming a flag.
fn validate_branch(branch: &str) -> Result<(), SyncError> {
    let reason = if branch.is_empty() {
        Some("it is empty")
    } else if branch.starts_with('-') {
        Some("it starts with '-'")
    } else if branch.chars().any(|c| c.is_whitespace() || c.is_control()) {
        Some("it contains whitespace or control characters")
    } else if branch.contains("..") {
        Some("it contains '..'")
    } else if branch
        .chars()
        .any(|c| matches!(c, '~' | '^' | ':' | '?' | '*' | '[' | '\\'))
    {
        Some("it contains one of ~ ^ : ? * [ \\")
    } else {
        None
    };
    match reason {
        Some(reason) => Err(SyncError::InvalidBranch {
            branch: branch.to_string(),
            reason: reason.to_string(),
        }),
        None => Ok(()),
    }
}

/// Initialize or validate the shadow clone.
pub fn init_shadow(kando_dir: &Path, branch: &str) -> Result<SyncState, SyncError> {
    validate_branch(branch)?;

    // kando_dir is .kando/, repo_root is its parent
    let repo_root = kando_dir
        .parent()
        .ok_or_else(|| SyncError::Io(std::io::Error::new(std::io::ErrorKind::NotFound, "no parent")))?;

    let git_root = find_git_root(repo_root).ok_or(SyncError::NotGitRepo)?;
    let remote_url = get_remote_url(&git_root)?;
    let _shadow = crate::board::lock::lock_shadow(&shadow_dir_for(&remote_url), SHADOW_LOCK_WAIT)
        .map_err(|e| SyncError::ShadowInUse(shadow_in_use(&e)))?;
    open_shadow(&remote_url, branch)
}

/// How long the sync of a local board waits for another kando that is busy
/// in the same shadow clone.
const SHADOW_LOCK_WAIT: std::time::Duration = std::time::Duration::from_secs(10);

fn shadow_in_use(error: &crate::board::lock::LockError) -> String {
    match error {
        crate::board::lock::LockError::Busy => {
            "another kando is using the shadow clone this board syncs through".to_string()
        }
        other => format!("the shadow clone could not be locked for this sync ({other})"),
    }
}

/// Lock the shadow clone for a local board. The board's own lock does not
/// cover it: another checkout of the same repository has a board and a lock
/// of its own and syncs through the same clone. On failure `state` says why.
fn lock_shared_shadow(state: &mut SyncState) -> Option<crate::board::lock::BoardLock> {
    match crate::board::lock::lock_shadow(&state.shadow_path, SHADOW_LOCK_WAIT) {
        Ok(lock) => Some(lock),
        Err(e) => {
            record_failure(state, shadow_in_use(&e));
            None
        }
    }
}

/// Initialize a shadow clone for a git-synced board (no local `.kando/` dir needed).
///
/// Unlike `init_shadow`, this derives the repo info from the project root
/// rather than from a `.kando/` directory.
pub fn init_shadow_for_gitsync(project_root: &Path, branch: &str) -> Result<SyncState, SyncError> {
    validate_branch(branch)?;

    let git_root = find_git_root(project_root).ok_or(SyncError::NotGitRepo)?;
    let remote_url = get_remote_url(&git_root)?;
    open_shadow(&remote_url, branch)
}

/// Clone the shadow if it is missing, otherwise repair and validate it.
/// Callers must have validated `branch`.
fn open_shadow(remote_url: &str, branch: &str) -> Result<SyncState, SyncError> {
    let shadow_path = shadow_dir_for(remote_url);

    let ssh_warning = if check_ssh_agent(remote_url) {
        Some("No ssh-agent keys found. Run `ssh-add` to avoid passphrase prompts.".to_string())
    } else {
        None
    };

    if shadow_path.join(".git").exists() {
        // Older versions could leave the shadow stuck mid-rebase after a
        // conflict. Put it back on its branch before anything else.
        abort_rebase_if_in_progress(&shadow_path).map_err(SyncError::GitFailed)?;

        // Only a remote we could read and that really differs justifies
        // deleting the shadow: it may hold commits that were never pushed.
        let shadow_remote = get_remote_url(&shadow_path).map_err(|e| {
            SyncError::GitFailed(format!(
                "could not read the remote of the shadow clone at {} ({e}). \
                 It was left as it is so no unpushed work is lost.",
                shadow_path.display()
            ))
        })?;
        if shadow_remote != remote_url {
            // Remote changed, re-clone
            std::fs::remove_dir_all(&shadow_path)?;
            clone_shadow(remote_url, &shadow_path, branch)?;
        } else {
            // Ensure we're on the right branch and tracking remote
            let _ = git_cmd(&shadow_path)
                .args(["checkout", branch])
                .output();
            let _ = git_cmd(&shadow_path)
                .args(["branch", "--set-upstream-to", &format!("origin/{branch}"), branch])
                .output();
        }
    } else {
        clone_shadow(remote_url, &shadow_path, branch)?;
    }

    ensure_activity_log_union_merge(&shadow_path)?;

    Ok(SyncState {
        shadow_path,
        branch: branch.to_string(),
        online: true,
        last_error: ssh_warning,
    })
}

/// Build the clone command. `--` keeps a URL or path that starts with `-`
/// from being read as an option.
fn clone_command(remote_url: &str, shadow_path: &Path, branch: Option<&str>) -> Command {
    let mut cmd = git_base();
    cmd.arg("clone");
    if let Some(branch) = branch {
        cmd.args(["--branch", branch, "--single-branch"]);
    }
    cmd.arg("--").arg(remote_url).arg(shadow_path);
    cmd
}

fn clone_shadow(remote_url: &str, shadow_path: &Path, branch: &str) -> Result<(), SyncError> {
    std::fs::create_dir_all(shadow_path)?;

    // Try to clone with the specific branch
    let output = clone_command(remote_url, shadow_path, Some(branch)).output()?;

    if !output.status.success() {
        // Branch might not exist yet; clone default and create branch
        let _ = std::fs::remove_dir_all(shadow_path);
        std::fs::create_dir_all(shadow_path)?;

        let output = clone_command(remote_url, shadow_path, None).output()?;

        if !output.status.success() {
            return Err(SyncError::GitFailed(
                String::from_utf8_lossy(&output.stderr).to_string(),
            ));
        }

        // Create and checkout the branch
        let _ = git_base()
            .args(["checkout", "-b", branch])
            .current_dir(shadow_path)
            .output();

        // Set push upstream so first push creates the remote branch
        let _ = git_base()
            .args(["config", "push.default", "current"])
            .current_dir(shadow_path)
            .output();
    }

    std::fs::write(shadow_path.join(".git").join(SYNCED_MARKER), "")?;
    Ok(())
}

/// Add the union merge rule for the activity log to the shadow's
/// `.git/info/attributes`, unless it is already there. Nothing is committed.
fn ensure_activity_log_union_merge(shadow_path: &Path) -> std::io::Result<()> {
    let info_dir = shadow_path.join(".git").join("info");
    std::fs::create_dir_all(&info_dir)?;
    let path = info_dir.join("attributes");
    let mut content = match std::fs::read_to_string(&path) {
        Ok(s) => s,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => String::new(),
        Err(e) => return Err(e),
    };
    if content.lines().any(|l| l.trim() == ACTIVITY_LOG_ATTRIBUTE) {
        return Ok(());
    }
    if !content.is_empty() && !content.ends_with('\n') {
        content.push('\n');
    }
    content.push_str(ACTIVITY_LOG_ATTRIBUTE);
    content.push('\n');
    std::fs::write(&path, content)
}

fn rebase_in_progress(shadow_path: &Path) -> bool {
    let git_dir = shadow_path.join(".git");
    git_dir.join("rebase-merge").exists() || git_dir.join("rebase-apply").exists()
}

/// Abort a rebase left in the shadow. `Ok(true)` when one was aborted. An
/// abort also puts back whatever `--autostash` set aside.
fn abort_rebase_if_in_progress(shadow_path: &Path) -> Result<bool, String> {
    if !rebase_in_progress(shadow_path) {
        return Ok(false);
    }
    let output = git_cmd(shadow_path).args(["rebase", "--abort"]).output();
    match command_error(output, "git rebase --abort") {
        None => Ok(true),
        Some(e) => Err(e),
    }
}

/// True when the index holds unmerged entries, which is how a successful
/// pull leaves things when its autostash could not be applied again.
fn has_unmerged_paths(shadow_path: &Path) -> bool {
    match git_cmd(shadow_path).args(["ls-files", "-u"]).output() {
        Ok(out) if out.status.success() => !out.stdout.is_empty(),
        _ => false,
    }
}

/// `None` when the command ran and succeeded, otherwise a message for the user.
fn command_error(result: std::io::Result<Output>, what: &str) -> Option<String> {
    match result {
        Ok(out) if out.status.success() => None,
        Ok(out) => {
            let stderr = String::from_utf8_lossy(&out.stderr).trim().to_string();
            if stderr.is_empty() {
                Some(format!("{what} failed"))
            } else {
                Some(stderr)
            }
        }
        Err(e) => Some(format!("{what} failed: {e}")),
    }
}

fn record_failure(state: &mut SyncState, message: String) {
    state.online = false;
    state.last_error = Some(message);
}

/// The line that stands for `kando_dir` in the synced marker.
fn synced_key(kando_dir: &Path) -> String {
    kando_dir
        .canonicalize()
        .unwrap_or_else(|_| kando_dir.to_path_buf())
        .to_string_lossy()
        .into_owned()
}

fn has_synced(shadow_path: &Path, kando_dir: &Path) -> bool {
    match std::fs::read_to_string(shadow_path.join(".git").join(SYNCED_MARKER)) {
        Ok(content) => {
            let key = synced_key(kando_dir);
            content.lines().any(|l| l == key)
        }
        Err(e) => e.kind() == std::io::ErrorKind::NotFound,
    }
}

fn mark_synced(shadow_path: &Path, kando_dir: &Path) {
    let path = shadow_path.join(".git").join(SYNCED_MARKER);
    let key = synced_key(kando_dir);
    let mut content = std::fs::read_to_string(&path).unwrap_or_default();
    if content.lines().any(|l| l == key) {
        return;
    }
    content.push_str(&key);
    content.push('\n');
    let _ = std::fs::write(path, content);
}

/// Pull with rebase in the shadow, and never leave a rebase behind.
///
/// The bool is true when the shadow now matches the remote, so the board can
/// be copied out of it. It is false for every failure and for the
/// "no tracking information" fallback.
fn pull_in_shadow(state: &mut SyncState) -> (SyncStatus, bool) {
    let output = git_cmd(&state.shadow_path)
        .args(["pull", "--rebase", "--autostash"])
        .output();

    match output {
        Ok(out) if out.status.success() => {
            if has_unmerged_paths(&state.shadow_path) {
                // git reports success here, but the board files hold
                // conflict markers and the edits are kept in the stash.
                record_failure(
                    state,
                    format!(
                        "{CONFLICT_MESSAGE} Uncommitted board edits could not be put back and are kept in git stash in {}.",
                        state.shadow_path.display()
                    ),
                );
                return (SyncStatus::Conflict, false);
            }

            state.online = true;
            state.last_error = None;

            let stderr = String::from_utf8_lossy(&out.stderr);
            let stdout = String::from_utf8_lossy(&out.stdout);
            if stdout.contains("Already up to date") || stderr.contains("Already up to date") {
                (SyncStatus::AlreadyUpToDate, true)
            } else {
                (SyncStatus::Updated, true)
            }
        }
        Ok(out) => {
            let stderr = String::from_utf8_lossy(&out.stderr).trim().to_string();
            match abort_rebase_if_in_progress(&state.shadow_path) {
                Ok(true) => {
                    record_failure(state, CONFLICT_MESSAGE.to_string());
                    (SyncStatus::Conflict, false)
                }
                Err(e) => {
                    record_failure(state, format!("{CONFLICT_MESSAGE} {e}"));
                    (SyncStatus::Conflict, false)
                }
                // No tracking info means branch is new and hasn't been pushed yet, not an error
                Ok(false) if stderr.contains("no tracking information") => {
                    state.online = true;
                    state.last_error = None;
                    (SyncStatus::AlreadyUpToDate, false)
                }
                Ok(false) => {
                    record_failure(state, stderr);
                    (SyncStatus::Offline, false)
                }
            }
        }
        Err(e) => {
            record_failure(state, format!("git pull failed: {e}"));
            (SyncStatus::Offline, false)
        }
    }
}

/// Stage `.kando/` in the shadow and commit it. `Ok(true)` when a commit was
/// made, `Ok(false)` when nothing was staged. On failure `state` says why.
fn commit_staged(state: &mut SyncState, message: &str) -> Result<bool, ()> {
    let add = git_cmd(&state.shadow_path)
        .args(["add", "-A", ".kando/"])
        .output();
    if let Some(e) = command_error(add, "git add") {
        record_failure(state, e);
        return Err(());
    }

    let diff = git_cmd(&state.shadow_path)
        .args(["diff", "--cached", "--quiet"])
        .output();
    if matches!(&diff, Ok(out) if out.status.success()) {
        return Ok(false);
    }

    let commit = git_cmd(&state.shadow_path)
        .args(["commit", "-m", message])
        .output();
    if let Some(e) = command_error(commit, "git commit") {
        record_failure(state, e);
        return Err(());
    }
    Ok(true)
}

/// Mirror the working `.kando/` into the shadow and commit it there.
fn mirror_and_commit(state: &mut SyncState, kando_dir: &Path, message: &str) -> Result<bool, ()> {
    let shadow_kando = state.shadow_path.join(".kando");

    // Decide what stays local before the shadow copy, and the .gitignore in
    // it, is cleared.
    let copied = board_ignore_set(&state.shadow_path, kando_dir, &shadow_kando).and_then(|ignored| {
        // Replace shadow .kando/ with working dir version to capture deletions
        let _ = std::fs::remove_dir_all(&shadow_kando);
        copy_dir_filtered(kando_dir, &shadow_kando, "", &|rel| ignored.contains(rel))
    });
    if let Err(e) = copied {
        record_failure(state, format!("sync copy failed: {e}"));
        return Err(());
    }

    commit_staged(state, message)
}

/// True unless git says every commit on HEAD is already on a remote branch.
fn has_unpushed_commits(shadow_path: &Path) -> bool {
    let output = git_cmd(shadow_path)
        .args(["rev-list", "--count", "HEAD", "--not", "--remotes"])
        .output();
    match output {
        Ok(out) if out.status.success() => {
            String::from_utf8_lossy(&out.stdout).trim().parse::<u64>() != Ok(0)
        }
        _ => true,
    }
}

/// Push when there is something to push. That includes commits an earlier
/// push failed to send and the one `pull` makes for local edits.
fn push_if_ahead(state: &mut SyncState) -> PushOutcome {
    if !has_unpushed_commits(&state.shadow_path) {
        return PushOutcome::NothingToPush;
    }

    // -u so a branch created here gets an upstream for later pulls.
    let push = git_cmd(&state.shadow_path)
        .args(["push", "-u", "origin", &state.branch])
        .output();
    match command_error(push, "git push") {
        None => {
            state.online = true;
            state.last_error = None;
            PushOutcome::Pushed
        }
        Some(e) => {
            record_failure(state, e);
            PushOutcome::Failed
        }
    }
}

/// Pull latest changes from remote into shadow, then copy .kando/ to working dir.
///
/// If this board directory has synced before, local edits in `.kando/` are
/// first committed in the shadow so the copy back cannot throw them away. If
/// it has not, that step is skipped and the remote board wins, as it should
/// on a new machine. See `SYNCED_MARKER` for what counts as synced. Nothing
/// is copied back when the pull fails.
pub fn pull(state: &mut SyncState, kando_dir: &Path) -> SyncStatus {
    let Some(_shadow) = lock_shared_shadow(state) else {
        return SyncStatus::Offline;
    };
    if has_synced(&state.shadow_path, kando_dir)
        && mirror_and_commit(state, kando_dir, LOCAL_CHANGES_MESSAGE).is_err()
    {
        return SyncStatus::Offline;
    }

    let (status, pulled) = pull_in_shadow(state);
    if pulled {
        let shadow_kando = state.shadow_path.join(".kando");
        if shadow_kando.exists() {
            let copied = board_ignore_set(&state.shadow_path, &shadow_kando, kando_dir)
                .and_then(|ignored| {
                    copy_dir_filtered(&shadow_kando, kando_dir, "", &|rel| ignored.contains(rel))
                });
            match copied {
                Ok(()) => mark_synced(&state.shadow_path, kando_dir),
                Err(e) => state.last_error = Some(format!("sync copy failed: {e}")),
            }
        }
    }
    status
}

/// Copy .kando/ from working dir to shadow, commit, and push.
pub fn commit_and_push(state: &mut SyncState, kando_dir: &Path, message: &str) -> PushOutcome {
    let Some(_shadow) = lock_shared_shadow(state) else {
        return PushOutcome::Failed;
    };
    if mirror_and_commit(state, kando_dir, message).is_err() {
        return PushOutcome::Failed;
    }
    mark_synced(&state.shadow_path, kando_dir);
    push_if_ahead(state)
}

/// Pull latest changes in shadow (no copy to working tree, since shadow IS the data).
///
/// Board edits that were saved but never committed (a commit that failed, or
/// a crash between save and commit) are committed first. Left uncommitted they
/// would be stashed by the pull, and a stash that cannot be put back leaves
/// conflict markers in the card files.
pub fn pull_shadow(state: &mut SyncState) -> SyncStatus {
    if commit_staged(state, LOCAL_CHANGES_MESSAGE).is_err() {
        return SyncStatus::Offline;
    }
    pull_in_shadow(state).0
}

/// Commit and push changes in the shadow (shadow IS the source, no copy needed).
pub fn commit_and_push_shadow(state: &mut SyncState, message: &str) -> PushOutcome {
    if commit_staged(state, message).is_err() {
        return PushOutcome::Failed;
    }
    push_if_ahead(state)
}

/// Paths, relative to `.kando/`, that must not travel between the working
/// copy and the shadow: whatever git ignores there plus `ALWAYS_LOCAL`.
///
/// Both trees are listed so a file that exists on only one side is still
/// recognised. Ignore rules come from the shadow repository.
fn board_ignore_set(shadow_path: &Path, a: &Path, b: &Path) -> std::io::Result<HashSet<String>> {
    let mut rels = Vec::new();
    for dir in [a, b] {
        if dir.is_dir() {
            collect_rel_paths(dir, "", &mut rels)?;
        }
    }
    let mut ignored = ignored_by_git(shadow_path, &rels)?;
    ignored.extend(ALWAYS_LOCAL.iter().map(|s| s.to_string()));
    Ok(ignored)
}

fn join_rel(prefix: &str, name: &OsStr) -> String {
    if prefix.is_empty() {
        name.to_string_lossy().into_owned()
    } else {
        format!("{prefix}/{}", name.to_string_lossy())
    }
}

fn collect_rel_paths(dir: &Path, prefix: &str, out: &mut Vec<String>) -> std::io::Result<()> {
    for entry in std::fs::read_dir(dir)? {
        let entry = entry?;
        let file_type = entry.file_type()?;
        if file_type.is_symlink() {
            continue;
        }
        let rel = join_rel(prefix, &entry.file_name());
        if file_type.is_dir() {
            collect_rel_paths(&entry.path(), &rel, out)?;
            // The trailing slash lets a `dir/` pattern match even when the
            // directory only exists on the other side.
            out.push(format!("{rel}/"));
        } else {
            out.push(rel);
        }
    }
    Ok(())
}

/// Ask git which of `rels` (relative to `.kando/`) the shadow ignores.
fn ignored_by_git(shadow_path: &Path, rels: &[String]) -> std::io::Result<HashSet<String>> {
    if rels.is_empty() {
        return Ok(HashSet::new());
    }

    let mut input = Vec::new();
    for rel in rels {
        input.extend_from_slice(b".kando/");
        input.extend_from_slice(rel.as_bytes());
        input.push(0);
    }

    let mut child = git_cmd(shadow_path)
        .args(["check-ignore", "--stdin", "-z"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()?;
    // Write from another thread so a large board cannot fill both pipes and
    // deadlock against git.
    let mut stdin = child.stdin.take().expect("stdin is piped");
    let writer = std::thread::spawn(move || stdin.write_all(&input));
    let output = child.wait_with_output()?;
    writer
        .join()
        .map_err(|_| std::io::Error::other("check-ignore writer panicked"))??;

    // Exit 1 just means nothing is ignored.
    match output.status.code() {
        Some(0) | Some(1) => {}
        _ => {
            return Err(std::io::Error::other(format!(
                "git check-ignore failed: {}",
                String::from_utf8_lossy(&output.stderr).trim()
            )));
        }
    }

    Ok(output
        .stdout
        .split(|b| *b == 0)
        .filter_map(|p| p.strip_prefix(b".kando/"))
        .map(|p| String::from_utf8_lossy(p).trim_end_matches('/').to_string())
        .collect())
}

/// Public wrapper for `copy_dir_contents` for use by the migrate command.
pub fn copy_dir_contents_pub(src: &Path, dst: &Path) -> std::io::Result<()> {
    copy_dir_contents(src, dst)
}

/// Recursively copy directory contents from src to dst.
///
/// Skips symlinks and removes files/dirs in dst that don't exist in src,
/// so that deletions are propagated correctly. The board's lock file is left
/// out. It means nothing anywhere else, and Windows refuses to read it while
/// the lock is held.
fn copy_dir_contents(src: &Path, dst: &Path) -> std::io::Result<()> {
    copy_dir_filtered(src, dst, "", &|rel| rel == crate::board::lock::LOCK_FILE)
}

/// `copy_dir_contents`, except that entries whose path relative to the top
/// of the copy matches `skip` are neither copied nor deleted.
fn copy_dir_filtered(
    src: &Path,
    dst: &Path,
    prefix: &str,
    skip: &dyn Fn(&str) -> bool,
) -> std::io::Result<()> {
    if !dst.exists() {
        std::fs::create_dir_all(dst)?;
    }

    // Collect source entry names for stale-file cleanup
    let mut src_names = HashSet::new();

    for entry in std::fs::read_dir(src)? {
        let entry = entry?;
        let file_type = entry.file_type()?;

        // Skip symlinks
        if file_type.is_symlink() {
            continue;
        }

        let name = entry.file_name();
        let rel = join_rel(prefix, &name);
        if skip(&rel) {
            continue;
        }
        src_names.insert(name.clone());
        let src_path = entry.path();
        let dst_path = dst.join(&name);

        if file_type.is_dir() {
            copy_dir_filtered(&src_path, &dst_path, &rel, skip)?;
        } else {
            std::fs::copy(&src_path, &dst_path)?;
        }
    }

    // Remove stale entries in dst that no longer exist in src
    for entry in std::fs::read_dir(dst)? {
        let entry = entry?;
        let name = entry.file_name();
        if src_names.contains(&name) || skip(&join_rel(prefix, &name)) {
            continue;
        }
        let path = entry.path();
        if path.is_dir() {
            std::fs::remove_dir_all(&path)?;
        } else {
            std::fs::remove_file(&path)?;
        }
    }

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    // -----------------------------------------------------------------------
    // cache_root tests
    // -----------------------------------------------------------------------

    #[test]
    fn cache_root_is_kando_cache_dir_when_set() {
        let chosen = env::temp_dir().join("my-kando-cache");
        let system = env::temp_dir().join("system-cache");
        let root = cache_root_from(Some(chosen.clone().into_os_string()), Some(system));
        assert_eq!(root, chosen);
    }

    #[test]
    fn cache_root_defaults_to_the_system_cache_folder() {
        let system = env::temp_dir().join("system-cache");
        assert_eq!(cache_root_from(None, Some(system.clone())), system.join(".kando"));
    }

    #[test]
    fn cache_dir_problem_is_none_when_unset_empty_or_absolute() {
        let absolute = env::temp_dir().join("my-kando-cache").into_os_string();
        for setting in [None, Some(OsString::new()), Some(absolute)] {
            assert_eq!(cache_dir_problem_from(setting.clone()), None, "setting {setting:?}");
        }
    }

    #[test]
    fn cache_dir_problem_names_a_value_that_is_not_absolute() {
        for setting in ["~/cache", "cache", "./cache", "../cache", "$HOME/cache"] {
            let problem = cache_dir_problem_from(Some(OsString::from(setting)));
            let expected = format!("KANDO_CACHE_DIR must be an absolute path, got \"{setting}\"");
            assert_eq!(problem, Some(expected));
        }
    }

    /// On Windows an absolute path starts with a drive or a server.
    #[cfg(windows)]
    #[test]
    fn cache_dir_problem_goes_by_what_windows_calls_absolute() {
        for setting in [r"C:\cache", "C:/cache", r"\\server\share\cache"] {
            assert_eq!(cache_dir_problem_from(Some(OsString::from(setting))), None, "setting {setting:?}");
        }
        for setting in [r"\cache", "/cache", "C:cache", r"~\cache", r"%LOCALAPPDATA%\cache"] {
            assert!(cache_dir_problem_from(Some(OsString::from(setting))).is_some(), "setting {setting:?}");
        }
    }

    #[test]
    fn cache_root_ignores_an_empty_or_relative_setting() {
        let system = env::temp_dir().join("system-cache");
        for setting in ["", "cache", "./cache", "../cache"] {
            let root = cache_root_from(Some(OsString::from(setting)), Some(system.clone()));
            assert_eq!(root, system.join(".kando"), "setting {setting:?}");
        }
    }

    // -----------------------------------------------------------------------
    // find_git_root tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_find_git_root_at_root() {
        let dir = tempfile::tempdir().unwrap();
        fs::create_dir(dir.path().join(".git")).unwrap();
        let result = find_git_root(dir.path());
        assert_eq!(result, Some(dir.path().to_path_buf()));
    }

    #[test]
    fn test_find_git_root_nested() {
        let dir = tempfile::tempdir().unwrap();
        fs::create_dir(dir.path().join(".git")).unwrap();
        let nested = dir.path().join("src/deep/nested");
        fs::create_dir_all(&nested).unwrap();
        let result = find_git_root(&nested);
        assert_eq!(result, Some(dir.path().to_path_buf()));
    }

    #[test]
    fn test_find_git_root_not_found() {
        let dir = tempfile::tempdir().unwrap();
        // No .git directory created
        let result = find_git_root(dir.path());
        assert!(result.is_none());
    }

    // -----------------------------------------------------------------------
    // djb2 tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_djb2_deterministic() {
        let url = "git@github.com:user/repo.git";
        assert_eq!(djb2(url), djb2(url));
    }

    #[test]
    fn test_djb2_different_inputs() {
        assert_ne!(djb2("repo-a"), djb2("repo-b"));
    }

    #[test]
    fn test_djb2_empty_string() {
        // Should not panic, returns the initial value
        assert_eq!(djb2(""), 5381);
    }

    #[test]
    fn test_djb2_known_value() {
        // Pin a known value to catch accidental algorithm changes
        assert_eq!(djb2("git@github.com:user/repo.git"), 5107748758901446025);
    }

    // -----------------------------------------------------------------------
    // shadow_dir_for tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_shadow_dir_deterministic() {
        let url = "git@github.com:user/repo.git";
        assert_eq!(shadow_dir_for(url), shadow_dir_for(url));
    }

    #[test]
    fn test_shadow_dir_different_urls() {
        let a = shadow_dir_for("git@github.com:user/repo-a.git");
        let b = shadow_dir_for("git@github.com:user/repo-b.git");
        assert_ne!(a, b);
    }

    #[test]
    fn test_shadow_dir_uses_kando_subdir() {
        let path = shadow_dir_for("git@github.com:user/repo.git");
        // Should be under <cache_dir>/.kando/<hash>
        let parent = path.parent().unwrap();
        assert_eq!(parent.file_name().unwrap(), ".kando");
    }

    // -----------------------------------------------------------------------
    // check_ssh_agent tests (URL classification only)
    // -----------------------------------------------------------------------

    #[test]
    fn test_check_ssh_agent_https_url() {
        // HTTPS URLs should never warn
        assert!(!check_ssh_agent("https://github.com/user/repo.git"));
    }

    #[test]
    fn test_check_ssh_agent_http_url() {
        assert!(!check_ssh_agent("http://github.com/user/repo.git"));
    }

    // Note: SSH URL tests depend on the environment (SSH_AUTH_SOCK),
    // so we only test the URL classification above.

    fn lc_all_of(cmd: &Command) -> Option<String> {
        cmd.get_envs()
            .find(|(k, _)| *k == std::ffi::OsStr::new("LC_ALL"))
            .and_then(|(_, v)| v)
            .map(|v| v.to_string_lossy().into_owned())
    }

    #[test]
    fn git_base_pins_c_locale() {
        // pull()/pull_shadow() match git's English output to detect offline and
        // new-branch states, so every git command must force LC_ALL=C regardless
        // of the caller's locale. If this env drops off, offline detection
        // breaks silently on localized machines.
        assert_eq!(lc_all_of(&git_base()).as_deref(), Some("C"));
    }

    #[test]
    fn git_cmd_inherits_c_locale() {
        // git_cmd builds on git_base, so the shadow-repo commands that do the
        // string matching get the pinned locale too.
        let cmd = git_cmd(Path::new("/tmp/kando-test-shadow"));
        assert_eq!(lc_all_of(&cmd).as_deref(), Some("C"));
    }

    /// The value a command sets for `key`: `None` if it leaves the variable
    /// alone, `Some(None)` if it removes it, `Some(Some(v))` if it sets it.
    fn env_of(cmd: &Command, key: &str) -> Option<Option<String>> {
        cmd.get_envs()
            .find(|(k, _)| *k == std::ffi::OsStr::new(key))
            .map(|(_, v)| v.map(|v| v.to_string_lossy().into_owned()))
    }

    #[test]
    fn git_commands_drop_variables_that_redirect_git() {
        let path = Path::new("/tmp/kando-test-shadow");
        for cmd in [git_base_with(true), git_cmd_with(path, true), git_cmd_with(path, false)] {
            for var in SCRUBBED_GIT_ENV {
                assert_eq!(env_of(&cmd, var), Some(None), "{var} is not removed");
            }
        }
    }

    #[test]
    fn interactive_git_commands_may_prompt() {
        let cmd = git_cmd_with(Path::new("/tmp/kando-test-shadow"), true);
        assert_eq!(env_of(&cmd, "GIT_TERMINAL_PROMPT"), None);
        let ssh = env_of(&cmd, "GIT_SSH_COMMAND").flatten().unwrap();
        assert!(!ssh.contains("BatchMode"), "{ssh}");
        assert_eq!(env_of(&git_base_with(true), "GIT_SSH_COMMAND"), None);
    }

    #[test]
    fn non_interactive_git_commands_never_prompt() {
        let cmd = git_cmd_with(Path::new("/tmp/kando-test-shadow"), false);
        assert_eq!(env_of(&cmd, "GIT_TERMINAL_PROMPT"), Some(Some("0".into())));
        let ssh = env_of(&cmd, "GIT_SSH_COMMAND").flatten().unwrap();
        assert!(ssh.contains("-o BatchMode=yes"), "{ssh}");
        assert!(ssh.contains("ControlMaster=auto"), "{ssh}");

        let base = git_base_with(false);
        assert_eq!(env_of(&base, "GIT_TERMINAL_PROMPT"), Some(Some("0".into())));
        assert_eq!(
            env_of(&base, "GIT_SSH_COMMAND"),
            Some(Some("ssh -o BatchMode=yes".into()))
        );
    }

    #[test]
    fn set_interactive_flips_the_default() {
        assert!(is_interactive(), "prompts must be allowed by default");
        set_interactive(false);
        let off = is_interactive();
        set_interactive(true);
        assert!(!off);
        assert!(is_interactive());
    }

    #[test]
    fn clone_puts_a_separator_before_url_and_path() {
        let cmd = clone_command("--upload-pack=touch pwned", Path::new("/tmp/shadow"), Some("kando"));
        let args: Vec<String> = cmd.get_args().map(|a| a.to_string_lossy().into_owned()).collect();
        assert_eq!(
            args,
            ["clone", "--branch", "kando", "--single-branch", "--", "--upload-pack=touch pwned", "/tmp/shadow"]
        );

        let cmd = clone_command("-u", Path::new("/tmp/shadow"), None);
        let args: Vec<String> = cmd.get_args().map(|a| a.to_string_lossy().into_owned()).collect();
        assert_eq!(args, ["clone", "--", "-u", "/tmp/shadow"]);
    }

    #[test]
    fn branch_names_that_look_like_options_are_rejected() {
        for bad in [
            "--force", "-f", "a b", "", "a\tb", "a\nb", "a..b", "a~1", "a^", "a:b", "a?", "a*", "a[b",
            "a\\b", "a\u{7f}",
        ] {
            assert!(
                matches!(validate_branch(bad), Err(SyncError::InvalidBranch { .. })),
                "{bad:?} was accepted"
            );
        }
    }

    #[test]
    fn ordinary_branch_names_are_accepted() {
        for good in ["kando", "feature/board", "team-board_2", "v1.2"] {
            assert!(validate_branch(good).is_ok(), "{good:?} was rejected");
        }
    }

    #[test]
    fn union_merge_rule_is_added_once() {
        let dir = tempfile::tempdir().unwrap();
        fs::create_dir_all(dir.path().join(".git/info")).unwrap();
        let attrs = dir.path().join(".git/info/attributes");
        fs::write(&attrs, "*.png binary").unwrap();

        ensure_activity_log_union_merge(dir.path()).unwrap();
        ensure_activity_log_union_merge(dir.path()).unwrap();

        assert_eq!(
            fs::read_to_string(&attrs).unwrap(),
            "*.png binary\n.kando/activity.log merge=union\n"
        );
    }

    #[test]
    fn union_merge_rule_creates_the_info_dir() {
        let dir = tempfile::tempdir().unwrap();
        fs::create_dir(dir.path().join(".git")).unwrap();
        ensure_activity_log_union_merge(dir.path()).unwrap();
        assert_eq!(
            fs::read_to_string(dir.path().join(".git/info/attributes")).unwrap(),
            ".kando/activity.log merge=union\n"
        );
    }

    #[test]
    fn filtered_copy_neither_copies_nor_deletes_skipped_paths() {
        let dir = tempfile::tempdir().unwrap();
        let src = dir.path().join("src");
        let dst = dir.path().join("dst");
        fs::create_dir_all(src.join("sub")).unwrap();
        fs::create_dir_all(dst.join("sub")).unwrap();
        fs::write(src.join("card.md"), "card").unwrap();
        fs::write(src.join("local.toml"), "from src").unwrap();
        fs::write(dst.join("local.toml"), "from dst").unwrap();
        fs::write(dst.join("sub/keep.txt"), "mine").unwrap();
        fs::write(dst.join("stale.md"), "old").unwrap();

        copy_dir_filtered(&src, &dst, "", &|rel| rel == "local.toml" || rel == "sub/keep.txt").unwrap();

        assert_eq!(fs::read_to_string(dst.join("card.md")).unwrap(), "card");
        assert_eq!(fs::read_to_string(dst.join("local.toml")).unwrap(), "from dst");
        assert_eq!(fs::read_to_string(dst.join("sub/keep.txt")).unwrap(), "mine");
        assert!(!dst.join("stale.md").exists());
    }

    // -----------------------------------------------------------------------
    // copy_dir_contents tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_copy_basic_files() {
        let dir = tempfile::tempdir().unwrap();
        let src = dir.path().join("src");
        let dst = dir.path().join("dst");
        fs::create_dir(&src).unwrap();

        fs::write(src.join("a.txt"), "hello").unwrap();
        fs::write(src.join("b.txt"), "world").unwrap();

        copy_dir_contents(&src, &dst).unwrap();

        assert_eq!(fs::read_to_string(dst.join("a.txt")).unwrap(), "hello");
        assert_eq!(fs::read_to_string(dst.join("b.txt")).unwrap(), "world");
    }

    #[test]
    fn test_copy_nested_dirs() {
        let dir = tempfile::tempdir().unwrap();
        let src = dir.path().join("src");
        let dst = dir.path().join("dst");
        let sub = src.join("sub");
        fs::create_dir_all(&sub).unwrap();

        fs::write(src.join("top.txt"), "top").unwrap();
        fs::write(sub.join("deep.txt"), "deep").unwrap();

        copy_dir_contents(&src, &dst).unwrap();

        assert_eq!(fs::read_to_string(dst.join("top.txt")).unwrap(), "top");
        assert_eq!(fs::read_to_string(dst.join("sub/deep.txt")).unwrap(), "deep");
    }

    #[test]
    fn test_copy_creates_dst_if_missing() {
        let dir = tempfile::tempdir().unwrap();
        let src = dir.path().join("src");
        let dst = dir.path().join("nonexistent/deep/dst");
        fs::create_dir(&src).unwrap();
        fs::write(src.join("f.txt"), "data").unwrap();

        copy_dir_contents(&src, &dst).unwrap();

        assert!(dst.exists());
        assert_eq!(fs::read_to_string(dst.join("f.txt")).unwrap(), "data");
    }

    #[test]
    fn test_copy_removes_stale_files() {
        let dir = tempfile::tempdir().unwrap();
        let src = dir.path().join("src");
        let dst = dir.path().join("dst");
        fs::create_dir_all(&src).unwrap();
        fs::create_dir_all(&dst).unwrap();

        // Put a file in src and dst
        fs::write(src.join("keep.txt"), "keep").unwrap();
        // Put a stale file only in dst
        fs::write(dst.join("stale.txt"), "old").unwrap();

        copy_dir_contents(&src, &dst).unwrap();

        assert!(dst.join("keep.txt").exists());
        assert!(!dst.join("stale.txt").exists(), "stale file should be removed");
    }

    #[test]
    fn test_copy_removes_stale_dirs() {
        let dir = tempfile::tempdir().unwrap();
        let src = dir.path().join("src");
        let dst = dir.path().join("dst");
        fs::create_dir_all(&src).unwrap();
        fs::create_dir_all(dst.join("stale_dir")).unwrap();
        fs::write(dst.join("stale_dir/f.txt"), "old").unwrap();

        fs::write(src.join("keep.txt"), "keep").unwrap();

        copy_dir_contents(&src, &dst).unwrap();

        assert!(dst.join("keep.txt").exists());
        assert!(!dst.join("stale_dir").exists(), "stale dir should be removed");
    }

    #[test]
    fn test_copy_overwrites_existing_files() {
        let dir = tempfile::tempdir().unwrap();
        let src = dir.path().join("src");
        let dst = dir.path().join("dst");
        fs::create_dir_all(&src).unwrap();
        fs::create_dir_all(&dst).unwrap();

        fs::write(src.join("f.txt"), "new content").unwrap();
        fs::write(dst.join("f.txt"), "old content").unwrap();

        copy_dir_contents(&src, &dst).unwrap();

        assert_eq!(fs::read_to_string(dst.join("f.txt")).unwrap(), "new content");
    }

    #[cfg(unix)]
    #[test]
    fn test_copy_skips_symlinks() {
        use std::os::unix::fs as unix_fs;

        let dir = tempfile::tempdir().unwrap();
        let src = dir.path().join("src");
        let dst = dir.path().join("dst");
        fs::create_dir(&src).unwrap();

        fs::write(src.join("real.txt"), "real").unwrap();
        unix_fs::symlink(src.join("real.txt"), src.join("link.txt")).unwrap();

        copy_dir_contents(&src, &dst).unwrap();

        assert!(dst.join("real.txt").exists());
        assert!(!dst.join("link.txt").exists(), "symlink should be skipped");
    }

    #[test]
    fn test_copy_empty_src() {
        let dir = tempfile::tempdir().unwrap();
        let src = dir.path().join("src");
        let dst = dir.path().join("dst");
        fs::create_dir(&src).unwrap();

        copy_dir_contents(&src, &dst).unwrap();

        assert!(dst.exists());
        // dst should be empty
        let entries: Vec<_> = fs::read_dir(&dst).unwrap().collect();
        assert!(entries.is_empty());
    }

    #[test]
    fn test_copy_cleans_dst_fully_when_src_empty() {
        let dir = tempfile::tempdir().unwrap();
        let src = dir.path().join("src");
        let dst = dir.path().join("dst");
        fs::create_dir(&src).unwrap();
        fs::create_dir_all(&dst).unwrap();
        fs::write(dst.join("leftover.txt"), "old").unwrap();

        copy_dir_contents(&src, &dst).unwrap();

        assert!(!dst.join("leftover.txt").exists(), "leftover should be cleaned");
    }
}
