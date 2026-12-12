use std::collections::HashSet;
use std::env;
use std::ffi::{OsStr, OsString};
use std::io::{IsTerminal, Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Output, Stdio};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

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
    /// How long a command that talks to the remote may go without a word
    /// from it. `None` means as long as it takes. See [`network_limit`].
    pub network_limit: Option<Duration>,
    /// The same for a push. The TUI sets a shorter one, see
    /// [`limit_for_saves`].
    pub push_limit: Option<Duration>,
    /// When a command last gave up on the remote. The remote is left alone
    /// for a while after that.
    pub gave_up_at: Option<Instant>,
    /// Cards a pull gave a new id, see [`Renumbered`]. Whoever tells the
    /// user about them takes them out.
    pub renumbered: Vec<Renumbered>,
}

/// A card that got a new id during a pull, because a card with its old id
/// had reached the remote first.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Renumbered {
    pub from: String,
    pub to: String,
    pub title: String,
}

/// One sentence that tells the user which of their cards have a new id, or
/// `None` when there are none.
pub fn renumbered_notice(cards: &[Renumbered]) -> Option<String> {
    let name = |c: &Renumbered| format!("your card {} \"{}\" is now card {}", c.from, c.title, c.to);
    let (mut list, reason) = match cards {
        [] => return None,
        [one] => (name(one), format!("the remote already had a card {}", one.from)),
        many => {
            let names: Vec<String> = many.iter().map(name).collect();
            let (last, rest) = names.split_last().expect("more than one card");
            (
                format!("{} and {last}", rest.join(", ")),
                "the remote already had cards with those ids".to_string(),
            )
        }
    };
    list.replace_range(..1, "Y");
    Some(format!("{list}, because {reason}."))
}

/// The same in a few words, for places with one short line to spare.
pub fn renumbered_short_notice(cards: &[Renumbered]) -> Option<String> {
    if cards.is_empty() {
        return None;
    }
    let pairs: Vec<String> = cards.iter().map(|c| format!("{} to {}", c.from, c.to)).collect();
    Some(format!("Renumbered: {}", pairs.join(", ")))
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
    #[error(
        "the clone kando keeps for this remote is on branch '{have}', so it cannot be used for branch '{want}'. \
         kando keeps one board for each remote on a machine."
    )]
    WrongBranch { have: String, want: String },
    #[error("git command failed: {0}")]
    GitFailed(String),
    #[error("invalid sync branch name {branch:?}: {reason}")]
    InvalidBranch { branch: String, reason: String },
    /// The shadow clone could not be locked for a sync.
    #[error("{0}")]
    ShadowInUse(String),
}

const CONFLICT_MESSAGE: &str = "Local and remote changes to the board conflict. Nothing was merged.";

/// How long kando waits for a remote that says nothing, unless
/// `KANDO_NETWORK_TIMEOUT` says otherwise.
const DEFAULT_NETWORK_TIMEOUT: Duration = Duration::from_secs(10);

/// After giving up on the remote, how long until it is tried again. Without
/// this every save in the TUI would sit out the full wait for as long as the
/// remote stays silent.
const RETRY_REMOTE_AFTER: Duration = Duration::from_secs(60);

/// The longest wait `KANDO_NETWORK_TIMEOUT` can ask for, one day in seconds.
const LONGEST_NETWORK_TIMEOUT: f64 = 86_400.0;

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

/// How long to wait for a remote that says nothing: `KANDO_NETWORK_TIMEOUT`
/// in seconds, or ten seconds when it is not set. `None` means as long as it
/// takes, which is what a setting of `0` asks for.
pub fn network_timeout() -> Option<Duration> {
    network_timeout_from(env::var_os("KANDO_NETWORK_TIMEOUT")).unwrap_or(Some(DEFAULT_NETWORK_TIMEOUT))
}

/// What is wrong with `KANDO_NETWORK_TIMEOUT`, or `None` when it is fine.
pub fn network_timeout_problem() -> Option<String> {
    network_timeout_from(env::var_os("KANDO_NETWORK_TIMEOUT")).err()
}

fn network_timeout_from(setting: Option<OsString>) -> Result<Option<Duration>, String> {
    let Some(setting) = setting.filter(|value| !value.is_empty()) else {
        return Ok(Some(DEFAULT_NETWORK_TIMEOUT));
    };
    let seconds = setting.to_str().and_then(|text| text.trim().parse::<f64>().ok());
    match seconds {
        Some(seconds) if (0.0..=LONGEST_NETWORK_TIMEOUT).contains(&seconds) => {
            Ok((seconds > 0.0).then(|| Duration::from_secs_f64(seconds)))
        }
        _ => Err(format!(
            "KANDO_NETWORK_TIMEOUT must be a number of seconds from 0 to {LONGEST_NETWORK_TIMEOUT}, got \"{}\"",
            setting.to_string_lossy()
        )),
    }
}

/// How many times [`network_timeout`] a command waits when a person runs it
/// at a terminal: thirty seconds for the usual ten.
const AT_A_TERMINAL: u32 = 3;

/// The part of [`network_timeout`] that a save in the TUI waits: three
/// seconds of the usual ten.
const FOR_A_SAVE: f64 = 0.3;

/// The limit for a git command started right now: [`network_timeout`], or
/// three times that when a person runs the command at a terminal.
///
/// git and ssh may ask for a passphrase or a password there. They ask on the
/// terminal, where kando cannot see it, so someone typing looks just like a
/// remote that says nothing. A person needs more time than a remote does.
/// That can only happen when prompts are allowed and there is a terminal to
/// ask on.
/// The TUI allows no prompts, and when stdin is not a terminal there is
/// nobody to answer one.
pub fn network_limit() -> Option<Duration> {
    network_limit_when(is_interactive() && std::io::stdin().is_terminal(), network_timeout())
}

fn network_limit_when(may_prompt: bool, timeout: Option<Duration>) -> Option<Duration> {
    timeout.map(|timeout| if may_prompt { timeout * AT_A_TERMINAL } else { timeout })
}

/// The limit for the push that follows a save in the TUI, made from the limit
/// for everything else. The screen stands still until that push is done, so
/// it gets much less time. A push that is given up on loses nothing: the
/// change is committed and goes out with the next push that gets through.
pub fn limit_for_saves(limit: Option<Duration>) -> Option<Duration> {
    limit.map(|limit| limit.mul_f64(FOR_A_SAVE))
}

/// Run a git command that talks to the remote.
///
/// With a limit, the command is stopped once it has printed nothing for that
/// long, and the error is of kind `TimedOut`. Most git commands print nothing
/// until they are done, so for them the limit is on the whole run. A clone
/// with `--progress` keeps printing while data arrives, so a big one that is
/// still moving is left alone.
pub fn run_network_git(cmd: &mut Command, limit: Option<Duration>) -> std::io::Result<Output> {
    if limit.is_none() {
        return cmd.output();
    }
    run_watched(cmd, limit, false)
}

/// Run a command and watch what it prints. With `show`, what it writes to
/// stderr is passed on to ours as it comes, so a person sees git's progress.
fn run_watched(cmd: &mut Command, limit: Option<Duration>, show: bool) -> std::io::Result<Output> {
    let mut child = cmd
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()?;
    let heard = Arc::new(Mutex::new(Instant::now()));
    let stdout = collect_output(child.stdout.take().expect("stdout is piped"), Arc::clone(&heard), false);
    let stderr = collect_output(child.stderr.take().expect("stderr is piped"), Arc::clone(&heard), show);

    loop {
        if let Some(status) = child.try_wait()? {
            return Ok(Output {
                status,
                stdout: stdout.join().unwrap_or_default(),
                stderr: stderr.join().unwrap_or_default(),
            });
        }
        let silent_for = heard.lock().map(|at| at.elapsed()).unwrap_or_default();
        if let Some(limit) = limit.filter(|limit| silent_for >= *limit) {
            // The readers are left behind on purpose. A helper that git
            // started, ssh for one, may keep the pipes open long after git
            // itself is gone.
            stop(&mut child);
            return Err(std::io::Error::new(std::io::ErrorKind::TimedOut, gave_up_message(limit)));
        }
        std::thread::sleep(Duration::from_millis(10));
    }
}

/// Read everything `from` has to say, noting the time whenever something
/// arrives. With `show` it is also written to stderr right away.
fn collect_output(
    mut from: impl Read + Send + 'static,
    heard: Arc<Mutex<Instant>>,
    show: bool,
) -> std::thread::JoinHandle<Vec<u8>> {
    std::thread::spawn(move || {
        let mut all = Vec::new();
        let mut buf = [0u8; 4096];
        loop {
            match from.read(&mut buf) {
                Ok(0) | Err(_) => break,
                Ok(n) => {
                    all.extend_from_slice(&buf[..n]);
                    if show {
                        let mut ours = std::io::stderr();
                        let _ = ours.write_all(&buf[..n]);
                        let _ = ours.flush();
                    }
                    if let Ok(mut at) = heard.lock() {
                        *at = Instant::now();
                    }
                }
            }
        }
        all
    })
}

/// Stop a git command that got no answer.
fn stop(child: &mut Child) {
    // Asked nicely first where that is possible. git then removes its lock
    // files on the way out, which it cannot do when it is killed outright.
    #[cfg(unix)]
    {
        use rustix::process::{Pid, Signal, kill_process};
        if kill_process(Pid::from_child(child), Signal::TERM).is_ok() {
            let give_up = Instant::now() + Duration::from_secs(2);
            while Instant::now() < give_up {
                if matches!(child.try_wait(), Ok(Some(_))) {
                    return;
                }
                std::thread::sleep(Duration::from_millis(10));
            }
        }
    }
    // On Windows `git` is a small program that starts the real one. Killing
    // only the first leaves the second running, still holding whatever it
    // was given to write to, so the whole tree is taken down.
    #[cfg(windows)]
    {
        let _ = Command::new("taskkill")
            .args(["/T", "/F", "/PID", &child.id().to_string()])
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .status();
    }
    let _ = child.kill();
    let _ = child.wait();
}

fn gave_up_message(limit: Duration) -> String {
    let seconds = limit.as_secs_f64();
    let unit = if seconds == 1.0 { "second" } else { "seconds" };
    format!("gave up waiting for the remote after {seconds} {unit} (see KANDO_NETWORK_TIMEOUT)")
}

fn gave_up(result: &std::io::Result<Output>) -> bool {
    matches!(result, Err(e) if e.kind() == std::io::ErrorKind::TimedOut)
}

/// True shortly after a command gave up on the remote. See `RETRY_REMOTE_AFTER`.
fn remote_is_left_alone(state: &SyncState) -> bool {
    state.gave_up_at.is_some_and(|at| at.elapsed() < RETRY_REMOTE_AFTER)
}

/// ssh options that make a dead connection show itself in about as long as
/// the network timeout. Pulls and pushes get them at a terminal too, where
/// the limit is longer. Without them a shared connection that died while the
/// computer slept would hang every command that tries to use it.
fn ssh_timeout_options(timeout: Option<Duration>) -> String {
    let Some(timeout) = timeout else {
        return String::new();
    };
    let seconds = timeout.as_secs_f64().ceil().max(1.0) as u64;
    let alive_every = seconds.div_ceil(2);
    format!(" -o ConnectTimeout={seconds} -o ServerAliveInterval={alive_every} -o ServerAliveCountMax=2")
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
        cmd.env(
            "GIT_SSH_COMMAND",
            format!("ssh -o BatchMode=yes{}", ssh_timeout_options(network_timeout())),
        );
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
    ssh_cmd.push_str(&ssh_timeout_options(network_timeout()));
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

/// Initialize or validate the shadow clone for a board in the working tree
/// that syncs to a branch, the way kando 1.x did it.
///
/// Such boards are no longer synced. This, [`pull`] and [`commit_and_push`]
/// are kept for `kando migrate`, which syncs the board one last time before
/// it moves it.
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
    let network_limit = network_limit();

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
            clone_shadow(remote_url, &shadow_path, branch, network_limit)?;
        } else {
            // Ensure we're on the right branch and tracking remote
            let _ = git_cmd(&shadow_path)
                .args(["checkout", branch])
                .output();
            let _ = git_cmd(&shadow_path)
                .args(["branch", "--set-upstream-to", &format!("origin/{branch}"), branch])
                .output();
            // The checkout fails when the shadow holds another board's
            // branch. Going on would commit this board onto that one.
            if let Some(have) = current_branch(&shadow_path).filter(|have| have != branch) {
                return Err(SyncError::WrongBranch { have, want: branch.to_string() });
            }
        }
    } else {
        clone_shadow(remote_url, &shadow_path, branch, network_limit)?;
    }

    ensure_activity_log_union_merge(&shadow_path)?;

    Ok(SyncState {
        shadow_path,
        branch: branch.to_string(),
        online: true,
        last_error: ssh_warning,
        network_limit,
        push_limit: network_limit,
        gave_up_at: None,
        renumbered: Vec::new(),
    })
}

/// Build the clone command. `--` keeps a URL or path that starts with `-`
/// from being read as an option. With `progress` the clone reports how far
/// it is, which is what tells a slow clone from a silent remote.
fn clone_command(remote_url: &str, shadow_path: &Path, branch: Option<&str>, progress: bool) -> Command {
    let mut cmd = git_base();
    cmd.arg("clone");
    if progress {
        cmd.arg("--progress");
    }
    if let Some(branch) = branch {
        cmd.args(["--branch", branch, "--single-branch"]);
    }
    cmd.arg("--").arg(remote_url).arg(shadow_path);
    cmd
}

/// Run a clone of `branch` alone, or of the whole repository when none is
/// given. It reports progress,
/// so that only a clone that has stopped moving counts as silent. With `show`
/// the person at the terminal gets to see that progress.
fn run_clone(
    remote_url: &str,
    shadow_path: &Path,
    branch: Option<&str>,
    limit: Option<Duration>,
    show: bool,
) -> Result<Output, SyncError> {
    let mut cmd = clone_command(remote_url, shadow_path, branch, true);
    run_watched(&mut cmd, limit, show).map_err(|e| {
        if e.kind() == std::io::ErrorKind::TimedOut {
            // Whatever was cloned so far is no use, and a later run must not
            // take it for a finished clone.
            let _ = std::fs::remove_dir_all(shadow_path);
            SyncError::GitFailed(format!("git clone failed: {e}"))
        } else {
            SyncError::Io(e)
        }
    })
}

/// What git wrote on stderr, without the progress report.
fn without_progress(stderr: &[u8]) -> String {
    const PROGRESS: [&str; 7] = [
        "Enumerating objects",
        "Counting objects",
        "Compressing objects",
        "Receiving objects",
        "Resolving deltas",
        "Updating files",
        "Total ",
    ];
    String::from_utf8_lossy(stderr)
        .lines()
        // A progress line is redrawn in place. Its last state is what counts.
        .map(|line| line.rsplit('\r').find(|part| !part.trim().is_empty()).unwrap_or(""))
        .filter(|line| {
            let said = line.trim_start().trim_start_matches("remote:").trim_start();
            !PROGRESS.iter().any(|start| said.starts_with(start))
        })
        .collect::<Vec<_>>()
        .join("\n")
}

/// The branch the shadow is on. `None` when it is on no branch.
fn current_branch(shadow_path: &Path) -> Option<String> {
    let out = git_ok(shadow_path, &["symbolic-ref", "--short", "-q", "HEAD"]).ok()?;
    let branch = out.trim();
    (!branch.is_empty()).then(|| branch.to_string())
}

fn clone_shadow(
    remote_url: &str,
    shadow_path: &Path,
    branch: &str,
    limit: Option<Duration>,
) -> Result<(), SyncError> {
    std::fs::create_dir_all(shadow_path)?;

    // A first clone can take a while. Someone at a terminal gets to see that
    // it is under way. The TUI has the screen to itself and shows its own
    // notice.
    let show = is_interactive() && std::io::stderr().is_terminal();
    if show {
        eprintln!("Getting the board from the remote for the first time...");
    }

    // Try to clone with the specific branch. This one is usually small and quick,
    // and when the branch is not there yet git calls that fatal, which is
    // not something to show anyone.
    let output = run_clone(remote_url, shadow_path, Some(branch), limit, false)?;

    if !output.status.success() {
        // Branch might not exist yet; clone default and create branch. That
        // is the whole repository and can be big, so its progress is shown.
        let _ = std::fs::remove_dir_all(shadow_path);
        std::fs::create_dir_all(shadow_path)?;

        let output = run_clone(remote_url, shadow_path, None, limit, show)?;

        if !output.status.success() {
            return Err(SyncError::GitFailed(without_progress(&output.stderr)));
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
    if remote_is_left_alone(state) {
        state.online = false;
        return (SyncStatus::Offline, false);
    }

    let ours = rev_parse(&state.shadow_path, "HEAD");
    let output = run_network_git(
        git_cmd(&state.shadow_path).args(["pull", "--rebase", "--autostash"]),
        state.network_limit,
    );
    if gave_up(&output) {
        state.gave_up_at = Some(Instant::now());
        // The pull is nearly always stopped while it waits for the remote,
        // before the rebase starts. If it got further, clear the rebase it
        // left behind.
        let _ = abort_rebase_if_in_progress(&state.shadow_path);
    } else {
        state.gave_up_at = None;
    }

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
                return (SyncStatus::AlreadyUpToDate, true);
            }

            // The pull went through, but a card made here can still share
            // its id with one from the remote in another column.
            if let Some(ours) = &ours {
                renumber_after_pull(state, ours);
            }
            (SyncStatus::Updated, true)
        }
        Ok(out) => {
            let stderr = String::from_utf8_lossy(&out.stderr).trim().to_string();
            match abort_rebase_if_in_progress(&state.shadow_path) {
                Ok(true) => {
                    // The usual reason is a card made here and one made
                    // elsewhere with the same id. That one kando can sort
                    // out by itself.
                    if ours.as_deref().is_some_and(|ours| rebase_around_id_clashes(state, ours)) {
                        state.online = true;
                        state.last_error = None;
                        return (SyncStatus::Updated, true);
                    }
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

/// The commit `rev` names, if it names one.
fn rev_parse(shadow_path: &Path, rev: &str) -> Option<String> {
    let out = git_cmd(shadow_path)
        .args(["rev-parse", "--verify", "--quiet", &format!("{rev}^{{commit}}")])
        .output()
        .ok()?;
    let hash = String::from_utf8_lossy(&out.stdout).trim().to_string();
    (out.status.success() && !hash.is_empty()).then_some(hash)
}

/// Run a git command in the shadow that is expected to work.
fn git_ok(shadow_path: &Path, args: &[&str]) -> Result<String, String> {
    let output = git_cmd(shadow_path).args(args).output();
    match &output {
        Ok(out) if out.status.success() => Ok(String::from_utf8_lossy(&out.stdout).into_owned()),
        _ => Err(command_error(output, &format!("git {}", args[0])).unwrap_or_default()),
    }
}

/// A card file in a commit: its id, its path in the repository and whether
/// it sits in a column. The other place is the trash.
struct CardFile {
    id: u32,
    path: String,
    in_column: bool,
}

/// The card files in `rev` that are named after a numeric id, which is every
/// card kando wrote itself.
fn card_files(shadow_path: &Path, rev: &str) -> Vec<CardFile> {
    let listing = git_ok(
        shadow_path,
        &["ls-tree", "-r", "-z", "--name-only", rev, "--", ".kando/columns", ".kando/trash"],
    )
    .unwrap_or_default();
    listing
        .split('\0')
        .filter_map(|path| {
            let parts: Vec<&str> = path.split('/').collect();
            let (name, in_column) = match parts.as_slice() {
                [".kando", "columns", _, name] => (name, true),
                [".kando", "trash", name] => (name, false),
                _ => return None,
            };
            let id = name.strip_suffix(".md")?.parse().ok()?;
            Some(CardFile { id, path: path.to_string(), in_column })
        })
        .collect()
}

/// `next_card_id` from the board config in `rev`.
fn next_card_id_in(shadow_path: &Path, rev: &str) -> Option<u32> {
    let config = git_ok(shadow_path, &["show", &format!("{rev}:.kando/config.toml")]).ok()?;
    crate::board::storage::next_card_id_in_config(&config)
}

/// What has to happen to give every card that clashes a new id.
struct ClashPlan {
    /// The commit both sides started from.
    base: String,
    /// The card files made here that have to move, with their new ids.
    moves: Vec<(CardFile, u32)>,
}

/// Find the cards that were made here, in `ours`, under an id that a card
/// from the remote also got since both sides last agreed. `None` when there
/// are none, or when this side has no commits of its own.
fn plan_for_id_clashes(shadow_path: &Path, ours: &str) -> Option<ClashPlan> {
    let theirs = rev_parse(shadow_path, "@{upstream}")?;
    let base = git_ok(shadow_path, &["merge-base", ours, &theirs]).ok()?.trim().to_string();
    if base.is_empty() || base == ours || base == theirs {
        return None;
    }

    let known: HashSet<u32> = card_files(shadow_path, &base).iter().map(|c| c.id).collect();
    let their_files = card_files(shadow_path, &theirs);
    let their_new: HashSet<u32> = their_files
        .iter()
        .map(|c| c.id)
        .filter(|id| !known.contains(id))
        .collect();
    let our_files = card_files(shadow_path, ours);

    let clashing: Vec<&CardFile> = our_files
        .iter()
        .filter(|c| their_new.contains(&c.id))
        // The very same file on both sides is one card, not two.
        .filter(|c| {
            let blob = |rev: &str| rev_parse_blob(shadow_path, &format!("{rev}:{}", c.path));
            blob(ours).is_none() || blob(ours) != blob(&theirs)
        })
        .collect();
    if clashing.is_empty() {
        return None;
    }

    let mut next = our_files
        .iter()
        .chain(&their_files)
        .map(|c| c.id.saturating_add(1))
        .chain(next_card_id_in(shadow_path, ours))
        .chain(next_card_id_in(shadow_path, &theirs))
        .max()
        .unwrap_or(1);
    let mut moves = Vec::new();
    let mut clashing: Vec<CardFile> = clashing
        .into_iter()
        .map(|c| CardFile { id: c.id, path: c.path.clone(), in_column: c.in_column })
        .collect();
    clashing.sort_by_key(|c| c.id);
    for card in clashing {
        moves.push((card, next));
        next = next.checked_add(1)?;
    }
    Some(ClashPlan { base, moves })
}

/// The blob `spec` names, as in `<commit>:<path>`.
fn rev_parse_blob(shadow_path: &Path, spec: &str) -> Option<String> {
    let out = git_cmd(shadow_path)
        .args(["rev-parse", "--verify", "--quiet", spec])
        .output()
        .ok()?;
    let hash = String::from_utf8_lossy(&out.stdout).trim().to_string();
    (out.status.success() && !hash.is_empty()).then_some(hash)
}

/// Ask the remote what it has, without changing the board in the shadow.
/// On failure `last_error` says why.
pub fn fetch_remote(state: &mut SyncState) -> bool {
    // Pruning matters: a branch that was deleted on the remote must not look
    // as if it still held a board.
    let output =
        run_network_git(git_cmd(&state.shadow_path).args(["fetch", "--prune", "origin"]), state.network_limit);
    match command_error(output, "git fetch") {
        Some(message) => {
            record_failure(state, message);
            false
        }
        None => {
            state.online = true;
            true
        }
    }
}

/// The commit the shadow is on. `None` on a branch without commits.
pub fn head_commit(state: &SyncState) -> Option<String> {
    rev_parse(&state.shadow_path, "HEAD")
}

/// Take the shadow's branch back to `before`, a value from [`head_commit`],
/// dropping the commits made since and their changes to the board. Used
/// when a push failed after a board was put in the shadow, so the next try
/// starts from what the remote has.
pub fn drop_commits_since(state: &SyncState, before: Option<&str>) -> bool {
    match before {
        Some(rev) => git_ok(&state.shadow_path, &["reset", "--hard", rev]).is_ok(),
        None => {
            let cleared = git_ok(&state.shadow_path, &["update-ref", "-d", "HEAD"]).is_ok()
                && git_ok(&state.shadow_path, &["read-tree", "--empty"]).is_ok();
            let _ = std::fs::remove_dir_all(state.shadow_path.join(".kando"));
            cleared
        }
    }
}

/// Whether the branch on the remote already holds a board, as of the last
/// fetch.
pub fn remote_has_board(state: &SyncState) -> bool {
    let spec = format!("origin/{}:.kando/config.toml", state.branch);
    rev_parse_blob(&state.shadow_path, &spec).is_some()
}

/// Give the planned card files their new ids in the shadow's working tree.
fn move_clashing_cards(shadow_path: &Path, plan: &ClashPlan) -> std::io::Result<Vec<Renumbered>> {
    let mut done = Vec::new();
    let mut written = Vec::new();
    for (card, new_id) in &plan.moves {
        let from = shadow_path.join(&card.path);
        let to = from.with_file_name(format!("{new_id}.md"));
        let moved = move_clashing_card(shadow_path, card, &from, &to, *new_id);
        match moved {
            Ok(title) => {
                written.push(to);
                done.push(Renumbered {
                    from: card.id.to_string(),
                    to: new_id.to_string(),
                    title,
                });
            }
            Err(e) => {
                // The callers put the tracked files back with git. The files
                // written here are new to git, so they have to go by hand or
                // every later pull would leave one more copy of the card.
                for path in written {
                    let _ = std::fs::remove_file(path);
                }
                return Err(e);
            }
        }
    }
    Ok(done)
}

/// Give one card file its new id and return the card's title.
fn move_clashing_card(
    shadow_path: &Path,
    card: &CardFile,
    from: &Path,
    to: &Path,
    new_id: u32,
) -> std::io::Result<String> {
    let title = crate::board::storage::renumber_card_file(from, to, &new_id.to_string())?;
    if !card.in_column {
        // A card in the trash is also listed there under its id.
        crate::board::storage::renumber_trash_entry(
            &shadow_path.join(".kando"),
            &card.id.to_string(),
            &new_id.to_string(),
        )
        .map_err(std::io::Error::other)?;
    }
    Ok(title)
}

/// Note the new ids in the activity log, make sure the next new card gets an
/// id above them, commit that and remember the cards for the user.
fn finish_renumbering(state: &mut SyncState, done: Vec<Renumbered>) -> bool {
    use crate::board::storage;

    let kando_dir = state.shadow_path.join(".kando");
    let needed = done
        .iter()
        .filter_map(|c| c.to.parse::<u32>().ok())
        .max()
        .map_or(1, |n| n.saturating_add(1));
    if let Err(e) = storage::raise_next_card_id(&kando_dir, needed) {
        record_failure(state, format!("could not update the board config: {e}"));
        return false;
    }
    for card in &done {
        storage::log_activity(&kando_dir, "renumber", &card.to, &card.title, &[("from", &card.from)]);
    }

    let message = match done.as_slice() {
        [one] => format!("Renumber card #{} to #{}", one.from, one.to),
        many => format!("Renumber {} cards", many.len()),
    };
    if commit_staged(state, &message).is_err() {
        return false;
    }
    state.renumbered.extend(done);
    true
}

/// After a pull that went through: give cards made here a new id when the
/// remote brought a card with the same one. True when any card was renumbered.
fn renumber_after_pull(state: &mut SyncState, ours: &str) -> bool {
    let Some(plan) = plan_for_id_clashes(&state.shadow_path, ours) else {
        return false;
    };
    // After the rebase the cards made here are still where they were, unless
    // the remote put a file in the same place. Then the pull would not have
    // gone through.
    match move_clashing_cards(&state.shadow_path, &plan) {
        Ok(done) => finish_renumbering(state, done),
        Err(e) => {
            // Leave the shadow as the pull left it.
            let _ = git_ok(&state.shadow_path, &["reset", "--hard", "HEAD"]);
            state.last_error = Some(format!("could not renumber a card: {e}"));
            false
        }
    }
}

/// After a pull that stopped on a conflict and was put back: if cards made
/// here share their id with cards from the remote, give them new ids and
/// rebase again. True when that worked and the shadow now holds both sides.
///
/// The commits made here since the last sync become one, because the rebase
/// would otherwise stop at the commit that first added the card. If the
/// rebase still fails, the shadow goes back to `ours` untouched.
fn rebase_around_id_clashes(state: &mut SyncState, ours: &str) -> bool {
    let shadow = state.shadow_path.clone();
    let Some(plan) = plan_for_id_clashes(&shadow, ours) else {
        return false;
    };
    // Going back to `ours` below throws away whatever is not committed, so
    // only start from a clean shadow.
    let clean = git_ok(&shadow, &["status", "--porcelain", "--untracked-files=no"]);
    if !matches!(clean.as_deref(), Ok("")) || rev_parse(&shadow, "HEAD").as_deref() != Some(ours) {
        return false;
    }

    let attempt = || -> Result<Vec<Renumbered>, String> {
        let subjects = git_ok(&shadow, &["log", "--reverse", "--format=%s", &format!("{}..{ours}", plan.base)])?;
        let subjects: Vec<&str> = subjects.lines().collect();
        let message = match subjects.as_slice() {
            [one] => one.to_string(),
            many => format!("{LOCAL_CHANGES_MESSAGE}\n\n{}", many.join("\n")),
        };

        git_ok(&shadow, &["reset", "--soft", &plan.base])?;
        let done = move_clashing_cards(&shadow, &plan).map_err(|e| e.to_string())?;
        // Both sides counted up `next_card_id`. Take the remote's number so
        // the two changes are the same one. It is raised again afterwards.
        if let Some(theirs) = next_card_id_in(&shadow, "@{upstream}") {
            crate::board::storage::set_next_card_id(&shadow.join(".kando"), theirs)
                .map_err(|e| e.to_string())?;
        }
        git_ok(&shadow, &["add", "-A", ".kando/"])?;
        git_ok(&shadow, &["commit", "-m", &message])?;
        git_ok(&shadow, &["rebase", "@{upstream}"])?;
        Ok(done)
    };

    match attempt() {
        Ok(done) => finish_renumbering(state, done),
        Err(_) => {
            let _ = abort_rebase_if_in_progress(&shadow);
            let _ = git_ok(&shadow, &["reset", "--hard", ours]);
            false
        }
    }
}

/// Stage `.kando/` in the shadow and commit it. `Ok(true)` when a commit was
/// made, `Ok(false)` when nothing was staged. On failure `state` says why.
fn commit_staged(state: &mut SyncState, message: &str) -> Result<bool, ()> {
    // A shadow that holds no board yet has nothing to commit, and git calls
    // a path that matches no file an error.
    if !state.shadow_path.join(".kando").exists()
        && git_ok(&state.shadow_path, &["ls-files", "--", ".kando"]).is_ok_and(|tracked| tracked.trim().is_empty())
    {
        return Ok(false);
    }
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

    // The remote said nothing a moment ago. Asking again right away would
    // only mean another wait, and `last_error` already says what happened.
    if remote_is_left_alone(state) {
        state.online = false;
        return PushOutcome::Failed;
    }

    // -u so a branch created here gets an upstream for later pulls.
    let push = run_network_git(
        git_cmd(&state.shadow_path).args(["push", "-u", "origin", &state.branch]),
        state.push_limit,
    );
    state.gave_up_at = gave_up(&push).then(Instant::now);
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

/// Push commits that are still waiting, if there are any. A push that failed
/// or was given up on leaves its commit behind, and nothing else sends it
/// until the next change to the board.
pub fn push_pending(state: &mut SyncState) -> PushOutcome {
    push_if_ahead(state)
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
        let ssh = env_of(&base, "GIT_SSH_COMMAND").flatten().unwrap();
        assert!(ssh.starts_with("ssh -o BatchMode=yes"), "{ssh}");
    }

    #[test]
    fn the_ssh_command_kando_sets_carries_the_timeout_options() {
        let options = ssh_timeout_options(network_timeout());
        for cmd in [
            git_cmd_with(Path::new("/tmp/kando-test-shadow"), true),
            git_cmd_with(Path::new("/tmp/kando-test-shadow"), false),
            git_base_with(false),
        ] {
            let ssh = env_of(&cmd, "GIT_SSH_COMMAND").flatten().unwrap();
            assert!(ssh.ends_with(&options), "{ssh}");
        }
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
        let cmd = clone_command("--upload-pack=touch pwned", Path::new("/tmp/shadow"), Some("kando"), false);
        let args: Vec<String> = cmd.get_args().map(|a| a.to_string_lossy().into_owned()).collect();
        assert_eq!(
            args,
            ["clone", "--branch", "kando", "--single-branch", "--", "--upload-pack=touch pwned", "/tmp/shadow"]
        );

        let cmd = clone_command("-u", Path::new("/tmp/shadow"), None, true);
        let args: Vec<String> = cmd.get_args().map(|a| a.to_string_lossy().into_owned()).collect();
        assert_eq!(args, ["clone", "--progress", "--", "-u", "/tmp/shadow"]);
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

    // -----------------------------------------------------------------------
    // network timeout tests
    // -----------------------------------------------------------------------

    const SHORT_LIMIT: Duration = Duration::from_millis(300);
    /// Long enough that only a command nobody stopped takes this long.
    const FAR_TOO_LONG: Duration = Duration::from_secs(15);

    /// The address of a remote that takes a connection and then says nothing.
    /// After twenty seconds it hangs up, so a command nobody stopped fails
    /// its test instead of hanging it.
    fn silent_remote() -> String {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let url = format!("git://127.0.0.1:{}/board.git", listener.local_addr().unwrap().port());
        listener.set_nonblocking(true).unwrap();
        std::thread::spawn(move || {
            let hang_up = Instant::now() + Duration::from_secs(20);
            let mut held = Vec::new();
            while Instant::now() < hang_up {
                match listener.accept() {
                    Ok((connection, _)) => held.push(connection),
                    Err(_) => std::thread::sleep(Duration::from_millis(10)),
                }
            }
        });
        url
    }

    fn setting(value: &str) -> Option<OsString> {
        Some(OsString::from(value))
    }

    #[test]
    fn the_network_timeout_is_ten_seconds_unless_set() {
        assert_eq!(network_timeout_from(None), Ok(Some(Duration::from_secs(10))));
        assert_eq!(network_timeout_from(setting("")), Ok(Some(Duration::from_secs(10))));
        assert_eq!(network_timeout_from(setting("30")), Ok(Some(Duration::from_secs(30))));
        assert_eq!(network_timeout_from(setting(" 2.5 ")), Ok(Some(Duration::from_millis(2500))));
    }

    #[test]
    fn a_network_timeout_of_zero_means_no_limit() {
        assert_eq!(network_timeout_from(setting("0")), Ok(None));
        assert_eq!(network_timeout_from(setting("0.0")), Ok(None));
    }

    #[test]
    fn a_network_timeout_that_is_not_a_sensible_number_is_a_problem() {
        for value in ["soon", "-1", "10s", "NaN", "inf", "1e9"] {
            let problem = network_timeout_from(setting(value)).unwrap_err();
            assert!(problem.starts_with("KANDO_NETWORK_TIMEOUT must be a number of seconds"), "{problem}");
            assert!(problem.ends_with(&format!("got \"{value}\"")), "{problem}");
        }
    }

    #[test]
    fn a_person_at_a_terminal_gets_three_times_as_long() {
        let ten = Some(Duration::from_secs(10));
        assert_eq!(network_limit_when(true, ten), Some(Duration::from_secs(30)));
        assert_eq!(network_limit_when(false, ten), ten);
        for may_prompt in [true, false] {
            assert_eq!(network_limit_when(may_prompt, None), None, "no limit stays no limit");
        }
    }

    #[test]
    fn a_save_in_the_tui_waits_three_seconds_of_the_usual_ten() {
        assert_eq!(limit_for_saves(Some(Duration::from_secs(10))), Some(Duration::from_secs(3)));
        assert_eq!(limit_for_saves(Some(Duration::from_secs(20))), Some(Duration::from_secs(6)));
        assert_eq!(limit_for_saves(None), None);
    }

    #[test]
    fn ssh_is_told_to_give_up_in_about_the_same_time() {
        assert_eq!(
            ssh_timeout_options(Some(Duration::from_secs(10))),
            " -o ConnectTimeout=10 -o ServerAliveInterval=5 -o ServerAliveCountMax=2"
        );
        assert_eq!(
            ssh_timeout_options(Some(Duration::from_millis(500))),
            " -o ConnectTimeout=1 -o ServerAliveInterval=1 -o ServerAliveCountMax=2"
        );
        assert_eq!(ssh_timeout_options(None), "");
    }

    #[test]
    fn a_command_that_gets_no_answer_is_stopped() {
        let url = silent_remote();
        let started = Instant::now();
        let result = run_network_git(git_base().args(["ls-remote", &url]), Some(SHORT_LIMIT));

        let error = result.expect_err("the command was left to run");
        assert_eq!(error.kind(), std::io::ErrorKind::TimedOut);
        assert_eq!(
            error.to_string(),
            "gave up waiting for the remote after 0.3 seconds (see KANDO_NETWORK_TIMEOUT)"
        );
        assert!(started.elapsed() >= SHORT_LIMIT, "stopped after {:?}", started.elapsed());
        assert!(started.elapsed() < FAR_TOO_LONG, "stopped after {:?}", started.elapsed());
    }

    #[test]
    fn the_message_counts_one_second_and_not_one_seconds() {
        assert!(gave_up_message(Duration::from_secs(1)).starts_with("gave up waiting for the remote after 1 second "));
        assert!(gave_up_message(Duration::from_secs(10)).starts_with("gave up waiting for the remote after 10 seconds "));
    }

    #[test]
    fn a_command_that_answers_in_time_gives_its_output_as_before() {
        for limit in [None, Some(FAR_TOO_LONG)] {
            let out = run_network_git(git_base().arg("--version"), limit).unwrap();
            assert!(out.status.success());
            assert!(String::from_utf8_lossy(&out.stdout).starts_with("git version"), "{limit:?}");
        }
    }

    #[test]
    fn a_command_that_fails_in_time_still_says_why() {
        let out = run_network_git(git_base().args(["ls-remote", "/no/such/repository"]), Some(FAR_TOO_LONG)).unwrap();
        assert!(!out.status.success());
        assert!(!out.stderr.is_empty());
    }

    /// Ten lines, one every tenth of a second, with a limit of three tenths.
    /// The whole run takes longer than the limit, but it is never silent for
    /// that long.
    #[cfg(unix)]
    #[test]
    fn a_command_that_keeps_talking_is_left_alone() {
        let mut talker = Command::new("sh");
        talker.args(["-c", "for i in 1 2 3 4 5 6 7 8 9 10; do echo $i; sleep 0.1; done"]);
        let out = run_network_git(&mut talker, Some(SHORT_LIMIT)).unwrap();
        assert!(out.status.success());
        assert_eq!(String::from_utf8_lossy(&out.stdout).lines().count(), 10);
    }

    #[test]
    fn a_clone_that_gets_no_answer_fails_and_leaves_nothing_behind() {
        let dir = tempfile::tempdir().unwrap();
        let shadow = dir.path().join("shadow");
        let url = silent_remote();

        let started = Instant::now();
        let error = clone_shadow(&url, &shadow, "kando", Some(SHORT_LIMIT)).unwrap_err();
        assert!(started.elapsed() < FAR_TOO_LONG, "gave up after {:?}", started.elapsed());
        match error {
            SyncError::GitFailed(message) => {
                assert!(message.starts_with("git clone failed: gave up waiting for the remote"), "{message}");
            }
            other => panic!("expected a git failure, got {other:?}"),
        }
        assert!(!shadow.exists(), "half a clone was left behind");
    }

    #[test]
    fn a_failed_clone_is_reported_without_its_progress_lines() {
        let stderr = b"Cloning into '/tmp/shadow'...\n\
            remote: Enumerating objects: 5, done.\x0d\
            remote: Counting objects: 100% (5/5), done.\n\
            Receiving objects:  50% (1/2)\x0dReceiving objects: 100% (2/2), done.\n\
            remote: Repository not found.\n\
            fatal: the remote end hung up unexpectedly\n";
        assert_eq!(
            without_progress(stderr),
            "Cloning into '/tmp/shadow'...\nremote: Repository not found.\nfatal: the remote end hung up unexpectedly"
        );
    }
}
