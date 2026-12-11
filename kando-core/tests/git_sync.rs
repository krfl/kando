//! End-to-end tests for git sync, against a real git.
//!
//! The remote is a local bare repository, so these exercise clone, commit,
//! push and pull for real without touching the network. Everything the module
//! promises happens between two working copies and a remote, and none of it was
//! covered before: the suite tested path arithmetic, hashing and URL parsing,
//! and ran git exactly once, to build a repo with no remote and assert the
//! error. The failure that actually costs a user their work, a board that syncs
//! without complaint and loses a card, was invisible to all of it.
//!
//! `shadow_dir_for` resolves into the user cache directory, keyed by a hash of
//! the remote URL. `isolate` points HOME, the XDG directories and
//! `KANDO_CACHE_DIR` at a temporary directory before any test runs, so the
//! shadows land there and git sees no global or system config. Windows picks
//! its cache folder without looking at HOME, which is why `KANDO_CACHE_DIR` is
//! set as well. Each test also uses its own temporary remote, so
//! the hashes differ and tests cannot collide, and each wraps the shadow in a
//! `ShadowGuard` that removes it afterwards.

use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::{Once, OnceLock};

use kando_core::board::sync::{
    commit_and_push, commit_and_push_shadow, init_shadow, init_shadow_for_gitsync, pull,
    pull_shadow, push_pending, shadow_dir_for, PushOutcome, SyncError, SyncStatus,
};

/// Variables that would point git at another repository.
const GIT_REDIRECT_VARS: [&str; 5] = [
    "GIT_DIR",
    "GIT_WORK_TREE",
    "GIT_INDEX_FILE",
    "GIT_COMMON_DIR",
    "GIT_OBJECT_DIRECTORY",
];

static ISOLATED_HOME: OnceLock<PathBuf> = OnceLock::new();

/// Give the whole test process a throwaway HOME, cache and config directory,
/// and drop any identity or repository the caller's environment would hand to
/// git. Every test calls this first; `Once` holds the others back until the
/// variables are set, so nothing reads them while they change.
fn isolate() -> &'static Path {
    static ONCE: Once = Once::new();
    ONCE.call_once(|| {
        let root = tempfile::Builder::new()
            .prefix("kando-git-sync-")
            .tempdir()
            .unwrap()
            .keep();
        let home = root.join("home");
        std::fs::create_dir_all(&home).unwrap();
        // SAFETY: see above. Only this test binary's process is affected.
        unsafe {
            std::env::set_var("HOME", &home);
            std::env::set_var("XDG_CACHE_HOME", home.join(".cache"));
            std::env::set_var("XDG_CONFIG_HOME", home.join(".config"));
            std::env::set_var("KANDO_CACHE_DIR", home.join("cache").join(".kando"));
            std::env::set_var("GIT_CONFIG_NOSYSTEM", "1");
            for var in [
                "GIT_AUTHOR_NAME",
                "GIT_AUTHOR_EMAIL",
                "GIT_COMMITTER_NAME",
                "GIT_COMMITTER_EMAIL",
                "EMAIL",
            ] {
                std::env::remove_var(var);
            }
        }
        ISOLATED_HOME.set(home).unwrap();
    });
    ISOLATED_HOME.get().unwrap()
}

/// Run git, and panic with its stderr when it fails.
///
/// Identity is passed per-invocation rather than assumed from global config,
/// which a CI runner generally does not have.
fn git(dir: &Path, args: &[&str]) -> String {
    let output = git_command(dir, args)
        .output()
        .unwrap_or_else(|e| panic!("could not run git {args:?}: {e}"));
    assert!(
        output.status.success(),
        "git {args:?} in {} failed:\n{}",
        dir.display(),
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8_lossy(&output.stdout).trim().to_string()
}

/// The command behind `git`, for the few calls that are expected to fail.
fn git_command(dir: &Path, args: &[&str]) -> Command {
    let mut cmd = Command::new("git");
    cmd.args(["-c", "user.name=Kando Test"])
        .args(["-c", "user.email=test@example.com"])
        .args(["-c", "commit.gpgsign=false"])
        .args(args)
        .current_dir(dir)
        .env("LC_ALL", "C")
        .env("GIT_TERMINAL_PROMPT", "0");
    for var in GIT_REDIRECT_VARS {
        cmd.env_remove(var);
    }
    cmd
}

/// Give a repository an identity of its own, for the commits the production
/// code makes itself. It shells out to a bare `git commit`, which fails outright
/// when neither global nor local config names an author.
fn set_identity(repo: &Path) {
    git(repo, &["config", "user.name", "Kando Test"]);
    git(repo, &["config", "user.email", "test@example.com"]);
    git(repo, &["config", "commit.gpgsign", "false"]);
}

/// Removes the shadow clone from the user's cache directory when dropped, so a
/// test run leaves nothing behind.
struct ShadowGuard(PathBuf);

impl Drop for ShadowGuard {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

struct Fixture {
    _tmp: tempfile::TempDir,
    remote: PathBuf,
    work: PathBuf,
}

impl Fixture {
    fn kando_dir(&self) -> PathBuf {
        self.work.join(".kando")
    }

    /// A second working copy of the same remote, standing in for a teammate.
    fn clone_as(&self, name: &str) -> PathBuf {
        let path = self._tmp.path().join(name);
        git(
            self._tmp.path(),
            &["clone", &self.remote.to_string_lossy(), name],
        );
        set_identity(&path);
        path
    }
}

/// A bare remote plus a working copy with a board on `branch`, already pushed.
///
/// Pass `push: false` to leave the branch absent from the remote, which is the
/// state a board is in before its first sync.
fn fixture(branch: &str, push: bool) -> Fixture {
    isolate();
    let tmp = tempfile::tempdir().unwrap();
    let remote = tmp.path().join("remote.git");
    std::fs::create_dir(&remote).unwrap();
    git(&remote, &["init", "--bare"]);

    let work = tmp.path().join("work");
    git(tmp.path(), &["clone", &remote.to_string_lossy(), "work"]);
    set_identity(&work);
    git(&work, &["checkout", "-b", branch]);

    write_card(&work.join(".kando"), "backlog", "1", "First card");
    git(&work, &["add", "-A"]);
    git(&work, &["commit", "-m", "initial board"]);
    if push {
        git(&work, &["push", "-u", "origin", branch]);
    }

    Fixture {
        _tmp: tmp,
        remote,
        work,
    }
}

fn write_card(kando_dir: &Path, column: &str, id: &str, title: &str) {
    let dir = kando_dir.join("columns").join(column);
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(
        dir.join(format!("{id}.md")),
        format!("---\nid = \"{id}\"\ntitle = \"{title}\"\n---\n\nbody\n"),
    )
    .unwrap();
}

fn card_path(root: &Path, column: &str, id: &str) -> PathBuf {
    root.join(".kando")
        .join("columns")
        .join(column)
        .join(format!("{id}.md"))
}

/// Start a shadow clone for `fixture`, with an identity and a cleanup guard.
fn shadow_for(fixture: &Fixture, branch: &str) -> (kando_core::board::sync::SyncState, ShadowGuard) {
    let state = init_shadow(&fixture.kando_dir(), branch).expect("init_shadow failed");
    let guard = ShadowGuard(state.shadow_path.clone());
    set_identity(&state.shadow_path);
    (state, guard)
}

#[test]
fn a_shadow_clone_lands_on_the_requested_branch() {
    let f = fixture("kando", true);
    let (state, _guard) = shadow_for(&f, "kando");

    assert!(
        state.shadow_path.join(".git").exists(),
        "no git repository in the shadow at {}",
        state.shadow_path.display()
    );
    assert_eq!(git(&state.shadow_path, &["rev-parse", "--abbrev-ref", "HEAD"]), "kando");
    assert!(
        state.shadow_path.join(".kando/columns/backlog/1.md").exists(),
        "the shadow clone did not bring the board with it"
    );
}

#[test]
fn a_card_written_locally_reaches_the_remote() {
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");

    write_card(&f.kando_dir(), "backlog", "2", "Second card");
    commit_and_push(&mut state, &f.kando_dir(), "add card 2");

    assert!(state.online, "push failed: {:?}", state.last_error);
    assert_eq!(state.last_error, None);

    // Read it back from a clone nobody has touched, so the assertion is about
    // what the remote holds and not about local state.
    let fresh = f.clone_as("fresh");
    git(&fresh, &["checkout", "kando"]);
    let arrived = card_path(&fresh, "backlog", "2");
    assert!(
        arrived.exists(),
        "card 2 never reached the remote; shadow said online with no error"
    );
    assert!(std::fs::read_to_string(&arrived).unwrap().contains("Second card"));
}

#[test]
fn a_first_push_creates_the_branch_on_the_remote() {
    // The branch exists only locally, so clone_shadow takes its fallback path:
    // clone the default branch, then create the sync branch on top.
    let f = fixture("kando", false);
    let (mut state, _guard) = shadow_for(&f, "kando");

    write_card(&f.kando_dir(), "backlog", "2", "Second card");
    commit_and_push(&mut state, &f.kando_dir(), "first sync");

    assert!(state.online, "first push failed: {:?}", state.last_error);
    let branches = git(&f.remote, &["branch", "--list", "kando"]);
    assert!(
        branches.contains("kando"),
        "the first push did not create the branch on the remote; saw {branches:?}"
    );
}

#[test]
fn a_card_pushed_by_someone_else_arrives_on_pull() {
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");

    // A teammate adds a card and pushes it.
    let mate = f.clone_as("mate");
    git(&mate, &["checkout", "kando"]);
    write_card(&mate.join(".kando"), "backlog", "7", "From a teammate");
    git(&mate, &["add", "-A"]);
    git(&mate, &["commit", "-m", "add card 7"]);
    git(&mate, &["push", "origin", "kando"]);

    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::Updated);

    let arrived = card_path(&f.work, "backlog", "7");
    assert!(
        arrived.exists(),
        "pull reported Updated but the card never reached the working directory"
    );
    assert!(std::fs::read_to_string(&arrived).unwrap().contains("From a teammate"));
}

#[test]
fn a_card_deleted_locally_is_deleted_on_the_remote() {
    // The failure worth catching: a sync that reports success while quietly
    // keeping a card the user deleted, or dropping one they did not.
    //
    // Deletion has two independent mechanisms, and either one alone is enough:
    // commit_and_push clears the shadow's .kando/ before copying, and
    // copy_dir_contents removes entries in the destination that are not in the
    // source. Disabling one still passes this test. That is belt and braces in
    // the code rather than a gap in the test, but it is worth knowing before
    // deciding one of them is dead and removing it.
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");

    write_card(&f.kando_dir(), "backlog", "2", "Doomed");
    commit_and_push(&mut state, &f.kando_dir(), "add card 2");
    assert!(state.online, "setup push failed: {:?}", state.last_error);

    std::fs::remove_file(card_path(&f.work, "backlog", "2")).unwrap();
    commit_and_push(&mut state, &f.kando_dir(), "delete card 2");
    assert!(state.online, "delete push failed: {:?}", state.last_error);

    let fresh = f.clone_as("fresh");
    git(&fresh, &["checkout", "kando"]);
    assert!(
        !card_path(&fresh, "backlog", "2").exists(),
        "the deleted card is still on the remote"
    );
    assert!(
        card_path(&fresh, "backlog", "1").exists(),
        "deleting card 2 took card 1 with it"
    );
}

#[test]
fn pulling_nothing_reports_already_up_to_date() {
    // This is what pins LC_ALL=C in git_base: the status is decided by matching
    // git's own wording, which git translates when the user has a locale set.
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");

    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::AlreadyUpToDate);
    assert!(state.online);
    assert_eq!(state.last_error, None);
}

#[test]
fn an_unreachable_remote_reports_offline_and_keeps_the_board() {
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");

    // Losing the remote stands in for losing the network.
    std::fs::remove_dir_all(&f.remote).unwrap();

    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::Offline);
    assert!(!state.online);
    assert!(state.last_error.is_some(), "offline with no error to show");
    assert!(
        card_path(&f.work, "backlog", "1").exists(),
        "going offline destroyed the local board"
    );
}

/// A remote that takes every connection and then says nothing, and counts
/// how often it was called. After twenty seconds it hangs up, so a command
/// nobody stopped fails its test instead of hanging it.
struct SilentRemote {
    url: String,
    calls: std::sync::Arc<std::sync::atomic::AtomicUsize>,
}

impl SilentRemote {
    fn start() -> Self {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let url = format!("git://127.0.0.1:{}/board.git", listener.local_addr().unwrap().port());
        let calls = std::sync::Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let counted = std::sync::Arc::clone(&calls);
        listener.set_nonblocking(true).unwrap();
        std::thread::spawn(move || {
            let hang_up = std::time::Instant::now() + std::time::Duration::from_secs(20);
            // Kept open, so the caller sees silence and not a closed line.
            let mut held = Vec::new();
            while std::time::Instant::now() < hang_up {
                match listener.accept() {
                    Ok((connection, _)) => {
                        counted.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
                        held.push(connection);
                    }
                    Err(_) => std::thread::sleep(std::time::Duration::from_millis(10)),
                }
            }
        });
        SilentRemote { url, calls }
    }

    fn calls(&self) -> usize {
        self.calls.load(std::sync::atomic::Ordering::SeqCst)
    }
}

const SHORT_LIMIT: std::time::Duration = std::time::Duration::from_millis(300);
/// Long enough that only a command nobody stopped takes this long.
const FAR_TOO_LONG: std::time::Duration = std::time::Duration::from_secs(15);

#[test]
fn a_pull_from_a_remote_that_says_nothing_gives_up_and_keeps_the_board() {
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");
    pull(&mut state, &f.kando_dir());
    write_card(&f.kando_dir(), "backlog", "2", "Written just before the remote went quiet");

    let remote = SilentRemote::start();
    git(&state.shadow_path, &["remote", "set-url", "origin", &remote.url]);
    state.network_limit = Some(SHORT_LIMIT);

    let started = std::time::Instant::now();
    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::Offline);
    assert!(started.elapsed() < FAR_TOO_LONG, "gave up after {:?}", started.elapsed());
    assert_eq!(remote.calls(), 1);
    assert!(!state.online);
    let error = state.last_error.clone().unwrap();
    assert!(error.contains("gave up waiting for the remote"), "{error}");
    assert!(error.contains("KANDO_NETWORK_TIMEOUT"), "{error}");

    assert!(card_path(&f.work, "backlog", "1").exists());
    assert!(card_path(&f.work, "backlog", "2").exists(), "the local card is gone");
    assert_shadow_is_clean(&state.shadow_path);
}

#[test]
fn after_giving_up_the_remote_is_left_alone_for_a_minute() {
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");
    pull(&mut state, &f.kando_dir());
    let remote = SilentRemote::start();
    git(&state.shadow_path, &["remote", "set-url", "origin", &remote.url]);
    state.network_limit = Some(SHORT_LIMIT);
    state.push_limit = Some(SHORT_LIMIT);
    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::Offline);
    assert_eq!(remote.calls(), 1);
    let said = state.last_error.clone();

    // A save made right after that is committed and kept, without another wait.
    write_card(&f.kando_dir(), "backlog", "2", "Saved while the remote is quiet");
    assert_eq!(commit_and_push(&mut state, &f.kando_dir(), "add 2"), PushOutcome::Failed);
    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::Offline);
    assert_eq!(remote.calls(), 1, "the remote was tried again right away");
    assert_eq!(state.last_error, said, "the reason should still be the one to show");
    assert!(git(&state.shadow_path, &["log", "--format=%s", "-1"]).contains("add 2"));

    // A minute later it is tried again. An uptime of under a minute leaves
    // nothing to subtract from, and then this part is skipped.
    if let Some(over_a_minute_ago) = std::time::Instant::now().checked_sub(std::time::Duration::from_secs(61)) {
        state.gave_up_at = Some(over_a_minute_ago);
        assert_eq!(commit_and_push(&mut state, &f.kando_dir(), "again"), PushOutcome::Failed);
        assert_eq!(remote.calls(), 2);
    }
}

#[test]
fn a_push_to_a_remote_that_says_nothing_gives_up_and_keeps_the_commit() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    assert_eq!(pull_shadow(&mut state), SyncStatus::AlreadyUpToDate);
    let remote = SilentRemote::start();
    git(&state.shadow_path, &["remote", "set-url", "origin", &remote.url]);
    // A push has a limit of its own, which the TUI makes shorter for saves.
    state.network_limit = Some(FAR_TOO_LONG);
    state.push_limit = Some(SHORT_LIMIT);

    write_card(&state.shadow_path.join(".kando"), "backlog", "2", "Not pushed yet");
    let started = std::time::Instant::now();
    assert_eq!(commit_and_push_shadow(&mut state, "add 2"), PushOutcome::Failed);
    assert!(started.elapsed() < FAR_TOO_LONG, "gave up after {:?}", started.elapsed());
    assert_eq!(remote.calls(), 1);
    assert!(state.last_error.clone().unwrap().contains("gave up waiting for the remote"));
    assert!(git(&state.shadow_path, &["log", "--format=%s", "-1"]).contains("add 2"));

    // Once the remote answers again the commit goes out.
    git(&state.shadow_path, &["remote", "set-url", "origin", &f.remote.to_string_lossy()]);
    state.gave_up_at = None;
    // A real push needs more than the short limit on a slow machine.
    state.push_limit = Some(FAR_TOO_LONG);
    assert_eq!(commit_and_push_shadow(&mut state, "nothing new"), PushOutcome::Pushed, "{:?}", state.last_error);
    assert!(git(&f.remote, &["ls-tree", "-r", "--name-only", "kando"]).contains("columns/backlog/2.md"));
}

#[test]
fn a_remote_that_answers_clears_the_wait() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    state.network_limit = Some(FAR_TOO_LONG);
    state.gave_up_at = std::time::Instant::now().checked_sub(std::time::Duration::from_secs(61));

    assert_eq!(pull_shadow(&mut state), SyncStatus::AlreadyUpToDate);
    assert!(state.gave_up_at.is_none());
    assert!(state.online);
}

#[test]
fn committing_nothing_is_not_an_error() {
    // Called on every save in the TUI, so the no-change path has to stay quiet
    // rather than reporting a failed empty commit.
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");

    commit_and_push(&mut state, &f.kando_dir(), "nothing to do");
    assert_eq!(state.last_error, None);

    let before = git(&state.shadow_path, &["rev-parse", "HEAD"]);
    commit_and_push(&mut state, &f.kando_dir(), "still nothing");
    assert_eq!(
        git(&state.shadow_path, &["rev-parse", "HEAD"]),
        before,
        "an empty commit was made anyway"
    );
}

#[test]
fn a_failed_push_is_reported_as_a_failure() {
    // The asymmetry that makes this the important one: a failed pull costs you
    // cards you have not received yet, and you find out next time. A failed push
    // reported as success costs you work you believe is already safe.
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");

    write_card(&f.kando_dir(), "backlog", "2", "Unsaved work");
    std::fs::remove_dir_all(&f.remote).unwrap();
    commit_and_push(&mut state, &f.kando_dir(), "add card 2");

    assert!(
        !state.online,
        "a push to a remote that is gone reported success"
    );
    assert!(
        state.last_error.is_some(),
        "push failed with nothing to tell the user"
    );
    // The card must still be on disk: the user's work outlives the failed sync.
    assert!(card_path(&f.work, "backlog", "2").exists());
}

// ── GitSync mode ──────────────────────────────────────────────────────────────
//
// The second board mode, where the shadow clone is the board rather than a
// staging copy of one, so nothing is copied back to a working directory. It is
// live in storage.rs, app.rs and main.rs, and had no test of its own.

/// A shadow for a GitSync board, which needs no local `.kando/` of its own.
fn gitsync_shadow_for(
    fixture: &Fixture,
    branch: &str,
) -> (kando_core::board::sync::SyncState, ShadowGuard) {
    let state = init_shadow_for_gitsync(&fixture.work, branch).expect("init_shadow_for_gitsync");
    let guard = ShadowGuard(state.shadow_path.clone());
    set_identity(&state.shadow_path);
    (state, guard)
}

#[test]
fn a_gitsync_shadow_lands_on_the_requested_branch() {
    let f = fixture("kando", true);
    let (state, _guard) = gitsync_shadow_for(&f, "kando");

    assert_eq!(
        git(&state.shadow_path, &["rev-parse", "--abbrev-ref", "HEAD"]),
        "kando"
    );
    assert!(state.shadow_path.join(".kando/columns/backlog/1.md").exists());
}

#[test]
fn a_card_written_in_a_gitsync_shadow_reaches_the_remote() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");

    // In this mode the shadow is the board, so the card is written there.
    write_card(&state.shadow_path.join(".kando"), "backlog", "2", "Second card");
    commit_and_push_shadow(&mut state, "add card 2");

    assert!(state.online, "push failed: {:?}", state.last_error);
    let fresh = f.clone_as("fresh");
    git(&fresh, &["checkout", "kando"]);
    assert!(
        card_path(&fresh, "backlog", "2").exists(),
        "card 2 never reached the remote from the gitsync shadow"
    );
}

#[test]
fn a_gitsync_pull_receives_a_teammates_card() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");

    let mate = f.clone_as("mate");
    git(&mate, &["checkout", "kando"]);
    write_card(&mate.join(".kando"), "backlog", "7", "From a teammate");
    git(&mate, &["add", "-A"]);
    git(&mate, &["commit", "-m", "add card 7"]);
    git(&mate, &["push", "origin", "kando"]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated);
    assert!(
        state.shadow_path.join(".kando/columns/backlog/7.md").exists(),
        "pull_shadow reported Updated but the card is not in the shadow"
    );
}

#[test]
fn a_failed_gitsync_push_is_reported_as_a_failure() {
    // The same data-safety path as commit_and_push, and the worse of the two:
    // here the shadow is the only copy, with no working directory behind it.
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");

    write_card(&state.shadow_path.join(".kando"), "backlog", "2", "Unsaved work");
    std::fs::remove_dir_all(&f.remote).unwrap();
    commit_and_push_shadow(&mut state, "add card 2");

    assert!(!state.online, "a push to a remote that is gone reported success");
    assert!(state.last_error.is_some(), "push failed with nothing to tell the user");
    assert!(state.shadow_path.join(".kando/columns/backlog/2.md").exists());
}

#[test]
fn a_gitsync_pull_from_an_unreachable_remote_reports_offline() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");

    std::fs::remove_dir_all(&f.remote).unwrap();

    assert_eq!(pull_shadow(&mut state), SyncStatus::Offline);
    assert!(!state.online);
    assert!(state.last_error.is_some());
    assert!(state.shadow_path.join(".kando/columns/backlog/1.md").exists());
}

#[test]
fn shadow_dir_is_scoped_to_the_remote() {
    isolate();
    // Two boards with different remotes must not share a shadow, or one would
    // overwrite the other's cards.
    assert_ne!(
        shadow_dir_for("git@github.com:krfl/one.git"),
        shadow_dir_for("git@github.com:krfl/two.git")
    );
}

#[test]
fn shadows_live_under_the_isolated_home() {
    // If this ever fails, the other tests are writing to the real cache.
    let home = isolate();
    let shadow = shadow_dir_for("git@example.com:krfl/isolation.git");
    assert!(
        shadow.starts_with(home),
        "{} is outside the test home {}",
        shadow.display(),
        home.display()
    );
}

// ── Conflicts ────────────────────────────────────────────────────────────────

/// A teammate rewrites card 1 and pushes it.
fn teammate_retitles_card_1(f: &Fixture, title: &str) {
    let mate = f.clone_as("mate");
    git(&mate, &["checkout", "kando"]);
    write_card(&mate.join(".kando"), "backlog", "1", title);
    git(&mate, &["commit", "-am", "teammate edit"]);
    git(&mate, &["push", "origin", "kando"]);
}

/// Assert the shadow is on its branch with no rebase, no changes and no
/// conflict markers in card 1.
fn assert_shadow_is_clean(shadow: &Path) {
    assert!(!shadow.join(".git/rebase-merge").exists(), "rebase left in progress");
    assert!(!shadow.join(".git/rebase-apply").exists(), "rebase left in progress");
    assert_eq!(git(shadow, &["rev-parse", "--abbrev-ref", "HEAD"]), "kando");
    assert_eq!(git(shadow, &["status", "--porcelain"]), "");
    let card = std::fs::read_to_string(card_path(shadow, "backlog", "1")).unwrap();
    assert!(!card.contains("<<<<<<<"), "conflict markers in the card:\n{card}");
}

#[test]
fn a_conflicting_gitsync_pull_reports_conflict_and_leaves_no_rebase() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");

    write_card(&state.shadow_path.join(".kando"), "backlog", "1", "Ours");
    git(&state.shadow_path, &["commit", "-am", "our edit"]);
    teammate_retitles_card_1(&f, "Theirs");

    assert_eq!(pull_shadow(&mut state), SyncStatus::Conflict);
    assert!(!state.online);
    let err = state.last_error.clone().unwrap_or_default();
    assert!(err.contains("conflict"), "unexpected error: {err:?}");

    assert_shadow_is_clean(&state.shadow_path);
    let card = std::fs::read_to_string(card_path(&state.shadow_path, "backlog", "1")).unwrap();
    assert!(card.contains("Ours"), "our commit was lost:\n{card}");

    // And the next pull is not stuck: it conflicts again rather than failing
    // on a half-finished rebase.
    assert_eq!(pull_shadow(&mut state), SyncStatus::Conflict);
    assert_shadow_is_clean(&state.shadow_path);
}

#[test]
fn a_conflict_keeps_uncommitted_shadow_edits() {
    // pull --autostash sets uncommitted edits aside before rebasing. Aborting
    // the rebase has to bring them back.
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    let shadow_kando = state.shadow_path.join(".kando");

    write_card(&shadow_kando, "backlog", "1", "Ours");
    write_card(&shadow_kando, "backlog", "3", "Committed");
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "our edit"]);
    write_card(&shadow_kando, "backlog", "3", "Not committed yet");
    teammate_retitles_card_1(&f, "Theirs");

    assert_eq!(pull_shadow(&mut state), SyncStatus::Conflict);
    assert!(!state.shadow_path.join(".git/rebase-merge").exists());
    let card3 = std::fs::read_to_string(card_path(&state.shadow_path, "backlog", "3")).unwrap();
    assert!(card3.contains("Not committed yet"), "uncommitted edit lost:\n{card3}");
    assert_eq!(git(&state.shadow_path, &["stash", "list"]), "", "edit left in the stash");
}

#[test]
fn uncommitted_shadow_edits_never_leave_conflict_markers() {
    // Left uncommitted, this edit would be stashed by the pull. git then
    // fast-forwards, fails to put the stash back, leaves conflict markers in
    // the card and still exits 0. Committing it first turns that into an
    // ordinary conflict, which is aborted cleanly.
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");

    write_card(&state.shadow_path.join(".kando"), "backlog", "1", "Ours, uncommitted");
    teammate_retitles_card_1(&f, "Theirs");

    assert_eq!(pull_shadow(&mut state), SyncStatus::Conflict);
    assert!(!state.online);
    assert_shadow_is_clean(&state.shadow_path);
    let card = std::fs::read_to_string(card_path(&state.shadow_path, "backlog", "1")).unwrap();
    assert!(card.contains("Ours, uncommitted"), "our edit was lost:\n{card}");
    assert!(!card.contains("<<<<<<<"), "conflict markers in the card:\n{card}");
    assert_eq!(git(&state.shadow_path, &["stash", "list"]), "", "edit left in the stash");
}

#[test]
fn a_second_checkout_does_not_push_its_stale_board_over_the_remote() {
    // Two checkouts of one repo share a shadow. The first one syncing must
    // not make the second one count as synced: its board would be mirrored
    // into the shadow and delete the cards it does not have.
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");
    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::AlreadyUpToDate);
    assert!(card_path(&state.shadow_path, "backlog", "1").exists());

    let other = tempfile::tempdir().unwrap();
    let other_kando = other.path().join(".kando");
    std::fs::create_dir_all(other_kando.join("columns/backlog")).unwrap();

    pull(&mut state, &other_kando);
    assert!(
        card_path(&state.shadow_path, "backlog", "1").exists(),
        "the empty second board was mirrored over the shadow"
    );
    assert!(other_kando.join("columns/backlog/1.md").exists(), "second checkout did not get the board");
}

#[test]
fn the_first_pull_on_a_new_shadow_takes_the_remote_board() {
    // A board directory that has never synced, on a machine that has never
    // had a shadow: the remote board wins and the local one is not mirrored
    // over it.
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");

    let fresh = tempfile::tempdir().unwrap();
    let fresh_kando = fresh.path().join(".kando");
    std::fs::create_dir_all(fresh_kando.join("columns/backlog")).unwrap();

    pull(&mut state, &fresh_kando);
    assert!(
        card_path(&state.shadow_path, "backlog", "1").exists(),
        "the empty local board was mirrored over the shadow"
    );
    assert!(fresh_kando.join("columns/backlog/1.md").exists(), "the remote board did not arrive");
}

#[test]
fn a_shadow_from_an_older_version_keeps_local_cards_on_the_first_pull() {
    // Older versions kept no list of synced directories. The board that made
    // the shadow has been syncing with it all along, so a card added since
    // its last sync has to survive the pull.
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");
    let list = state.shadow_path.join(".git/kando-synced");
    std::fs::remove_file(&list).expect("a new shadow should start with a list");

    write_card(&f.kando_dir(), "backlog", "2", "Added before the first pull");
    teammate_retitles_card_1(&f, "Theirs");

    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::Updated);
    assert!(
        card_path(&f.work, "backlog", "2").exists(),
        "the card added before the pull was thrown away"
    );
    let first = std::fs::read_to_string(card_path(&f.work, "backlog", "1")).unwrap();
    assert!(first.contains("Theirs"), "the teammate's edit did not arrive:\n{first}");
    assert!(list.exists(), "the directory was not listed after its first pull");
}

#[test]
fn a_conflicting_local_pull_reports_conflict_and_keeps_the_board() {
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");
    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::AlreadyUpToDate);

    write_card(&f.kando_dir(), "backlog", "1", "Ours");
    teammate_retitles_card_1(&f, "Theirs");

    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::Conflict);
    assert_shadow_is_clean(&state.shadow_path);
    let local = std::fs::read_to_string(card_path(&f.work, "backlog", "1")).unwrap();
    assert!(local.contains("Ours"), "the local edit was overwritten:\n{local}");
    assert!(!local.contains("<<<<<<<"));
}

#[test]
fn init_repairs_a_shadow_stuck_in_a_rebase() {
    let f = fixture("kando", true);
    let (state, _guard) = gitsync_shadow_for(&f, "kando");

    // Get the shadow stuck the way older versions left it.
    write_card(&state.shadow_path.join(".kando"), "backlog", "1", "Ours");
    git(&state.shadow_path, &["commit", "-am", "our edit"]);
    teammate_retitles_card_1(&f, "Theirs");
    let out = git_command(&state.shadow_path, &["pull", "--rebase", "--autostash"])
        .output()
        .unwrap();
    assert!(!out.status.success(), "setup expected the pull to conflict");
    assert!(state.shadow_path.join(".git/rebase-merge").exists());

    let state = init_shadow_for_gitsync(&f.work, "kando").expect("init on a stuck shadow");
    assert_shadow_is_clean(&state.shadow_path);
}

// ── Activity log ─────────────────────────────────────────────────────────────

fn append_line(path: &Path, line: &str) {
    use std::io::Write;
    let mut file = std::fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(path)
        .unwrap();
    writeln!(file, "{line}").unwrap();
}

/// A fixture whose board already has an activity log on the remote.
fn fixture_with_log() -> Fixture {
    let f = fixture("kando", true);
    append_line(&f.kando_dir().join("activity.log"), r#"{"action":"start"}"#);
    git(&f.work, &["add", "-A"]);
    git(&f.work, &["commit", "-m", "log"]);
    git(&f.work, &["push", "origin", "kando"]);
    f
}

fn teammate_appends_to_log(f: &Fixture, line: &str) {
    let mate = f.clone_as("mate");
    git(&mate, &["checkout", "kando"]);
    append_line(&mate.join(".kando/activity.log"), line);
    git(&mate, &["commit", "-am", "teammate log"]);
    git(&mate, &["push", "origin", "kando"]);
}

#[test]
fn concurrent_activity_log_appends_merge_in_a_gitsync_shadow() {
    let f = fixture_with_log();
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");

    append_line(&state.shadow_path.join(".kando/activity.log"), r#"{"who":"us"}"#);
    git(&state.shadow_path, &["commit", "-am", "our log"]);
    teammate_appends_to_log(&f, r#"{"who":"them"}"#);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    let log = std::fs::read_to_string(state.shadow_path.join(".kando/activity.log")).unwrap();
    assert!(log.contains(r#"{"who":"us"}"#), "{log}");
    assert!(log.contains(r#"{"who":"them"}"#), "{log}");
    assert!(!log.contains("<<<<<<<"), "{log}");

    // The rule lives in .git/info, so nothing new is committed for it.
    assert!(!state.shadow_path.join(".gitattributes").exists());
}

#[test]
fn concurrent_activity_log_appends_merge_in_local_mode() {
    let f = fixture_with_log();
    let (mut state, _guard) = shadow_for(&f, "kando");
    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::AlreadyUpToDate);

    append_line(&f.kando_dir().join("activity.log"), r#"{"who":"us"}"#);
    teammate_appends_to_log(&f, r#"{"who":"them"}"#);

    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::Updated, "{:?}", state.last_error);
    let log = std::fs::read_to_string(f.kando_dir().join("activity.log")).unwrap();
    assert!(log.contains(r#"{"who":"us"}"#), "{log}");
    assert!(log.contains(r#"{"who":"them"}"#), "{log}");
}

// ── Local mode pull keeps local work ─────────────────────────────────────────

#[test]
fn a_card_added_to_the_board_directly_survives_a_pull() {
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");
    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::AlreadyUpToDate);

    // What `kando add` does in Local mode: write the file, sync nothing.
    write_card(&f.kando_dir(), "backlog", "5", "Added by the CLI");

    pull(&mut state, &f.kando_dir());
    assert!(
        card_path(&f.work, "backlog", "5").exists(),
        "pull deleted a card that was never synced"
    );
    let committed = git(&state.shadow_path, &["show", "HEAD:.kando/columns/backlog/5.md"]);
    assert!(committed.contains("Added by the CLI"));
}

#[test]
fn local_toml_survives_the_first_pull_on_a_fresh_shadow() {
    let f = fixture("kando", true);
    std::fs::write(f.kando_dir().join(".gitignore"), "local.toml\nscratch/\n").unwrap();
    git(&f.work, &["add", "-A"]);
    git(&f.work, &["commit", "-m", "ignore local files"]);
    git(&f.work, &["push", "origin", "kando"]);

    std::fs::write(f.kando_dir().join("local.toml"), "focus_mode = true\n").unwrap();
    std::fs::create_dir_all(f.kando_dir().join("scratch")).unwrap();
    std::fs::write(f.kando_dir().join("scratch/notes.txt"), "mine").unwrap();

    let (mut state, _guard) = shadow_for(&f, "kando");
    pull(&mut state, &f.kando_dir());

    assert_eq!(
        std::fs::read_to_string(f.kando_dir().join("local.toml")).unwrap(),
        "focus_mode = true\n"
    );
    assert!(f.kando_dir().join("scratch/notes.txt").exists());

    // Pushing and pulling again neither moves them into the shadow nor loses them.
    commit_and_push(&mut state, &f.kando_dir(), "sync");
    pull(&mut state, &f.kando_dir());
    assert!(!state.shadow_path.join(".kando/local.toml").exists());
    assert!(f.kando_dir().join("local.toml").exists());
    assert!(f.kando_dir().join("scratch/notes.txt").exists());
}

/// The lock is held the whole time, as it is in real use. On Windows a file
/// that is locked cannot even be read, so a sync that tried to copy it would
/// fail.
#[test]
fn the_lock_file_stays_out_of_a_sync() {
    use kando_core::{BoardContext, BoardMode};

    let f = fixture("kando", true);
    let ctx = BoardContext {
        kando_dir: f.kando_dir(),
        project_root: f.work.clone(),
        mode: BoardMode::Local,
    };
    let _lock = ctx.lock(std::time::Duration::ZERO).unwrap();
    // Without the ignore entry, so nothing but kando itself keeps it local.
    std::fs::remove_file(f.kando_dir().join(".gitignore")).unwrap();

    let (mut state, _guard) = shadow_for(&f, "kando");
    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::AlreadyUpToDate);
    assert!(f.kando_dir().join(".lock").exists(), "the first pull removed the lock file");
    write_card(&f.kando_dir(), "backlog", "2", "Second card");
    assert_eq!(commit_and_push(&mut state, &f.kando_dir(), "sync"), PushOutcome::Pushed);
    pull(&mut state, &f.kando_dir());

    assert!(f.kando_dir().join(".lock").exists(), "the pull removed the lock file");
    assert!(!state.shadow_path.join(".kando/.lock").exists());
    let on_remote = git(&f.remote, &["ls-tree", "-r", "--name-only", "kando"]);
    assert!(on_remote.contains(".kando/columns/backlog/2.md"), "{on_remote}");
    assert!(!on_remote.contains(".lock"), "{on_remote}");
}

/// Two checkouts of one repository, each with a local board, sync through one
/// shadow clone. While one of them is at it the other has to wait, or it
/// would commit a board that is only half copied in.
#[test]
fn a_local_board_waits_for_the_shadow_clone_it_shares() {
    use kando_core::{BoardContext, BoardMode};

    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");
    pull(&mut state, &f.kando_dir());
    // Whoever works in the shadow clone holds this lock. For a git-synced
    // board it is the board's own lock.
    let shadow_user = BoardContext {
        kando_dir: state.shadow_path.join(".kando"),
        project_root: f.work.clone(),
        mode: BoardMode::GitSync { shadow_root: state.shadow_path.clone(), branch: "kando".into() },
    };
    let held = shadow_user.lock(std::time::Duration::ZERO).unwrap();

    let kando_dir = f.kando_dir();
    let in_shadow = card_path(&state.shadow_path, "backlog", "2");
    let syncing = std::thread::spawn(move || {
        write_card(&kando_dir, "backlog", "2", "Second card");
        let pulled = pull(&mut state, &kando_dir);
        let pushed = commit_and_push(&mut state, &kando_dir, "sync");
        (pulled, pushed)
    });
    std::thread::sleep(std::time::Duration::from_secs(1));
    assert!(!syncing.is_finished(), "the sync went ahead in a shadow clone someone else was using");
    // The pull copies the board into the shadow clone before anything else.
    assert!(!in_shadow.exists(), "the pull went ahead in a shadow clone someone else was using");

    drop(held);
    let (pulled, pushed) = syncing.join().unwrap();
    assert_ne!(pulled, SyncStatus::Offline);
    assert_eq!(pushed, PushOutcome::Pushed);
    assert!(git(&f.remote, &["ls-tree", "-r", "--name-only", "kando"]).contains("columns/backlog/2.md"));
}

#[test]
fn a_remote_change_and_a_local_change_both_survive_one_pull() {
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");
    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::AlreadyUpToDate);

    write_card(&f.kando_dir(), "backlog", "5", "Mine");
    let mate = f.clone_as("mate");
    git(&mate, &["checkout", "kando"]);
    write_card(&mate.join(".kando"), "backlog", "7", "Theirs");
    git(&mate, &["add", "-A"]);
    git(&mate, &["commit", "-m", "add card 7"]);
    git(&mate, &["push", "origin", "kando"]);

    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::Updated);
    assert!(card_path(&f.work, "backlog", "5").exists(), "local card lost");
    assert!(card_path(&f.work, "backlog", "7").exists(), "remote card missing");
}

#[test]
fn local_changes_committed_by_pull_go_out_with_the_next_push() {
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");
    pull(&mut state, &f.kando_dir());

    write_card(&f.kando_dir(), "backlog", "5", "Mine");
    pull(&mut state, &f.kando_dir());

    // Nothing is left to commit, but the commit pull made is still unpushed.
    assert_eq!(
        commit_and_push(&mut state, &f.kando_dir(), "sync"),
        PushOutcome::Pushed,
        "{:?}",
        state.last_error
    );
    let fresh = f.clone_as("fresh");
    git(&fresh, &["checkout", "kando"]);
    assert!(card_path(&fresh, "backlog", "5").exists());
}

#[test]
fn a_commit_whose_push_failed_goes_out_later_without_a_new_change() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    assert_eq!(pull_shadow(&mut state), SyncStatus::AlreadyUpToDate);
    assert_eq!(push_pending(&mut state), PushOutcome::NothingToPush);

    // The remote is out of reach for one push.
    let away = f.remote.with_extension("away");
    std::fs::rename(&f.remote, &away).unwrap();
    write_card(&state.shadow_path.join(".kando"), "backlog", "2", "Pushed late");
    assert_eq!(commit_and_push_shadow(&mut state, "add 2"), PushOutcome::Failed);
    std::fs::rename(&away, &f.remote).unwrap();

    // The remote answers the pull again. Nothing came in, though git words
    // that differently when there is a commit waiting to go out.
    assert!(matches!(pull_shadow(&mut state), SyncStatus::Updated | SyncStatus::AlreadyUpToDate));
    assert_eq!(push_pending(&mut state), PushOutcome::Pushed);
    assert!(git(&f.remote, &["ls-tree", "-r", "--name-only", "kando"]).contains("columns/backlog/2.md"));
    assert!(state.online);
}

// ── Commit failures ──────────────────────────────────────────────────────────

/// Leave the shadow with no identity at all. HOME is already empty, and
/// useConfigOnly stops git from making one up from the host name.
fn remove_identity(shadow: &Path) {
    git(shadow, &["config", "--unset", "user.name"]);
    git(shadow, &["config", "--unset", "user.email"]);
    git(shadow, &["config", "user.useConfigOnly", "true"]);
}

#[test]
fn a_failed_commit_is_reported_as_a_failure() {
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");
    remove_identity(&state.shadow_path);

    write_card(&f.kando_dir(), "backlog", "2", "Unsaved work");
    assert_eq!(
        commit_and_push(&mut state, &f.kando_dir(), "add card 2"),
        PushOutcome::Failed
    );
    assert!(!state.online, "a failed commit left sync looking healthy");
    assert!(
        state.last_error.as_deref().is_some_and(|e| !e.is_empty()),
        "commit failed with nothing to tell the user"
    );
}

#[test]
fn a_failed_commit_in_a_gitsync_shadow_is_reported_as_a_failure() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    remove_identity(&state.shadow_path);

    write_card(&state.shadow_path.join(".kando"), "backlog", "2", "Unsaved work");
    assert_eq!(commit_and_push_shadow(&mut state, "add card 2"), PushOutcome::Failed);
    assert!(!state.online);
    assert!(state.last_error.as_deref().is_some_and(|e| !e.is_empty()));
    assert!(state.shadow_path.join(".kando/columns/backlog/2.md").exists());
}

#[test]
fn a_failed_git_add_is_reported_as_a_failure() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    // Another git process holding the index makes `git add` fail.
    std::fs::write(state.shadow_path.join(".git/index.lock"), "").unwrap();

    write_card(&state.shadow_path.join(".kando"), "backlog", "2", "Unsaved work");
    assert_eq!(commit_and_push_shadow(&mut state, "add card 2"), PushOutcome::Failed);
    assert!(!state.online);
    let err = state.last_error.clone().unwrap_or_default();
    assert!(err.contains("index.lock"), "unexpected error: {err:?}");
}

#[test]
fn a_failed_commit_during_pull_leaves_the_board_alone() {
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");
    pull(&mut state, &f.kando_dir());
    remove_identity(&state.shadow_path);

    write_card(&f.kando_dir(), "backlog", "5", "Mine");
    teammate_retitles_card_1(&f, "Theirs");

    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::Offline);
    assert!(state.last_error.is_some());
    assert!(card_path(&f.work, "backlog", "5").exists());
    let card1 = std::fs::read_to_string(card_path(&f.work, "backlog", "1")).unwrap();
    assert!(card1.contains("First card"), "pull copied back after a failed commit");
}

// ── Hardening ────────────────────────────────────────────────────────────────

#[test]
fn an_invalid_branch_is_rejected_before_anything_is_cloned() {
    let f = fixture("kando", true);
    let shadow = shadow_dir_for(&f.remote.to_string_lossy());
    let _guard = ShadowGuard(shadow.clone());

    for bad in ["--force", "-f", "a b", ""] {
        assert!(
            matches!(init_shadow(&f.kando_dir(), bad), Err(SyncError::InvalidBranch { .. })),
            "init_shadow accepted {bad:?}"
        );
        assert!(
            matches!(init_shadow_for_gitsync(&f.work, bad), Err(SyncError::InvalidBranch { .. })),
            "init_shadow_for_gitsync accepted {bad:?}"
        );
    }
    assert!(!shadow.exists(), "a shadow was created for an invalid branch");
}

#[test]
fn a_locally_created_branch_gets_an_upstream_on_first_push() {
    let f = fixture("kando", false);
    let (mut state, _guard) = shadow_for(&f, "kando");

    write_card(&f.kando_dir(), "backlog", "2", "Second card");
    assert_eq!(
        commit_and_push(&mut state, &f.kando_dir(), "first sync"),
        PushOutcome::Pushed
    );
    assert_eq!(
        git(&state.shadow_path, &["rev-parse", "--abbrev-ref", "kando@{upstream}"]),
        "origin/kando"
    );

    // With the upstream set, a teammate's card arrives on the next pull.
    let mate = f.clone_as("mate");
    git(&mate, &["checkout", "kando"]);
    write_card(&mate.join(".kando"), "backlog", "7", "From a teammate");
    git(&mate, &["add", "-A"]);
    git(&mate, &["commit", "-m", "add card 7"]);
    git(&mate, &["push", "origin", "kando"]);
    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::Updated);
    assert!(card_path(&f.work, "backlog", "7").exists());
}

#[test]
fn an_unreadable_shadow_remote_keeps_the_shadow() {
    // The shadow can hold commits that never reached the remote. Failing to
    // read its remote is no reason to delete it.
    let f = fixture("kando", true);
    let (state, _guard) = gitsync_shadow_for(&f, "kando");
    write_card(&state.shadow_path.join(".kando"), "backlog", "9", "Unpushed");
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "unpushed"]);
    git(&state.shadow_path, &["remote", "remove", "origin"]);

    assert!(init_shadow_for_gitsync(&f.work, "kando").is_err());
    assert!(init_shadow(&f.kando_dir(), "kando").is_err());
    assert!(state.shadow_path.join(".kando/columns/backlog/9.md").exists());
    assert_eq!(git(&state.shadow_path, &["log", "-1", "--format=%s"]), "unpushed");
}

#[test]
fn a_git_dir_in_the_environment_does_not_redirect_sync() {
    // GIT_DIR has to be in the environment kando starts with, and setting it in
    // this process would leak into every other test. Run the real check in a
    // child test process that starts with it set.
    isolate();
    let output = Command::new(std::env::current_exe().unwrap())
        .args(["--exact", "inherited_git_dir_child", "--ignored", "--test-threads=1"])
        .env("GIT_DIR", "/nonexistent/kando-bogus-git-dir")
        .env("GIT_WORK_TREE", "/nonexistent/kando-bogus-work-tree")
        .env("GIT_INDEX_FILE", "/nonexistent/kando-bogus-index")
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success() && stdout.contains("1 passed"),
        "child test failed:\n{stdout}\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
#[ignore = "run by a_git_dir_in_the_environment_does_not_redirect_sync"]
fn inherited_git_dir_child() {
    if std::env::var_os("GIT_DIR").is_none() {
        return;
    }
    let f = fixture("kando", true);
    let (mut state, _guard) = shadow_for(&f, "kando");

    let mate = f.clone_as("mate");
    git(&mate, &["checkout", "kando"]);
    write_card(&mate.join(".kando"), "backlog", "7", "From a teammate");
    git(&mate, &["add", "-A"]);
    git(&mate, &["commit", "-m", "add card 7"]);
    git(&mate, &["push", "origin", "kando"]);

    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::Updated, "{:?}", state.last_error);
    assert!(card_path(&f.work, "backlog", "7").exists());

    write_card(&f.kando_dir(), "backlog", "8", "Ours");
    assert_eq!(
        commit_and_push(&mut state, &f.kando_dir(), "add card 8"),
        PushOutcome::Pushed,
        "{:?}",
        state.last_error
    );
}

// ── The same card id handed out twice ────────────────────────────────────────

/// A board config with the given `next_card_id`.
fn write_config(kando_dir: &Path, next_card_id: u32) {
    std::fs::create_dir_all(kando_dir).unwrap();
    std::fs::write(
        kando_dir.join("config.toml"),
        format!(
            "[board]\nname = \"Test\"\nnext_card_id = {next_card_id}\n\n[[columns]]\nslug = \"backlog\"\norder = 0\n\n[[columns]]\nslug = \"done\"\norder = 1\n"
        ),
    )
    .unwrap();
}

/// A fixture whose board has a config, with card 1 in it and 2 up next.
fn fixture_with_config() -> Fixture {
    let f = fixture("kando", true);
    write_config(&f.kando_dir(), 2);
    git(&f.work, &["add", "-A"]);
    git(&f.work, &["commit", "-m", "add config"]);
    git(&f.work, &["push", "origin", "kando"]);
    f
}

/// A teammate adds cards with the given ids and titles to a column, counts
/// `next_card_id` up when the board has a config, and pushes.
fn teammate_adds(f: &Fixture, name: &str, column: &str, cards: &[(&str, &str)]) {
    let mate = f.clone_as(name);
    git(&mate, &["checkout", "kando"]);
    let kando_dir = mate.join(".kando");
    for (id, title) in cards {
        write_card(&kando_dir, column, id, title);
    }
    if kando_dir.join("config.toml").exists() {
        let highest = cards.iter().map(|(id, _)| id.parse::<u32>().unwrap()).max().unwrap();
        write_config(&kando_dir, highest + 1);
    }
    git(&mate, &["add", "-A"]);
    git(&mate, &["commit", "-m", "teammate adds cards"]);
    git(&mate, &["push", "origin", "kando"]);
}

fn title_of(path: &Path) -> String {
    let card = std::fs::read_to_string(path).unwrap_or_else(|e| panic!("{}: {e}", path.display()));
    let line = card.lines().find(|l| l.starts_with("title = ")).expect("no title line");
    line.trim_start_matches("title = ").trim_matches('"').to_string()
}

fn id_of(path: &Path) -> String {
    let card = std::fs::read_to_string(path).unwrap();
    let line = card.lines().find(|l| l.starts_with("id = ")).expect("no id line");
    line.trim_start_matches("id = ").trim_matches('"').to_string()
}

fn next_card_id(kando_dir: &Path) -> u32 {
    let config = std::fs::read_to_string(kando_dir.join("config.toml")).unwrap();
    let line = config.lines().find(|l| l.starts_with("next_card_id")).unwrap();
    line.split('=').nth(1).unwrap().trim().parse().unwrap()
}

fn renumbered(from: &str, to: &str, title: &str) -> kando_core::board::sync::Renumbered {
    kando_core::board::sync::Renumbered { from: from.into(), to: to.into(), title: title.into() }
}

#[test]
fn a_card_with_an_id_the_remote_also_handed_out_gets_the_next_free_id() {
    let f = fixture_with_config();
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    let board = state.shadow_path.join(".kando");

    // Both sides add card 2 to the same column without seeing each other.
    write_card(&board, "backlog", "2", "Mine");
    write_config(&board, 3);
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "Add card #2 \"Mine\""]);
    teammate_adds(&f, "mate", "backlog", &[("2", "Theirs")]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    assert!(state.online);
    assert_eq!(state.last_error, None);
    assert_eq!(state.renumbered, vec![renumbered("2", "3", "Mine")]);

    // The card that reached the remote first keeps its number.
    assert_eq!(title_of(&card_path(&state.shadow_path, "backlog", "2")), "Theirs");
    let mine = card_path(&state.shadow_path, "backlog", "3");
    assert_eq!(title_of(&mine), "Mine");
    assert_eq!(id_of(&mine), "3");
    assert_eq!(next_card_id(&board), 4);
    assert_shadow_is_clean(&state.shadow_path);
    // The one commit made here keeps its message.
    let subjects = git(&state.shadow_path, &["log", "--format=%s", "@{upstream}..HEAD"]);
    assert!(subjects.lines().any(|l| l == "Add card #2 \"Mine\""), "{subjects}");

    // And it goes out like any other change.
    assert_eq!(commit_and_push_shadow(&mut state, "sync"), PushOutcome::Pushed, "{:?}", state.last_error);
    let fresh = f.clone_as("fresh");
    git(&fresh, &["checkout", "kando"]);
    assert_eq!(title_of(&card_path(&fresh, "backlog", "2")), "Theirs");
    assert_eq!(title_of(&card_path(&fresh, "backlog", "3")), "Mine");
    assert_eq!(next_card_id(&fresh.join(".kando")), 4);
}

#[test]
fn the_same_id_in_two_columns_is_renumbered_too() {
    // git sees no conflict here, and the board would end up with two cards 2.
    let f = fixture_with_config();
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    let board = state.shadow_path.join(".kando");

    write_card(&board, "done", "2", "Mine");
    write_config(&board, 3);
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add card 2"]);
    teammate_adds(&f, "mate", "backlog", &[("2", "Theirs")]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    assert_eq!(state.renumbered, vec![renumbered("2", "3", "Mine")]);
    assert_eq!(title_of(&card_path(&state.shadow_path, "backlog", "2")), "Theirs");
    assert!(!card_path(&state.shadow_path, "done", "2").exists(), "the old file is still there");
    assert_eq!(id_of(&card_path(&state.shadow_path, "done", "3")), "3");
    assert_eq!(next_card_id(&board), 4);
    assert_shadow_is_clean(&state.shadow_path);
}

#[test]
fn several_clashing_cards_get_ids_above_everything_on_both_sides() {
    let f = fixture_with_config();
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    let board = state.shadow_path.join(".kando");

    // Two commits here, three cards there.
    write_card(&board, "backlog", "2", "Mine A");
    write_config(&board, 3);
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add card 2"]);
    write_card(&board, "backlog", "3", "Mine B");
    write_config(&board, 4);
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add card 3"]);
    teammate_adds(&f, "mate", "backlog", &[("2", "Theirs A"), ("3", "Theirs B"), ("4", "Theirs C")]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    assert_eq!(
        state.renumbered,
        vec![renumbered("2", "5", "Mine A"), renumbered("3", "6", "Mine B")]
    );
    for (id, title) in [("2", "Theirs A"), ("3", "Theirs B"), ("4", "Theirs C"), ("5", "Mine A"), ("6", "Mine B")] {
        let path = card_path(&state.shadow_path, "backlog", id);
        assert_eq!(title_of(&path), title);
        assert_eq!(id_of(&path), id);
    }
    assert_eq!(next_card_id(&board), 7);
    assert_shadow_is_clean(&state.shadow_path);
}

#[test]
fn renumbering_changes_nothing_in_the_card_but_its_id() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");

    let original = "---\nid = \"2\"\ntitle = \"Mine\"\nextra = \"kept\"\n---\n\nid = \"2\" in the body stays\n";
    std::fs::write(card_path(&state.shadow_path, "backlog", "2"), original).unwrap();
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add card 2"]);
    teammate_adds(&f, "mate", "backlog", &[("2", "Theirs")]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    let card = std::fs::read_to_string(card_path(&state.shadow_path, "backlog", "3")).unwrap();
    assert_eq!(card, original.replacen("id = \"2\"", "id = \"3\"", 1));
}

#[test]
fn a_renumbered_card_is_noted_in_the_activity_log() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");

    write_card(&state.shadow_path.join(".kando"), "backlog", "2", "Mine");
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add card 2"]);
    teammate_adds(&f, "mate", "backlog", &[("2", "Theirs")]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    let log = std::fs::read_to_string(state.shadow_path.join(".kando/activity.log")).unwrap();
    let line = log.lines().last().unwrap();
    assert!(line.contains("\"action\":\"renumber\""), "{line}");
    assert!(line.contains("\"id\":\"3\""), "{line}");
    assert!(line.contains("\"from\":\"2\""), "{line}");
    assert_shadow_is_clean(&state.shadow_path);
}

#[test]
fn an_id_clash_next_to_a_real_conflict_leaves_everything_as_it_was() {
    let f = fixture_with_config();
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    let board = state.shadow_path.join(".kando");

    write_card(&board, "backlog", "1", "Ours");
    write_card(&board, "backlog", "2", "Mine");
    write_config(&board, 3);
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "our changes"]);
    let ours = git(&state.shadow_path, &["rev-parse", "HEAD"]);

    let mate = f.clone_as("mate");
    git(&mate, &["checkout", "kando"]);
    write_card(&mate.join(".kando"), "backlog", "1", "Theirs");
    write_card(&mate.join(".kando"), "backlog", "2", "Their card");
    write_config(&mate.join(".kando"), 3);
    git(&mate, &["add", "-A"]);
    git(&mate, &["commit", "-m", "their changes"]);
    git(&mate, &["push", "origin", "kando"]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Conflict);
    assert!(state.renumbered.is_empty());
    assert_eq!(git(&state.shadow_path, &["rev-parse", "HEAD"]), ours);
    assert_shadow_is_clean(&state.shadow_path);
    assert_eq!(title_of(&card_path(&state.shadow_path, "backlog", "2")), "Mine");
    assert!(!card_path(&state.shadow_path, "backlog", "3").exists());
    assert_eq!(next_card_id(&board), 3);
}

#[test]
fn an_id_the_remote_used_and_threw_away_is_not_reused_either() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");

    write_card(&state.shadow_path.join(".kando"), "backlog", "2", "Mine");
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add card 2"]);

    // The teammate's card 2 is already in the trash when it arrives.
    let mate = f.clone_as("mate");
    git(&mate, &["checkout", "kando"]);
    let trash = mate.join(".kando/trash");
    std::fs::create_dir_all(&trash).unwrap();
    std::fs::write(trash.join("2.md"), "---\nid = \"2\"\ntitle = \"Theirs\"\n---\n").unwrap();
    git(&mate, &["add", "-A"]);
    git(&mate, &["commit", "-m", "add and delete card 2"]);
    git(&mate, &["push", "origin", "kando"]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    assert_eq!(state.renumbered, vec![renumbered("2", "3", "Mine")]);
    assert!(state.shadow_path.join(".kando/trash/2.md").exists());
    assert_eq!(title_of(&card_path(&state.shadow_path, "backlog", "3")), "Mine");
}

#[test]
fn a_pull_with_new_cards_on_one_side_only_renumbers_nothing() {
    let f = fixture_with_config();
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");

    // An edit here, a new card there.
    write_card(&state.shadow_path.join(".kando"), "backlog", "1", "Edited");
    git(&state.shadow_path, &["commit", "-am", "edit card 1"]);
    teammate_adds(&f, "mate", "backlog", &[("2", "Theirs")]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    assert!(state.renumbered.is_empty());
    assert_eq!(title_of(&card_path(&state.shadow_path, "backlog", "1")), "Edited");
    assert_eq!(title_of(&card_path(&state.shadow_path, "backlog", "2")), "Theirs");
    assert_eq!(next_card_id(&state.shadow_path.join(".kando")), 3);
}

#[test]
fn a_local_board_gets_both_cards_after_an_id_clash() {
    let f = fixture_with_config();
    let (mut state, _guard) = shadow_for(&f, "kando");
    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::AlreadyUpToDate);

    write_card(&f.kando_dir(), "backlog", "2", "Mine");
    write_config(&f.kando_dir(), 3);
    teammate_adds(&f, "mate", "backlog", &[("2", "Theirs")]);

    assert_eq!(pull(&mut state, &f.kando_dir()), SyncStatus::Updated, "{:?}", state.last_error);
    assert_eq!(state.renumbered, vec![renumbered("2", "3", "Mine")]);
    assert_eq!(title_of(&card_path(&f.work, "backlog", "2")), "Theirs");
    assert_eq!(title_of(&card_path(&f.work, "backlog", "3")), "Mine");
    assert_eq!(id_of(&card_path(&f.work, "backlog", "3")), "3");
    assert_eq!(next_card_id(&f.kando_dir()), 4);

    assert_eq!(
        commit_and_push(&mut state, &f.kando_dir(), "sync"),
        PushOutcome::Pushed,
        "{:?}",
        state.last_error
    );
    let fresh = f.clone_as("fresh");
    git(&fresh, &["checkout", "kando"]);
    assert_eq!(title_of(&card_path(&fresh, "backlog", "3")), "Mine");
}

#[test]
fn the_notice_names_every_renumbered_card() {
    use kando_core::board::sync::{renumbered_notice, renumbered_short_notice};
    assert_eq!(renumbered_short_notice(&[]), None);
    assert_eq!(renumbered_short_notice(&[renumbered("2", "3", "Mine")]).unwrap(), "Renumbered: 2 to 3");
    assert_eq!(
        renumbered_short_notice(&[renumbered("2", "5", "A"), renumbered("3", "6", "B")]).unwrap(),
        "Renumbered: 2 to 5, 3 to 6"
    );
    assert_eq!(renumbered_notice(&[]), None);
    assert_eq!(
        renumbered_notice(&[renumbered("2", "3", "Mine")]).unwrap(),
        "Your card 2 \"Mine\" is now card 3, because the remote already had a card 2."
    );
    assert_eq!(
        renumbered_notice(&[
            renumbered("2", "5", "A"),
            renumbered("3", "6", "B"),
            renumbered("4", "7", "C")
        ])
        .unwrap(),
        "Your card 2 \"A\" is now card 5, your card 3 \"B\" is now card 6 and your card 4 \"C\" is now card 7, because the remote already had cards with those ids."
    );
}

#[test]
fn an_id_clash_with_log_lines_on_both_sides_keeps_every_line() {
    let f = fixture_with_log();
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    let board = state.shadow_path.join(".kando");

    write_card(&board, "backlog", "2", "Mine");
    append_line(&board.join("activity.log"), r#"{"action":"create","id":"2","title":"Mine"}"#);
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add card 2"]);

    let mate = f.clone_as("mate");
    git(&mate, &["checkout", "kando"]);
    write_card(&mate.join(".kando"), "backlog", "2", "Theirs");
    append_line(&mate.join(".kando/activity.log"), r#"{"action":"create","id":"2","title":"Theirs"}"#);
    git(&mate, &["add", "-A"]);
    git(&mate, &["commit", "-m", "add card 2"]);
    git(&mate, &["push", "origin", "kando"]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    assert_eq!(state.renumbered, vec![renumbered("2", "3", "Mine")]);
    let log = std::fs::read_to_string(board.join("activity.log")).unwrap();
    for part in [r#""action":"start""#, r#""title":"Mine""#, r#""title":"Theirs""#, r#""action":"renumber""#] {
        assert!(log.contains(part), "{part} is missing from the log:\n{log}");
    }
    assert!(!log.contains("<<<<<<<"), "{log}");
    assert_shadow_is_clean(&state.shadow_path);
}

#[test]
fn a_new_id_is_above_the_remote_cards_on_a_board_without_a_counter() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");

    write_card(&state.shadow_path.join(".kando"), "backlog", "2", "Mine");
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add card 2"]);
    teammate_adds(&f, "mate", "backlog", &[("2", "Theirs A"), ("3", "Theirs B"), ("4", "Theirs C")]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    assert_eq!(state.renumbered, vec![renumbered("2", "5", "Mine")]);
    assert_eq!(title_of(&card_path(&state.shadow_path, "backlog", "4")), "Theirs C");
}

#[test]
fn a_new_id_is_not_below_the_counter_on_the_remote() {
    // The remote has handed out ids up to 8 and the cards are gone again, so
    // only its counter still knows.
    let f = fixture_with_config();
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    let board = state.shadow_path.join(".kando");

    write_card(&board, "done", "2", "Mine");
    write_config(&board, 3);
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add card 2"]);

    let mate = f.clone_as("mate");
    git(&mate, &["checkout", "kando"]);
    write_card(&mate.join(".kando"), "backlog", "2", "Theirs");
    write_config(&mate.join(".kando"), 9);
    git(&mate, &["add", "-A"]);
    git(&mate, &["commit", "-m", "their cards"]);
    git(&mate, &["push", "origin", "kando"]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    assert_eq!(state.renumbered, vec![renumbered("2", "9", "Mine")]);
    assert_eq!(next_card_id(&board), 10);
}

#[test]
fn the_very_same_card_file_on_both_sides_is_one_card() {
    // For example a card that came in over another route, like a restored
    // backup. Nothing clashes, so nothing is renumbered.
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");

    write_card(&state.shadow_path.join(".kando"), "backlog", "2", "Same");
    write_card(&state.shadow_path.join(".kando"), "backlog", "1", "Edited here");
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add card 2"]);
    teammate_adds(&f, "mate", "backlog", &[("2", "Same")]);

    assert_ne!(pull_shadow(&mut state), SyncStatus::Offline, "{:?}", state.last_error);
    assert!(state.renumbered.is_empty(), "{:?}", state.renumbered);
    assert!(!card_path(&state.shadow_path, "backlog", "3").exists());
    assert_eq!(title_of(&card_path(&state.shadow_path, "backlog", "2")), "Same");
}

/// Put a card straight into the trash of a board, the way a delete leaves it.
fn write_trashed_card(kando_dir: &Path, id: &str, title: &str) {
    let trash = kando_dir.join("trash");
    std::fs::create_dir_all(&trash).unwrap();
    std::fs::write(trash.join(format!("{id}.md")), format!("---\nid = \"{id}\"\ntitle = \"{title}\"\n---\n")).unwrap();
    std::fs::write(
        trash.join("_meta.toml"),
        format!("[[entries]]\nid = \"{id}\"\ndeleted = \"2026-01-01T00:00:00Z\"\nfrom_column = \"done\"\ntitle = \"{title}\"\n"),
    )
    .unwrap();
}

#[test]
fn a_card_made_and_deleted_here_gets_a_new_id_in_the_trash() {
    // Otherwise restoring it later would put a second card 2 on the board.
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    let board = state.shadow_path.join(".kando");

    write_trashed_card(&board, "2", "Mine");
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add and delete card 2"]);
    teammate_adds(&f, "mate", "backlog", &[("2", "Theirs")]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    assert_eq!(state.renumbered, vec![renumbered("2", "3", "Mine")]);
    assert!(!board.join("trash/2.md").exists());
    assert_eq!(id_of(&board.join("trash/3.md")), "3");
    let trash = kando_core::board::storage::load_trash(&board);
    assert_eq!(trash.len(), 1);
    assert_eq!((trash[0].id.as_str(), trash[0].title.as_str()), ("3", "Mine"));
    assert_shadow_is_clean(&state.shadow_path);

    // It can come back without getting in the way of the other card 2.
    kando_core::board::storage::restore_card(&board, "3", "backlog").unwrap();
    assert_eq!(title_of(&card_path(&state.shadow_path, "backlog", "2")), "Theirs");
    assert_eq!(title_of(&card_path(&state.shadow_path, "backlog", "3")), "Mine");
}

/// A card file the renumbering cannot handle, because it has no id line.
fn write_card_without_id(kando_dir: &Path, column: &str, name: &str) {
    let dir = kando_dir.join("columns").join(column);
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(dir.join(format!("{name}.md")), "---\ntitle = \"Broken\"\n---\n").unwrap();
}

#[test]
fn a_renumbering_that_fails_halfway_after_a_pull_leaves_no_copies() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    let board = state.shadow_path.join(".kando");

    // Card 2 can move, card 3 cannot. The columns differ, so the pull itself
    // goes through.
    write_card(&board, "done", "2", "Mine");
    write_card_without_id(&board, "done", "3");
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add cards 2 and 3"]);
    teammate_adds(&f, "mate", "backlog", &[("2", "Theirs A"), ("3", "Theirs B")]);

    pull_shadow(&mut state);
    assert!(state.renumbered.is_empty());
    assert!(state.last_error.as_deref().is_some_and(|e| e.contains("renumber")), "{:?}", state.last_error);
    assert_eq!(title_of(&card_path(&state.shadow_path, "done", "2")), "Mine");
    assert!(!card_path(&state.shadow_path, "done", "4").exists());
    assert_eq!(git(&state.shadow_path, &["status", "--porcelain"]), "");
}

#[test]
fn a_renumbering_that_fails_halfway_on_a_conflict_leaves_no_copies() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    let board = state.shadow_path.join(".kando");

    write_card(&board, "backlog", "2", "Mine");
    write_card_without_id(&board, "backlog", "3");
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add cards 2 and 3"]);
    let ours = git(&state.shadow_path, &["rev-parse", "HEAD"]);
    teammate_adds(&f, "mate", "backlog", &[("2", "Theirs A"), ("3", "Theirs B")]);

    // Every pull tries again, and none of them may leave a file behind.
    for _ in 0..2 {
        assert_eq!(pull_shadow(&mut state), SyncStatus::Conflict);
        assert!(state.renumbered.is_empty());
        assert_eq!(git(&state.shadow_path, &["rev-parse", "HEAD"]), ours);
        assert_eq!(title_of(&card_path(&state.shadow_path, "backlog", "2")), "Mine");
        assert!(!card_path(&state.shadow_path, "backlog", "4").exists());
        assert_eq!(git(&state.shadow_path, &["status", "--porcelain"]), "");
    }
}

#[test]
fn clashing_cards_keep_their_order_past_id_nine() {
    // Git lists 10.md before 9.md.
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    let board = state.shadow_path.join(".kando");

    write_card(&board, "done", "9", "Mine nine");
    write_card(&board, "done", "10", "Mine ten");
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add cards 9 and 10"]);
    teammate_adds(&f, "mate", "backlog", &[("9", "Theirs nine"), ("10", "Theirs ten")]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    assert_eq!(
        state.renumbered,
        vec![renumbered("9", "11", "Mine nine"), renumbered("10", "12", "Mine ten")]
    );
}

#[test]
fn a_new_id_is_not_below_the_counter_on_this_machine() {
    // The counter here is ahead of the files, as it is after cards were
    // deleted for good. Those ids must not come back.
    let f = fixture_with_config();
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    let board = state.shadow_path.join(".kando");

    write_card(&board, "backlog", "2", "Mine");
    write_config(&board, 10);
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "add card 2"]);
    teammate_adds(&f, "mate", "backlog", &[("2", "Theirs")]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    assert_eq!(state.renumbered, vec![renumbered("2", "10", "Mine")]);
    assert_eq!(next_card_id(&board), 11);
}

#[test]
fn only_the_clashing_card_changes_in_the_trash_list() {
    let f = fixture("kando", true);
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    let board = state.shadow_path.join(".kando");

    write_trashed_card(&board, "2", "Mine");
    std::fs::write(board.join("trash/7.md"), "---\nid = \"7\"\ntitle = \"Old\"\n---\n").unwrap();
    let meta = board.join("trash/_meta.toml");
    let mut list = std::fs::read_to_string(&meta).unwrap();
    list.push_str("\n[[entries]]\nid = \"7\"\ndeleted = \"2026-01-01T00:00:00Z\"\nfrom_column = \"done\"\ntitle = \"Old\"\n");
    std::fs::write(&meta, list).unwrap();
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "delete two cards"]);
    teammate_adds(&f, "mate", "backlog", &[("2", "Theirs")]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    assert_eq!(state.renumbered, vec![renumbered("2", "8", "Mine")]);
    let mut trash: Vec<(String, String)> = kando_core::board::storage::load_trash(&board)
        .into_iter()
        .map(|e| (e.id, e.title))
        .collect();
    trash.sort();
    assert_eq!(trash, vec![("7".to_string(), "Old".to_string()), ("8".to_string(), "Mine".to_string())]);
}

#[test]
fn the_commits_around_a_renumbering_say_what_they_hold() {
    let f = fixture_with_config();
    let (mut state, _guard) = gitsync_shadow_for(&f, "kando");
    let board = state.shadow_path.join(".kando");

    // Two commits here that have to become one to get past the clash.
    write_card(&board, "backlog", "2", "Mine");
    write_config(&board, 3);
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "Add card #2"]);
    write_card(&board, "done", "3", "Mine too");
    write_config(&board, 4);
    git(&state.shadow_path, &["add", "-A"]);
    git(&state.shadow_path, &["commit", "-m", "Add card #3"]);
    teammate_adds(&f, "mate", "backlog", &[("2", "Theirs")]);

    assert_eq!(pull_shadow(&mut state), SyncStatus::Updated, "{:?}", state.last_error);
    assert_eq!(state.renumbered, vec![renumbered("2", "4", "Mine")]);
    assert!(state.online);
    assert_eq!(state.last_error, None);

    let log = git(&state.shadow_path, &["log", "-2", "--format=%B"]);
    assert!(log.starts_with("Renumber card #2 to #4"), "{log}");
    for subject in ["Add card #2", "Add card #3"] {
        assert!(log.contains(subject), "{log}");
    }
}

