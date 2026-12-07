//! `kando init --git` and `kando sync` against a real git remote.
//!
//! The binary runs as a child process with HOME, the XDG directories,
//! `KANDO_CACHE_DIR` and git's system config pointed at a temporary directory,
//! so the shadow clone lands there and the user's own cache and git config are
//! never touched.

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

const GIT_REDIRECT_VARS: [&str; 5] = [
    "GIT_DIR",
    "GIT_WORK_TREE",
    "GIT_INDEX_FILE",
    "GIT_COMMON_DIR",
    "GIT_OBJECT_DIRECTORY",
];

struct Sandbox {
    tmp: tempfile::TempDir,
}

impl Sandbox {
    fn new() -> Self {
        let tmp = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(tmp.path().join("home")).unwrap();
        Sandbox { tmp }
    }

    fn root(&self) -> &Path {
        self.tmp.path()
    }

    fn home(&self) -> PathBuf {
        self.root().join("home")
    }

    /// Named `.kando` like the default cache folder, so the tests see the same
    /// layout a user has.
    fn cache(&self) -> PathBuf {
        self.home().join("cache").join(".kando")
    }

    fn isolate(&self, cmd: &mut Command) {
        let home = self.home();
        cmd.env("HOME", &home)
            .env("XDG_CACHE_HOME", home.join(".cache"))
            .env("XDG_CONFIG_HOME", home.join(".config"))
            .env("KANDO_CACHE_DIR", self.cache())
            .env("GIT_CONFIG_NOSYSTEM", "1")
            .env("GIT_TERMINAL_PROMPT", "0")
            .env("GIT_AUTHOR_NAME", "Kando Test")
            .env("GIT_AUTHOR_EMAIL", "test@example.com")
            .env("GIT_COMMITTER_NAME", "Kando Test")
            .env("GIT_COMMITTER_EMAIL", "test@example.com")
            .env("LC_ALL", "C");
        for var in GIT_REDIRECT_VARS {
            cmd.env_remove(var);
        }
    }

    fn git(&self, dir: &Path, args: &[&str]) -> String {
        let mut cmd = Command::new("git");
        cmd.args(args).current_dir(dir);
        self.isolate(&mut cmd);
        let out = cmd.output().unwrap();
        assert!(
            out.status.success(),
            "git {args:?} failed:\n{}",
            String::from_utf8_lossy(&out.stderr)
        );
        String::from_utf8_lossy(&out.stdout).trim().to_string()
    }

    fn kando(&self, dir: &Path, args: &[&str]) -> Output {
        let mut cmd = Command::new(env!("CARGO_BIN_EXE_kando"));
        cmd.args(args).current_dir(dir).stdin(std::process::Stdio::null());
        self.isolate(&mut cmd);
        cmd.output().unwrap()
    }

    /// Like `kando`, with `KANDO_CACHE_DIR` set to `cache_dir`.
    fn kando_with_cache_dir(&self, dir: &Path, cache_dir: &str, args: &[&str]) -> Output {
        let mut cmd = Command::new(env!("CARGO_BIN_EXE_kando"));
        cmd.args(args).current_dir(dir).stdin(std::process::Stdio::null());
        self.isolate(&mut cmd);
        cmd.env("KANDO_CACHE_DIR", cache_dir);
        cmd.output().unwrap()
    }

    /// A bare remote with a `main` branch, and a fresh clone of it to run
    /// kando in.
    fn remote_and_work(&self) -> (PathBuf, PathBuf) {
        let remote = self.root().join("remote.git");
        std::fs::create_dir(&remote).unwrap();
        self.git(&remote, &["init", "--bare", "--initial-branch=main"]);

        let seed = self.root().join("seed");
        self.git(self.root(), &["clone", &remote.to_string_lossy(), "seed"]);
        self.git(&seed, &["checkout", "-b", "main"]);
        std::fs::write(seed.join("README"), "project\n").unwrap();
        self.git(&seed, &["add", "-A"]);
        self.git(&seed, &["commit", "-m", "readme"]);
        self.git(&seed, &["push", "-u", "origin", "main"]);

        let work = self.root().join("work");
        self.git(self.root(), &["clone", &remote.to_string_lossy(), "work"]);
        (remote, work)
    }

    /// The single shadow clone kando made under the sandbox cache.
    fn shadow(&self) -> PathBuf {
        let found: Vec<PathBuf> = std::fs::read_dir(self.cache())
            .map(|entries| entries.map(|e| e.unwrap().path()).collect())
            .unwrap_or_default();
        assert_eq!(found.len(), 1, "expected one shadow, found {found:?}");
        found.into_iter().next().unwrap()
    }
}

fn assert_ok(out: &Output, what: &str) {
    assert!(
        out.status.success(),
        "{what} failed:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
}

#[test]
fn init_git_joins_an_existing_board_without_resetting_it() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();

    // A teammate already keeps a board on the kando branch: eight cards in, so
    // next_card_id is 9, plus a column of their own.
    let mate = sb.root().join("mate");
    sb.git(sb.root(), &["clone", &remote.to_string_lossy(), "mate"]);
    sb.git(&mate, &["checkout", "-b", "kando"]);
    assert_ok(&sb.kando(&mate, &["init", "--name", "Team"]), "seed init");
    for i in 1..=8 {
        assert_ok(&sb.kando(&mate, &["add", &format!("card {i}")]), "seed add");
    }
    assert_ok(&sb.kando(&mate, &["col", "add", "Review"]), "seed col add");
    sb.git(&mate, &["add", "-A"]);
    sb.git(&mate, &["commit", "-m", "team board"]);
    sb.git(&mate, &["push", "-u", "origin", "kando"]);
    let seeded_config = std::fs::read_to_string(mate.join(".kando/config.toml")).unwrap();
    assert!(seeded_config.contains("next_card_id = 9"), "{seeded_config}");
    let remote_head = sb.git(&remote, &["rev-parse", "kando"]);

    let out = sb.kando(&work, &["init", "--git"]);
    assert_ok(&out, "init --git");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.contains("existing board"), "{stdout}");

    let shadow = sb.shadow();
    assert_eq!(
        std::fs::read_to_string(shadow.join(".kando/config.toml")).unwrap(),
        seeded_config,
        "init rewrote the existing board's config"
    );
    assert_eq!(sb.git(&remote, &["rev-parse", "kando"]), remote_head, "init pushed to the remote");
    assert_eq!(
        std::fs::read_to_string(work.join(".kando.toml")).unwrap().trim(),
        "branch = \"kando\""
    );
}

#[test]
fn init_git_creates_a_board_when_the_branch_has_none() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();

    let out = sb.kando(&work, &["init", "--git", "--name", "Fresh"]);
    assert_ok(&out, "init --git");
    assert!(String::from_utf8_lossy(&out.stdout).contains("Initialized Kando board 'Fresh'"));

    // The new board was pushed to the kando branch.
    let config = sb.git(&remote, &["show", "kando:.kando/config.toml"]);
    assert!(config.contains("next_card_id = 1"), "{config}");
}

#[test]
fn sync_exits_non_zero_when_the_push_fails() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--git"]), "init --git");

    // Lose the remote, then make a change that has to be pushed.
    std::fs::remove_dir_all(&remote).unwrap();
    let _ = sb.kando(&work, &["add", "unsaved work"]);

    let out = sb.kando(&work, &["sync"]);
    assert!(!out.status.success(), "kando sync exited 0 after a failed push");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("push failed"), "{stderr}");
    assert!(!String::from_utf8_lossy(&out.stdout).contains("Pushed to remote."));
}

#[test]
fn sync_exits_zero_when_there_is_nothing_to_push() {
    let sb = Sandbox::new();
    let (_remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--git"]), "init --git");

    let out = sb.kando(&work, &["sync"]);
    assert_ok(&out, "kando sync");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.contains("Already up to date."), "{stdout}");
    assert!(stdout.contains("Nothing to push."), "{stdout}");
}

#[test]
fn sync_exits_non_zero_on_a_conflict() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--git"]), "init --git");
    assert_ok(&sb.kando(&work, &["add", "shared card"]), "add");

    // A teammate retitles the card and pushes; we retitle it differently
    // without being able to push first.
    let mate = sb.root().join("mate");
    sb.git(sb.root(), &["clone", "--branch", "kando", &remote.to_string_lossy(), "mate"]);
    let card = mate.join(".kando/columns/backlog/1.md");
    let text = std::fs::read_to_string(&card).unwrap();
    std::fs::write(&card, text.replace("shared card", "theirs")).unwrap();
    sb.git(&mate, &["commit", "-am", "theirs"]);
    sb.git(&mate, &["push", "origin", "kando"]);

    let shadow = sb.shadow();
    let ours = shadow.join(".kando/columns/backlog/1.md");
    let text = std::fs::read_to_string(&ours).unwrap();
    std::fs::write(&ours, text.replace("shared card", "ours")).unwrap();
    sb.git(&shadow, &["commit", "-am", "ours"]);

    let out = sb.kando(&work, &["sync"]);
    assert!(!out.status.success(), "kando sync exited 0 on a conflict");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("conflict"), "{stderr}");
    assert!(!shadow.join(".git/rebase-merge").exists());
    assert!(std::fs::read_to_string(&ours).unwrap().contains("ours"));
}

#[test]
fn a_folder_next_to_the_cache_has_no_board() {
    let sandbox = Sandbox::new();
    let (_remote, work) = sandbox.remote_and_work();
    assert_ok(&sandbox.kando(&work, &["init", "--git"]), "init --git");

    // <cache>/.kando/<hash> is the shadow, so two levels up is the folder the
    // cache sits in.
    let shadow = sandbox.shadow();
    let project = shadow.parent().unwrap().parent().unwrap().join("project");
    std::fs::create_dir(&project).unwrap();

    let out = sandbox.kando(&project, &["list"]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(!out.status.success(), "list should fail without a board");
    assert!(stderr.contains("no kando board found"), "stderr: {stderr}");
}

/// The default cache can still be there from before `KANDO_CACHE_DIR` was set.
/// Windows keeps it outside HOME, so this only runs where the sandbox holds it.
#[cfg(unix)]
#[test]
fn a_folder_next_to_the_default_cache_has_no_board() {
    let sandbox = Sandbox::new();
    let system_cache = if cfg!(target_os = "macos") { "Library/Caches" } else { ".cache" };
    let system_cache = sandbox.home().join(system_cache);
    std::fs::create_dir_all(system_cache.join(".kando").join("0123456789abcdef")).unwrap();
    let project = system_cache.join("project");
    std::fs::create_dir(&project).unwrap();

    let out = sandbox.kando(&project, &["list"]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(!out.status.success(), "list should fail without a board");
    assert!(stderr.contains("no kando board found"), "stderr: {stderr}");
}

#[test]
fn a_kando_cache_dir_that_is_not_absolute_is_refused() {
    let sandbox = Sandbox::new();
    let board = sandbox.root().join("board");
    std::fs::create_dir(&board).unwrap();
    assert_ok(&sandbox.kando(&board, &["init"]), "init");

    // With no arguments kando starts the TUI. The value is checked before
    // the terminal is touched, so the error is about the variable and not
    // about the missing terminal.
    for args in [&["list"][..], &[][..]] {
        let out = sandbox.kando_with_cache_dir(&board, "~/cache", args);
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert!(!out.status.success(), "kando {args:?} should fail");
        assert!(
            stderr.contains("KANDO_CACHE_DIR must be an absolute path, got \"~/cache\""),
            "kando {args:?} stderr: {stderr}"
        );
    }
    assert!(!board.join("~").exists(), "a folder named ~ was created");
}

#[test]
fn an_empty_kando_cache_dir_counts_as_not_set() {
    let sandbox = Sandbox::new();
    let board = sandbox.root().join("board");
    std::fs::create_dir(&board).unwrap();
    assert_ok(&sandbox.kando(&board, &["init"]), "init");

    assert_ok(&sandbox.kando_with_cache_dir(&board, "", &["list"]), "list");
}
