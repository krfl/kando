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

    /// Like `kando`, with `KANDO_NETWORK_TIMEOUT` set to `timeout`. There is
    /// no terminal here, so the limit applies.
    fn kando_with_network_timeout(&self, dir: &Path, timeout: &str, args: &[&str]) -> Output {
        let mut cmd = Command::new(env!("CARGO_BIN_EXE_kando"));
        cmd.args(args).current_dir(dir).stdin(std::process::Stdio::null());
        self.isolate(&mut cmd);
        cmd.env("KANDO_NETWORK_TIMEOUT", timeout);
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

    /// The single shadow clone kando made under the sandbox cache. Its lock
    /// file sits next to it and is not counted.
    fn shadow(&self) -> PathBuf {
        let found: Vec<PathBuf> = std::fs::read_dir(self.cache())
            .map(|entries| entries.map(|e| e.unwrap().path()).filter(|p| p.is_dir()).collect())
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

// ── Several commands at once ──

/// The card files on the remote's kando branch.
fn cards_on_remote(sb: &Sandbox, remote: &Path) -> Vec<String> {
    sb.git(remote, &["ls-tree", "-r", "--name-only", "kando"])
        .lines()
        .filter(|l| l.starts_with(".kando/columns/") && l.ends_with(".md"))
        .map(str::to_string)
        .collect()
}

#[test]
fn commands_run_at_once_on_a_synced_board_all_reach_the_remote() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--git"]), "init --git");

    let running: Vec<_> = (1..=6)
        .map(|i| {
            let mut cmd = Command::new(env!("CARGO_BIN_EXE_kando"));
            cmd.args(["add", &format!("card {i}")])
                .current_dir(&work)
                .stdin(std::process::Stdio::null())
                .stdout(std::process::Stdio::piped())
                .stderr(std::process::Stdio::piped());
            sb.isolate(&mut cmd);
            cmd.spawn().unwrap()
        })
        .collect();
    for child in running {
        assert_ok(&child.wait_with_output().unwrap(), "add");
    }

    let mut on_remote = cards_on_remote(&sb, &remote);
    on_remote.sort();
    let expected: Vec<String> = (1..=6).map(|i| format!(".kando/columns/backlog/{i}.md")).collect();
    assert_eq!(on_remote, expected);

    // Nothing is left half done in the shadow, and the lock file stayed out
    // of the board.
    let shadow = sb.shadow();
    assert_eq!(sb.git(&shadow, &["status", "--porcelain"]), "");
    assert!(!sb.git(&remote, &["ls-tree", "-r", "--name-only", "kando"]).contains(".lock"));
}

/// Wait until `child` has written `bytes` of output, without reading any
/// more than that. Panics instead of hanging when the output never comes.
/// The returned pipe has to stay open, or the child fails on its next write.
fn wait_for_output(child: &mut std::process::Child, bytes: usize) -> std::process::ChildStdout {
    let mut stdout = child.stdout.take().unwrap();
    let (tx, rx) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        let mut buf = vec![0u8; bytes];
        let read = std::io::Read::read_exact(&mut stdout, &mut buf);
        let _ = tx.send((read, stdout));
    });
    match rx.recv_timeout(std::time::Duration::from_secs(20)) {
        Ok((Ok(()), stdout)) => stdout,
        other => {
            let _ = child.kill();
            panic!("the command did not print {bytes} bytes: {:?}", other.map(|(read, _)| read));
        }
    }
}

/// A command started while the test holds the board, with what it writes to
/// stderr going to a file so it can be read while the command still runs.
struct Waiting {
    what: String,
    child: std::process::Child,
    stderr: PathBuf,
}

impl Waiting {
    fn start(sb: &Sandbox, dir: &Path, args: &[&str]) -> Self {
        let what = args.join(" ");
        let stderr = sb.root().join(format!("stderr-{}.txt", what.replace([' ', '-'], "_")));
        let mut cmd = Command::new(env!("CARGO_BIN_EXE_kando"));
        cmd.args(args)
            .current_dir(dir)
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::piped())
            .stderr(std::fs::File::create(&stderr).unwrap());
        sb.isolate(&mut cmd);
        Waiting { what, child: cmd.spawn().unwrap(), stderr }
    }

    /// Come back once the command has said that it is waiting. A command
    /// that finishes instead did not wait for the board at all.
    fn until_it_says_so(&mut self) {
        let give_up = std::time::Instant::now() + std::time::Duration::from_secs(30);
        loop {
            let said = std::fs::read_to_string(&self.stderr).unwrap_or_default();
            if said.contains("Waiting for another kando to finish with this board") {
                return;
            }
            if let Some(status) = self.child.try_wait().unwrap() {
                panic!("`kando {}` did not wait for the board, it ended with {status}: {said}", self.what);
            }
            assert!(std::time::Instant::now() < give_up, "`kando {}` never said it was waiting", self.what);
            std::thread::sleep(std::time::Duration::from_millis(20));
        }
    }

    fn finish(self) -> Output {
        self.child.wait_with_output().unwrap()
    }
}

/// Reading waits as well here, because it pulls first and the pull rewrites
/// the board.
#[test]
fn commands_on_a_synced_board_wait_for_it_reads_included() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--git"]), "init --git");

    let shadow_root = sb.shadow();
    let ctx = kando::BoardContext {
        kando_dir: shadow_root.join(".kando"),
        project_root: work.clone(),
        mode: kando::BoardMode::GitSync { shadow_root, branch: "kando".into() },
    };
    let held = ctx.lock(std::time::Duration::ZERO).unwrap();
    let mut waiting: Vec<Waiting> = [vec!["add", "patient"], vec!["list"], vec!["sync"]]
        .iter()
        .map(|args| Waiting::start(&sb, &work, args))
        .collect();
    for command in &mut waiting {
        command.until_it_says_so();
    }
    drop(held);
    for command in waiting {
        let what = command.what.clone();
        assert_ok(&command.finish(), &what);
    }
    assert_eq!(cards_on_remote(&sb, &remote), [".kando/columns/backlog/1.md"]);
}

/// Make the local board in `work` look like one from kando 1.x that syncs
/// to the branch `kando`.
fn use_the_old_sync_setup(work: &Path) {
    let config = work.join(".kando/config.toml");
    let text = std::fs::read_to_string(&config).unwrap();
    assert!(text.contains("[board]\n"), "{text}");
    std::fs::write(&config, text.replacen("[board]\n", "[board]\nsync_branch = \"kando\"\n", 1)).unwrap();
}

/// Sharing a local board and moving an old one both change the board, so
/// both wait for it.
#[test]
fn sharing_and_migrating_wait_for_a_local_board() {
    for (old_setup, args) in [(false, vec!["init", "--git"]), (true, vec!["migrate"])] {
        let sb = Sandbox::new();
        let (_remote, work) = sb.remote_and_work();
        assert_ok(&sb.kando(&work, &["init", "--name", "Old"]), "init");
        assert_ok(&sb.kando(&work, &["add", "one"]), "add");
        if old_setup {
            use_the_old_sync_setup(&work);
        }
        let ctx = kando::BoardContext {
            kando_dir: work.join(".kando"),
            project_root: work.clone(),
            mode: kando::BoardMode::Local,
        };

        let held = ctx.lock(std::time::Duration::ZERO).unwrap();
        let mut command = Waiting::start(&sb, &work, &args);
        command.until_it_says_so();
        drop(held);
        assert_ok(&command.finish(), &args.join(" "));
        assert!(work.join(".kando.toml").exists(), "the board was not moved by {args:?}");
        assert!(!work.join(".kando").exists(), "{args:?} left the local board behind");
    }
}

#[test]
fn a_reader_stuck_on_its_output_does_not_keep_a_synced_board_locked() {
    let sb = Sandbox::new();
    let (_remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--git"]), "init --git");
    assert_ok(&sb.kando(&work, &["add", "one"]), "add");

    // Far more output than a pipe holds, for the log and for the card list.
    let shadow = sb.shadow();
    let line = r#"{"ts":"2026-01-01T00:00:00Z","action":"create","id":"1","title":"one","column":"Backlog"}"#;
    std::fs::write(shadow.join(".kando/activity.log"), format!("{line}\n").repeat(5000)).unwrap();
    std::fs::write(
        shadow.join(".kando/columns/backlog/900.md"),
        format!(
            "---\nid = \"900\"\ntitle = \"{}\"\ncreated = \"2025-06-01T10:00:00Z\"\nupdated = \"2025-06-01T10:00:00Z\"\n---\n",
            "long ".repeat(60_000)
        ),
    )
    .unwrap();

    for args in [vec!["log"], vec!["--json", "list"]] {
        let mut cmd = Command::new(env!("CARGO_BIN_EXE_kando"));
        cmd.args(&args)
            .current_dir(&work)
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::null());
        sb.isolate(&mut cmd);
        let mut reader = cmd.spawn().unwrap();

        // Once the first bytes are here the command is printing. Nothing
        // more is read, so it gets stuck with most of its output unsent.
        let _unread = wait_for_output(&mut reader, 512);

        let started = std::time::Instant::now();
        let out = sb.kando(&work, &["add", "while someone reads"]);
        let took = started.elapsed();
        reader.kill().unwrap();
        reader.wait().unwrap();

        assert_ok(&out, &format!("add while `kando {}` is stuck", args.join(" ")));
        assert!(took < std::time::Duration::from_secs(30), "add waited {took:?} for `kando {}`", args.join(" "));
    }
}

#[test]
fn two_inits_at_once_end_up_with_one_board() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();

    let running: Vec<_> = (0..2)
        .map(|_| {
            let mut cmd = Command::new(env!("CARGO_BIN_EXE_kando"));
            cmd.args(["init", "--git", "--name", "Shared"])
                .current_dir(&work)
                .stdin(std::process::Stdio::null())
                .stdout(std::process::Stdio::piped())
                .stderr(std::process::Stdio::piped());
            sb.isolate(&mut cmd);
            cmd.spawn().unwrap()
        })
        .collect();
    let outputs: Vec<Output> = running.into_iter().map(|c| c.wait_with_output().unwrap()).collect();
    for out in &outputs {
        assert_ok(out, "init --git");
    }
    // One of them makes the board. The other finds it there, whether it
    // waited behind the first one or only started after it.
    let said: Vec<String> = outputs.iter().map(|o| String::from_utf8_lossy(&o.stdout).to_string()).collect();
    assert_eq!(said.iter().filter(|s| s.contains("Initialized Kando board")).count(), 1, "{said:?}");

    assert_ok(&sb.kando(&work, &["add", "first"]), "add");
    assert_eq!(cards_on_remote(&sb, &remote), [".kando/columns/backlog/1.md"]);
}

#[test]
fn following_the_log_does_not_keep_a_synced_board_locked() {
    let sb = Sandbox::new();
    let (_remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--git"]), "init --git");
    assert_ok(&sb.kando(&work, &["add", "one"]), "add");
    // An edit is logged, so the follower has something to print.
    assert_ok(&sb.kando(&work, &["edit", "1", "--title", "renamed"]), "edit");

    let mut cmd = Command::new(env!("CARGO_BIN_EXE_kando"));
    cmd.args(["log", "--follow"])
        .current_dir(&work)
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped());
    sb.isolate(&mut cmd);
    let mut follower = cmd.spawn().unwrap();

    // The follower pulls first, with the board locked, and then has to let
    // go. Its first output shows it is past that point. A command that could
    // not get the lock after that would wait for a minute.
    let _unread = wait_for_output(&mut follower, 1);
    let started = std::time::Instant::now();
    let out = sb.kando(&work, &["add", "two"]);
    follower.kill().unwrap();
    follower.wait().unwrap();
    assert_ok(&out, "add while the log is followed");
    assert!(started.elapsed() < std::time::Duration::from_secs(30), "add waited for the follower");
}

// ── Sharing a local board, and moving one from kando 1.x ──

fn stderr_of(out: &Output) -> String {
    String::from_utf8_lossy(&out.stderr).into_owned()
}

fn stdout_of(out: &Output) -> String {
    String::from_utf8_lossy(&out.stdout).into_owned()
}

#[test]
fn init_git_shares_a_local_board_with_its_cards() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--name", "Mine"]), "init");
    assert_ok(&sb.kando(&work, &["add", "one"]), "add");
    assert!(work.join(".kando/.lock").exists());

    let out = sb.kando(&work, &["init", "--git"]);
    assert_ok(&out, "init --git");
    assert!(stdout_of(&out).contains("is now shared on branch 'kando'"), "{}", stdout_of(&out));
    assert!(!work.join(".kando").exists(), "the local board should be gone");
    assert!(work.join(".kando.toml").exists());
    assert!(!work.join(".kando-before-migrate").exists(), "nothing was at risk, so no copy");

    let on_remote = sb.git(&remote, &["ls-tree", "-r", "--name-only", "kando"]);
    assert!(on_remote.contains(".kando/columns/backlog/1.md"), "{on_remote}");
    assert!(!on_remote.contains(".lock"), "{on_remote}");
    assert!(!sb.shadow().join(".kando/.lock").exists());

    // The shared board takes changes, and they reach the remote by themselves.
    assert_ok(&sb.kando(&work, &["add", "two"]), "add after sharing");
    assert_eq!(cards_on_remote(&sb, &remote).len(), 2);
}

#[test]
fn init_git_does_not_replace_a_board_that_is_already_on_the_branch() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();

    // A teammate shares a board on the branch first.
    let other = sb.root().join("other");
    sb.git(sb.root(), &["clone", &remote.to_string_lossy(), "other"]);
    // They are on a machine of their own, so their clone is kept elsewhere.
    let their_cache = sb.root().join("their-cache").to_string_lossy().into_owned();
    assert_ok(&sb.kando_with_cache_dir(&other, &their_cache, &["init", "--git", "--name", "Theirs"]), "their init");
    assert_ok(&sb.kando_with_cache_dir(&other, &their_cache, &["add", "their card"]), "their add");
    let before = sb.git(&remote, &["rev-parse", "kando"]);

    assert_ok(&sb.kando(&work, &["init", "--name", "Mine"]), "init");
    assert_ok(&sb.kando(&work, &["add", "my card"]), "add");
    let out = sb.kando(&work, &["init", "--git"]);
    assert!(!out.status.success(), "sharing over another board should fail");
    assert!(stderr_of(&out).contains("already holds a board"), "{}", stderr_of(&out));

    assert_eq!(sb.git(&remote, &["rev-parse", "kando"]), before, "the remote board changed");
    assert!(work.join(".kando/columns/backlog/1.md").exists(), "the local board was touched");
    assert!(!work.join(".kando.toml").exists());

    // Another branch is free, as the message says.
    assert_ok(&sb.kando(&work, &["init", "--git", "mine"]), "init --git mine");
    let mine = sb.git(&remote, &["show", "mine:.kando/columns/backlog/1.md"]);
    assert!(mine.contains("my card"), "{mine}");
    let theirs = sb.git(&remote, &["show", "kando:.kando/columns/backlog/1.md"]);
    assert!(theirs.contains("their card"), "their board was changed:\n{theirs}");
    assert_eq!(sb.git(&remote, &["rev-parse", "kando"]), before);
}

/// One machine keeps one clone for each remote. When that clone already holds
/// a board on another branch, a second board must not be committed into it.
#[test]
fn a_second_board_is_not_put_on_the_branch_of_the_first() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    let other = sb.root().join("other");
    sb.git(sb.root(), &["clone", &remote.to_string_lossy(), "other"]);
    assert_ok(&sb.kando(&other, &["init", "--git", "--name", "First"]), "first init");
    assert_ok(&sb.kando(&other, &["add", "first card"]), "first add");
    let shadow_before = sb.git(&sb.shadow(), &["rev-parse", "HEAD"]);
    let remote_before = sb.git(&remote, &["rev-parse", "kando"]);

    assert_ok(&sb.kando(&work, &["init", "--name", "Second"]), "init");
    assert_ok(&sb.kando(&work, &["add", "second card"]), "add");
    let out = sb.kando(&work, &["init", "--git", "second"]);
    assert!(!out.status.success(), "sharing into the clone of another board should fail");
    assert!(stderr_of(&out).contains("is on branch 'kando'"), "{}", stderr_of(&out));

    assert_eq!(sb.git(&sb.shadow(), &["rev-parse", "HEAD"]), shadow_before, "the clone got a commit");
    assert_eq!(sb.git(&sb.shadow(), &["status", "--porcelain"]), "", "the clone was changed");
    assert_eq!(sb.git(&remote, &["rev-parse", "kando"]), remote_before);
    assert!(work.join(".kando/columns/backlog/1.md").exists());
    assert!(stdout_of(&sb.kando(&other, &["list"])).contains("first card"));
}

/// Make the remote turn every push away, or take them again.
#[cfg(unix)]
fn remote_refuses_pushes(remote: &Path, refuse: bool) {
    use std::os::unix::fs::PermissionsExt;
    let hook = remote.join("hooks/pre-receive");
    if refuse {
        std::fs::create_dir_all(remote.join("hooks")).unwrap();
        std::fs::write(&hook, "#!/bin/sh\necho 'not today' >&2\nexit 1\n").unwrap();
        std::fs::set_permissions(&hook, std::fs::Permissions::from_mode(0o755)).unwrap();
    } else {
        std::fs::remove_file(&hook).unwrap();
    }
}

#[cfg(unix)]
#[test]
fn a_share_whose_push_failed_leaves_nothing_behind_and_can_be_tried_again() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--name", "Mine"]), "init");
    assert_ok(&sb.kando(&work, &["add", "my card"]), "add");

    remote_refuses_pushes(&remote, true);
    let out = sb.kando(&work, &["init", "--git"]);
    assert!(!out.status.success(), "the push was refused, so this should fail");
    assert!(stderr_of(&out).contains("Push to remote failed"), "{}", stderr_of(&out));
    assert!(work.join(".kando/columns/backlog/1.md").exists(), "the local board was touched");
    assert!(!work.join(".kando.toml").exists());
    // Nothing waits in the clone to go out with a later push.
    let shadow = sb.shadow();
    assert!(!shadow.join(".kando/config.toml").exists(), "the board was left in the clone");
    assert_eq!(sb.git(&shadow, &["status", "--porcelain"]), "");
    assert_eq!(sb.git(&shadow, &["log", "--oneline", "origin/main..HEAD"]), "", "a commit was left in the clone");

    // Meanwhile a teammate, on a machine of their own, starts a board there.
    remote_refuses_pushes(&remote, false);
    let other = sb.root().join("other");
    sb.git(sb.root(), &["clone", &remote.to_string_lossy(), "other"]);
    let their_cache = sb.root().join("their-cache").to_string_lossy().into_owned();
    assert_ok(&sb.kando_with_cache_dir(&other, &their_cache, &["init", "--git", "--name", "Theirs"]), "their init");
    assert_ok(&sb.kando_with_cache_dir(&other, &their_cache, &["add", "their card"]), "their add");

    // The second try is refused, and joining their board afterwards works.
    let out = sb.kando(&work, &["init", "--git"]);
    assert!(stderr_of(&out).contains("already holds a board"), "{}", stderr_of(&out));
    std::fs::remove_dir_all(work.join(".kando")).unwrap();
    assert_ok(&sb.kando(&work, &["init", "--git"]), "join");
    let list = stdout_of(&sb.kando(&work, &["list"]));
    assert!(list.contains("their card") && !list.contains("my card"), "{list}");
    assert_ok(&sb.kando(&work, &["sync"]), "sync after joining");
    let theirs = sb.git(&remote, &["show", "kando:.kando/columns/backlog/1.md"]);
    assert!(theirs.contains("their card"), "their card was replaced:\n{theirs}");
}

#[cfg(unix)]
#[test]
fn each_try_of_migrate_keeps_its_own_copy() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();

    // The team's board is on the branch, and this machine never synced.
    let other = sb.root().join("other");
    sb.git(sb.root(), &["clone", &remote.to_string_lossy(), "other"]);
    let their_cache = sb.root().join("their-cache").to_string_lossy().into_owned();
    assert_ok(&sb.kando_with_cache_dir(&other, &their_cache, &["init", "--git", "--name", "Team"]), "their init");

    assert_ok(&sb.kando(&work, &["init", "--name", "Old"]), "init");
    use_the_old_sync_setup(&work);
    assert_ok(&sb.kando(&work, &["add", "first"]), "add");

    // The first try cannot reach the remote.
    let url = sb.git(&work, &["remote", "get-url", "origin"]);
    sb.git(&work, &["remote", "set-url", "origin", &format!("{url}-gone")]);
    assert!(!sb.kando(&work, &["migrate"]).status.success(), "migrate without a remote should fail");
    sb.git(&work, &["remote", "set-url", "origin", &url]);

    // Work goes on, then the second try gets through.
    assert_ok(&sb.kando(&work, &["add", "made between the tries"]), "add");
    assert_ok(&sb.kando(&work, &["migrate"]), "second migrate");

    let copies: Vec<String> = std::fs::read_dir(&work)
        .unwrap()
        .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
        .filter(|name| name.starts_with(".kando-before-migrate"))
        .collect();
    let kept = copies.iter().any(|dir| {
        std::fs::read_to_string(work.join(dir).join("columns/backlog/2.md"))
            .is_ok_and(|card| card.contains("made between the tries"))
    });
    assert!(kept, "the card made between the tries is in no copy: {copies:?}");
}

#[test]
fn init_git_on_a_shared_board_changes_nothing() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--git"]), "init --git");
    let before = sb.git(&remote, &["rev-parse", "kando"]);

    let out = sb.kando(&work, &["init", "--git", "elsewhere"]);
    assert_ok(&out, "second init --git");
    assert!(stdout_of(&out).contains("already shared on branch 'kando'"), "{}", stdout_of(&out));
    assert_eq!(sb.git(&remote, &["rev-parse", "kando"]), before);
    assert!(std::fs::read_to_string(work.join(".kando.toml")).unwrap().contains("\"kando\""));
}

#[test]
fn a_local_board_has_nothing_to_sync() {
    let sb = Sandbox::new();
    let (_remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init"]), "init");

    let out = sb.kando(&work, &["sync"]);
    assert!(!out.status.success());
    assert!(stderr_of(&out).contains("kando init --git"), "{}", stderr_of(&out));

    let out = sb.kando(&work, &["migrate"]);
    assert_ok(&out, "migrate on a plain local board");
    assert!(stdout_of(&out).contains("Nothing to do"), "{}", stdout_of(&out));
    assert!(work.join(".kando").exists());
}

#[test]
fn a_board_with_the_old_sync_setup_points_at_migrate_and_is_left_alone() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init"]), "init");
    use_the_old_sync_setup(&work);

    // It still works as a board on this machine.
    assert_ok(&sb.kando(&work, &["add", "one"]), "add");
    assert!(stdout_of(&sb.kando(&work, &["list"])).contains("one"));

    for args in [vec!["sync"], vec!["init", "--git"]] {
        let out = sb.kando(&work, &args);
        assert!(!out.status.success(), "{args:?} should fail");
        assert!(stderr_of(&out).contains("kando migrate"), "{args:?}: {}", stderr_of(&out));
    }
    let out = sb.kando(&work, &["doctor"]);
    assert!(!out.status.success(), "doctor should report the old setup");
    assert!(stdout_of(&out).contains("kando migrate"), "{}", stdout_of(&out));
    assert!(stdout_of(&sb.kando(&work, &["sync-status"])).contains("kando migrate"));

    assert!(work.join(".kando/columns/backlog/1.md").exists());
    assert!(!work.join(".kando.toml").exists());
    assert!(sb.git(&remote, &["branch", "--list", "kando"]).is_empty(), "something was pushed");
}

/// Put the board in `work` on the remote branch `kando` and make the shadow
/// clone look like one this board has been syncing with, the way a board
/// from kando 1.x would have left things.
fn pretend_the_old_board_has_synced(sb: &Sandbox, remote: &Path, work: &Path) {
    let seed = sb.root().join("old-sync");
    sb.git(sb.root(), &["clone", &remote.to_string_lossy(), "old-sync"]);
    sb.git(&seed, &["checkout", "--orphan", "kando"]);
    sb.git(&seed, &["rm", "-rf", "--quiet", "."]);
    copy_board(&work.join(".kando"), &seed.join(".kando"));
    sb.git(&seed, &["add", "-A"]);
    sb.git(&seed, &["commit", "-m", "board"]);
    sb.git(&seed, &["push", "origin", "kando"]);

    // The shadow is found by a name made from the remote's address. A shadow
    // without a list of synced folders is one from before there was a list,
    // and its board counts as synced.
    let url = sb.git(work, &["remote", "get-url", "origin"]);
    let shadow = sb.cache().join(kando::board::sync::shadow_dir_for(&url).file_name().unwrap());
    std::fs::create_dir_all(sb.cache()).unwrap();
    sb.git(sb.root(), &["clone", "--branch", "kando", &url, &shadow.to_string_lossy()]);
    let _ = std::fs::remove_file(shadow.join(".git/kando-synced"));
}

/// Copy the card and config files of a board, leaving the lock file and the
/// settings that are only for one machine.
fn copy_board(from: &Path, to: &Path) {
    std::fs::create_dir_all(to).unwrap();
    for entry in std::fs::read_dir(from).unwrap() {
        let entry = entry.unwrap();
        let name = entry.file_name();
        if name == ".lock" || name == "local.toml" {
            continue;
        }
        if entry.path().is_dir() {
            copy_board(&entry.path(), &to.join(&name));
        } else {
            std::fs::copy(entry.path(), to.join(&name)).unwrap();
        }
    }
}

/// A teammate, working in a clone of their own, puts a card file with this
/// id on the branch.
fn teammate_pushes_a_card(sb: &Sandbox, remote: &Path, id: &str, title: &str) {
    let dir = sb.root().join(format!("teammate-{id}"));
    sb.git(sb.root(), &["clone", "--branch", "kando", &remote.to_string_lossy(), &dir.to_string_lossy()]);
    let first = std::fs::read_to_string(dir.join(".kando/columns/backlog/1.md")).unwrap();
    let card = first.replace("id = \"1\"", &format!("id = \"{id}\"")).replace("one", title);
    std::fs::write(dir.join(format!(".kando/columns/backlog/{id}.md")), card).unwrap();
    sb.git(&dir, &["add", "-A"]);
    sb.git(&dir, &["commit", "-m", "their card"]);
    sb.git(&dir, &["push", "origin", "kando"]);
}

#[test]
fn migrate_syncs_one_last_time_and_keeps_the_cards_of_both_sides() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--name", "Old"]), "init");
    use_the_old_sync_setup(&work);
    assert_ok(&sb.kando(&work, &["add", "one"]), "add");
    pretend_the_old_board_has_synced(&sb, &remote, &work);

    // Since the last sync both sides added a card.
    teammate_pushes_a_card(&sb, &remote, "7", "theirs");
    assert_ok(&sb.kando(&work, &["add", "mine"]), "add mine");

    let out = sb.kando(&work, &["migrate"]);
    assert_ok(&out, "migrate");
    assert!(!work.join(".kando").exists(), "the local board should be gone");
    assert!(work.join(".kando.toml").exists());
    assert!(work.join(".kando-before-migrate/columns/backlog/2.md").exists(), "no copy was kept");
    assert!(stdout_of(&out).contains(".kando-before-migrate"), "{}", stdout_of(&out));

    let on_remote = cards_on_remote(&sb, &remote);
    for id in ["1", "2", "7"] {
        assert!(on_remote.contains(&format!(".kando/columns/backlog/{id}.md")), "{on_remote:?}");
    }
    assert!(!sb.git(&remote, &["ls-tree", "-r", "--name-only", "kando"]).contains(".lock"));

    let list = stdout_of(&sb.kando(&work, &["list"]));
    for title in ["one", "mine", "theirs"] {
        assert!(list.contains(title), "{title} is missing:\n{list}");
    }
    // The folder with the copy is not taken for a board.
    assert_ok(&sb.kando(&work, &["add", "after"]), "add after migrate");
    assert_eq!(cards_on_remote(&sb, &remote).len(), 4);
}

#[test]
fn migrate_stops_on_a_conflict_and_leaves_the_board_where_it_is() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--name", "Old"]), "init");
    use_the_old_sync_setup(&work);
    assert_ok(&sb.kando(&work, &["add", "one"]), "add");
    pretend_the_old_board_has_synced(&sb, &remote, &work);

    // Both sides give card 1 another title.
    let dir = sb.root().join("teammate");
    sb.git(sb.root(), &["clone", "--branch", "kando", &remote.to_string_lossy(), "teammate"]);
    let path = dir.join(".kando/columns/backlog/1.md");
    std::fs::write(&path, std::fs::read_to_string(&path).unwrap().replace("one", "theirs")).unwrap();
    sb.git(&dir, &["commit", "-am", "retitle"]);
    sb.git(&dir, &["push", "origin", "kando"]);
    assert_ok(&sb.kando(&work, &["edit", "1", "--title", "mine"]), "edit");
    let before = sb.git(&remote, &["rev-parse", "kando"]);

    let out = sb.kando(&work, &["migrate"]);
    assert!(!out.status.success(), "migrate should stop on a conflict");
    assert!(stderr_of(&out).contains("The board was not moved"), "{}", stderr_of(&out));
    assert!(std::fs::read_to_string(work.join(".kando/columns/backlog/1.md")).unwrap().contains("mine"));
    assert!(!work.join(".kando.toml").exists());
    assert_eq!(sb.git(&remote, &["rev-parse", "kando"]), before);
}

/// On a machine whose board never synced, the last sync takes the board from
/// the remote, as a first sync always did. What was here is kept in a copy.
#[test]
fn migrate_on_a_machine_that_never_synced_keeps_a_copy_of_what_was_there() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();

    let other = sb.root().join("other");
    sb.git(sb.root(), &["clone", &remote.to_string_lossy(), "other"]);
    assert_ok(&sb.kando(&other, &["init", "--git", "--name", "Team"]), "their init");
    assert_ok(&sb.kando(&other, &["add", "from the team"]), "their add");

    assert_ok(&sb.kando(&work, &["init", "--name", "Old"]), "init");
    use_the_old_sync_setup(&work);
    assert_ok(&sb.kando(&work, &["add", "only here"]), "add");

    assert_ok(&sb.kando(&work, &["migrate"]), "migrate");
    let list = stdout_of(&sb.kando(&work, &["list"]));
    assert!(list.contains("from the team"), "{list}");
    let kept = std::fs::read_to_string(work.join(".kando-before-migrate/columns/backlog/1.md")).unwrap();
    assert!(kept.contains("only here"), "{kept}");
}

#[test]
fn migrate_on_a_board_that_already_moved_changes_nothing() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--git"]), "init --git");
    let before = sb.git(&remote, &["rev-parse", "kando"]);
    let out = sb.kando(&work, &["migrate"]);
    assert_ok(&out, "migrate");
    assert!(stdout_of(&out).contains("Nothing to do"), "{}", stdout_of(&out));
    assert_eq!(sb.git(&remote, &["rev-parse", "kando"]), before);
}

// ── A remote that does not answer ──

/// The address of a remote that takes a connection and then says nothing.
/// After twenty seconds it hangs up, so a kando that forgot to give up fails
/// its test instead of hanging it.
fn silent_remote() -> String {
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let url = format!("git://127.0.0.1:{}/board.git", listener.local_addr().unwrap().port());
    listener.set_nonblocking(true).unwrap();
    std::thread::spawn(move || {
        let hang_up = std::time::Instant::now() + std::time::Duration::from_secs(20);
        let mut held = Vec::new();
        while std::time::Instant::now() < hang_up {
            match listener.accept() {
                Ok((connection, _)) => held.push(connection),
                Err(_) => std::thread::sleep(std::time::Duration::from_millis(10)),
            }
        }
    });
    url
}

/// Less than the twenty seconds after which the silent remote hangs up.
const QUICKLY: std::time::Duration = std::time::Duration::from_secs(15);

#[test]
fn a_network_timeout_that_is_not_a_number_is_refused() {
    let sb = Sandbox::new();
    let (_remote, work) = sb.remote_and_work();

    for args in [vec!["list"], vec![]] {
        let out = sb.kando_with_network_timeout(&work, "soon", &args);
        assert_eq!(out.status.code(), Some(1), "kando {args:?}");
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert!(
            stderr.contains("error: KANDO_NETWORK_TIMEOUT must be a number of seconds from 0 to 86400, got \"soon\""),
            "kando {args:?}: {stderr}"
        );
    }
    assert_ok(&sb.kando_with_network_timeout(&work, "", &["--help"]), "an empty setting");
}

/// The remote here takes the connection and then says nothing. Without a
/// limit git would wait until the remote hangs up.
#[test]
fn a_remote_that_says_nothing_does_not_hang_a_command() {
    let sb = Sandbox::new();
    let (_remote, work) = sb.remote_and_work();
    let url = silent_remote();
    sb.git(&work, &["remote", "set-url", "origin", &url]);
    std::fs::write(work.join(".kando.toml"), "branch = \"kando\"\n").unwrap();

    let started = std::time::Instant::now();
    let out = sb.kando_with_network_timeout(&work, "0.5", &["list"]);
    assert!(started.elapsed() < QUICKLY, "list took {:?}", started.elapsed());
    assert_eq!(out.status.code(), Some(1));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("git clone failed: gave up waiting for the remote after 0.5 seconds (see KANDO_NETWORK_TIMEOUT)"), "{stderr}");
    assert!(stderr.contains("KANDO_NETWORK_TIMEOUT"), "{stderr}");
    // Half a clone must not be taken for a shadow clone by the next command.
    let left_behind: Vec<_> = std::fs::read_dir(sb.cache())
        .map(|entries| entries.map(|e| e.unwrap().path()).filter(|p| p.join(".git").exists()).collect())
        .unwrap_or_default();
    assert!(left_behind.is_empty(), "{left_behind:?}");
}

/// A board that synced fine until its remote went quiet, which is what a
/// connection that died while the laptop slept looks like.
#[test]
fn a_board_whose_remote_went_quiet_still_works_offline() {
    let sb = Sandbox::new();
    let (_remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--git"]), "init --git");
    assert_ok(&sb.kando(&work, &["add", "from a better day"]), "add");

    // Point the repository and its shadow clone at a remote that takes the
    // connection and then says nothing. The shadow is found by a name made
    // from the address, so it is renamed to match.
    let url = silent_remote();
    let shadow = sb.shadow();
    let moved = shadow.with_file_name(kando::board::sync::shadow_dir_for(&url).file_name().unwrap());
    std::fs::rename(&shadow, &moved).unwrap();
    sb.git(&moved, &["remote", "set-url", "origin", &url]);
    sb.git(&work, &["remote", "set-url", "origin", &url]);

    let started = std::time::Instant::now();
    let run = |args: &[&str]| sb.kando_with_network_timeout(&work, "0.5", args);

    let out = run(&["list"]);
    assert_ok(&out, "list");
    assert!(String::from_utf8_lossy(&out.stdout).contains("from a better day"));

    let out = run(&["add", "while the remote is quiet"]);
    assert_ok(&out, "add");
    assert!(moved.join(".kando/columns/backlog/2.md").exists());
    assert!(sb.git(&moved, &["log", "--format=%s", "-1"]).contains("while the remote is quiet"));

    let out = run(&["sync"]);
    assert_eq!(out.status.code(), Some(1));
    let said = format!("{}{}", String::from_utf8_lossy(&out.stdout), String::from_utf8_lossy(&out.stderr));
    assert!(said.contains("Could not reach remote (offline)."), "{said}");
    assert!(said.contains("gave up waiting for the remote after 0.5 seconds (see KANDO_NETWORK_TIMEOUT)"), "{said}");
    assert!(said.contains("Changes are saved locally"), "{said}");

    let out = run(&["--json", "doctor"]);
    assert_eq!(out.status.code(), Some(1));
    let report: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    let reachable = report
        .as_array()
        .unwrap()
        .iter()
        .find(|check| check["name"] == "remote_reachable")
        .unwrap_or_else(|| panic!("no remote check in {report}"));
    assert_eq!(reachable["passed"], false, "{report}");

    // The four commands together finish in time, though each of them had to
    // give up on the remote once.
    assert!(started.elapsed() < QUICKLY, "the four commands took {:?}", started.elapsed());
}

#[test]
fn a_card_added_offline_under_a_taken_id_gets_a_new_one_on_the_next_command() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--git"]), "init --git");
    assert_ok(&sb.kando(&work, &["add", "first"]), "add first");

    // A second machine: its own checkout and its own cache.
    let other = sb.root().join("other");
    sb.git(sb.root(), &["clone", &remote.to_string_lossy(), "other"]);
    let other_cache = sb.root().join("other-cache");
    let other_cache = other_cache.to_string_lossy();
    assert_ok(&sb.kando_with_cache_dir(&other, &other_cache, &["init", "--git"]), "other init");

    // We add a card while the remote is out of reach, and the other machine
    // adds one in the meantime. Both get id 2.
    let away = sb.root().join("remote-away.git");
    std::fs::rename(&remote, &away).unwrap();
    let out = sb.kando(&work, &["add", "mine"]);
    assert_ok(&out, "add mine");
    assert!(String::from_utf8_lossy(&out.stdout).contains("Created 2: mine"));
    std::fs::rename(&away, &remote).unwrap();
    let out = sb.kando_with_cache_dir(&other, &other_cache, &["add", "theirs"]);
    assert_ok(&out, "add theirs");
    assert!(String::from_utf8_lossy(&out.stdout).contains("Created 2: theirs"));

    // The next command here says what happened and shows both cards.
    let out = sb.kando(&work, &["list", "--json"]);
    assert_ok(&out, "list");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("Your card 2 \"mine\" is now card 3, because the remote already had a card 2."),
        "{stderr}"
    );
    let cards: serde_json::Value = serde_json::from_slice(&out.stdout).expect("list --json is not JSON");
    let listed: Vec<(String, String)> = cards
        .as_array()
        .expect("an array of cards")
        .iter()
        .map(|c| (c["id"].as_str().unwrap().to_string(), c["title"].as_str().unwrap().to_string()))
        .collect();
    for card in [("1", "first"), ("2", "theirs"), ("3", "mine")] {
        assert!(listed.contains(&(card.0.to_string(), card.1.to_string())), "{listed:?}");
    }
    assert_eq!(listed.len(), 3, "{listed:?}");

    // It is said once, and the card goes out with the next sync.
    let out = sb.kando(&work, &["sync"]);
    assert_ok(&out, "sync");
    assert!(!String::from_utf8_lossy(&out.stderr).contains("is now card"));
    assert_eq!(
        cards_on_remote(&sb, &remote),
        [1, 2, 3].map(|id| format!(".kando/columns/backlog/{id}.md"))
    );

    // The card that had synced keeps its number on the machine it came from,
    // and nobody there is told anything.
    let out = sb.kando_with_cache_dir(&other, &other_cache, &["show", "2"]);
    assert_ok(&out, "other show 2");
    assert!(String::from_utf8_lossy(&out.stdout).contains("theirs"), "{out:?}");
    assert!(!String::from_utf8_lossy(&out.stderr).contains("is now card"), "{out:?}");

    // A new card on either machine gets a fresh id.
    let out = sb.kando_with_cache_dir(&other, &other_cache, &["add", "next"]);
    assert!(String::from_utf8_lossy(&out.stdout).contains("Created 4: next"), "{out:?}");
}

#[test]
fn kando_sync_says_which_card_got_a_new_id() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--git"]), "init --git");
    assert_ok(&sb.kando(&work, &["add", "first"]), "add first");

    let other = sb.root().join("other");
    sb.git(sb.root(), &["clone", &remote.to_string_lossy(), "other"]);
    let other_cache = sb.root().join("other-cache");
    let other_cache = other_cache.to_string_lossy();
    assert_ok(&sb.kando_with_cache_dir(&other, &other_cache, &["init", "--git"]), "other init");

    let away = sb.root().join("remote-away.git");
    std::fs::rename(&remote, &away).unwrap();
    assert_ok(&sb.kando(&work, &["add", "mine"]), "add mine");
    std::fs::rename(&away, &remote).unwrap();
    assert_ok(&sb.kando_with_cache_dir(&other, &other_cache, &["add", "theirs"]), "add theirs");

    let out = sb.kando(&work, &["sync"]);
    assert_ok(&out, "sync");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("Your card 2 \"mine\" is now card 3, because the remote already had a card 2."),
        "{stderr}"
    );
    assert_eq!(
        cards_on_remote(&sb, &remote),
        [1, 2, 3].map(|id| format!(".kando/columns/backlog/{id}.md"))
    );
}

#[test]
fn restoring_a_card_whose_id_is_taken_says_the_new_id() {
    let sb = Sandbox::new();
    let (_remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init"]), "init");
    assert_ok(&sb.kando(&work, &["add", "first"]), "add first");
    assert_ok(&sb.kando(&work, &["add", "gone"]), "add gone");
    assert_ok(&sb.kando(&work, &["delete", "2"]), "delete 2");

    // Another card 2 turns up, as it can when a board is copied or merged by hand.
    let backlog = work.join(".kando/columns/backlog");
    let first = std::fs::read_to_string(backlog.join("1.md")).unwrap();
    let newcomer = first.replace("id = \"1\"", "id = \"2\"").replace("first", "newcomer");
    std::fs::write(backlog.join("2.md"), newcomer).unwrap();

    let out = sb.kando(&work, &["trash", "restore", "2"]);
    assert_ok(&out, "trash restore");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("Card 2 is now card 3, because the board already has a card 2."),
        "{stderr}"
    );
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.contains("Restored 3"), "{stdout}");

    let out = sb.kando(&work, &["show", "3"]);
    assert_ok(&out, "show 3");
    assert!(String::from_utf8_lossy(&out.stdout).contains("gone"));
    let out = sb.kando(&work, &["show", "2"]);
    assert!(String::from_utf8_lossy(&out.stdout).contains("newcomer"));
}

#[test]
fn a_command_naming_an_id_that_was_just_renumbered_stops() {
    let sb = Sandbox::new();
    let (remote, work) = sb.remote_and_work();
    assert_ok(&sb.kando(&work, &["init", "--git"]), "init --git");
    assert_ok(&sb.kando(&work, &["add", "first"]), "add first");

    let other = sb.root().join("other");
    sb.git(sb.root(), &["clone", &remote.to_string_lossy(), "other"]);
    let other_cache = sb.root().join("other-cache");
    let other_cache = other_cache.to_string_lossy();
    assert_ok(&sb.kando_with_cache_dir(&other, &other_cache, &["init", "--git"]), "other init");

    let away = sb.root().join("remote-away.git");
    std::fs::rename(&remote, &away).unwrap();
    assert_ok(&sb.kando(&work, &["add", "mine"]), "add mine");
    std::fs::rename(&away, &remote).unwrap();
    assert_ok(&sb.kando_with_cache_dir(&other, &other_cache, &["add", "theirs"]), "add theirs");

    // Card 2 was ours when this was typed. By now it is the other machine's.
    let out = sb.kando(&work, &["delete", "2"]);
    assert!(!out.status.success(), "delete 2 went through: {out:?}");
    assert_eq!(String::from_utf8_lossy(&out.stdout), "");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("Your card 2 \"mine\" is now card 3"), "{stderr}");
    assert!(
        stderr.contains("Card 2 got the new id 3 in this sync, so nothing was done. Run the command again with the id you mean."),
        "{stderr}"
    );

    // Both cards are still there, and the same command now means card 2.
    let out = sb.kando(&work, &["show", "2"]);
    assert_ok(&out, "show 2");
    assert!(String::from_utf8_lossy(&out.stdout).contains("theirs"));
    let out = sb.kando(&work, &["delete", "3"]);
    assert_ok(&out, "delete 3");
    assert!(String::from_utf8_lossy(&out.stdout).contains("mine"), "{out:?}");
}

