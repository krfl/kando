//! Several kando commands on one local board at the same time.
//!
//! The binary runs as a child process in a temporary folder. Where a test
//! needs "another kando" that keeps the board busy, it takes the board's lock
//! itself.

use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};
use std::time::{Duration, Instant};

use kando_core::{BoardContext, BoardMode};

/// A command stuck behind the lock gives up after a minute. Nothing here
/// should take anywhere near that long, so half a minute counts as stuck.
const TOO_LONG: Duration = Duration::from_secs(30);

fn kando(dir: &Path, args: &[&str]) -> Command {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_kando"));
    cmd.args(args)
        .current_dir(dir)
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        // Local boards never use the cache. This points it at the temporary
        // folder in case one ever does.
        .env("KANDO_CACHE_DIR", dir.join("cache"));
    cmd
}

fn run(dir: &Path, args: &[&str]) -> Output {
    kando(dir, args).output().unwrap()
}

fn assert_ok(out: &Output, what: &str) {
    assert!(
        out.status.success(),
        "{what} failed:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
}

/// A new local board in a temporary folder.
fn new_board() -> (tempfile::TempDir, PathBuf, BoardContext) {
    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path().to_path_buf();
    assert_ok(&run(&dir, &["init", "--name", "Test"]), "init");
    let ctx = BoardContext {
        kando_dir: dir.join(".kando"),
        project_root: dir.clone(),
        mode: BoardMode::Local,
    };
    (tmp, dir, ctx)
}

/// (id, title) of every card on the board.
fn cards(dir: &Path) -> Vec<(u32, String)> {
    let out = run(dir, &["--json", "list"]);
    assert_ok(&out, "list");
    let listed: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    let mut cards: Vec<(u32, String)> = listed
        .as_array()
        .unwrap()
        .iter()
        .map(|c| (c["id"].as_str().unwrap().parse().unwrap(), c["title"].as_str().unwrap().to_string()))
        .collect();
    cards.sort();
    cards
}

#[test]
fn commands_run_at_once_all_keep_their_cards() {
    let (_tmp, dir, _ctx) = new_board();

    let running: Vec<_> = (1..=12)
        .map(|i| kando(&dir, &["add", &format!("card {i}")]).spawn().unwrap())
        .collect();
    for child in running {
        assert_ok(&child.wait_with_output().unwrap(), "add");
    }

    let cards = cards(&dir);
    let ids: Vec<u32> = cards.iter().map(|(id, _)| *id).collect();
    assert_eq!(ids, (1..=12).collect::<Vec<u32>>(), "every card should have an id of its own");
    let mut titles: Vec<&str> = cards.iter().map(|(_, title)| title.as_str()).collect();
    titles.sort();
    let mut expected: Vec<String> = (1..=12).map(|i| format!("card {i}")).collect();
    expected.sort();
    assert_eq!(titles, expected);
}

#[test]
fn different_commands_run_at_once_all_take_effect() {
    let (_tmp, dir, _ctx) = new_board();
    for i in 1..=4 {
        assert_ok(&run(&dir, &["add", &format!("card {i}")]), "add");
    }

    let running = vec![
        kando(&dir, &["move", "1", "in-progress"]).spawn().unwrap(),
        kando(&dir, &["edit", "2", "--title", "renamed"]).spawn().unwrap(),
        kando(&dir, &["delete", "3"]).spawn().unwrap(),
        kando(&dir, &["add", "card 5"]).spawn().unwrap(),
        kando(&dir, &["col", "add", "Review"]).spawn().unwrap(),
        kando(&dir, &["config", "wip", "in-progress", "3"]).spawn().unwrap(),
    ];
    for child in running {
        assert_ok(&child.wait_with_output().unwrap(), "command");
    }

    let listed = run(&dir, &["--json", "list"]);
    let listed: serde_json::Value = serde_json::from_slice(&listed.stdout).unwrap();
    let card = |id: &str| listed.as_array().unwrap().iter().find(|c| c["id"] == id).cloned();
    assert_eq!(card("1").unwrap()["column"], "In Progress");
    assert_eq!(card("2").unwrap()["title"], "renamed");
    assert!(card("3").is_none(), "card 3 should be in the trash");
    assert_eq!(card("5").unwrap()["title"], "card 5");

    let columns = run(&dir, &["--json", "col", "list"]);
    let columns = String::from_utf8_lossy(&columns.stdout).to_string();
    assert!(columns.contains("\"review\""), "{columns}");
    let config = std::fs::read_to_string(dir.join(".kando/config.toml")).unwrap();
    assert!(config.contains("wip_limit = 3"), "{config}");
}

#[test]
fn a_command_waits_for_the_board_instead_of_failing() {
    let (_tmp, dir, ctx) = new_board();
    let held = ctx.lock(Duration::ZERO).unwrap();
    let hold_for = Duration::from_millis(500);
    let holder = std::thread::spawn(move || {
        std::thread::sleep(hold_for);
        drop(held);
    });

    let started = Instant::now();
    let out = run(&dir, &["add", "patient"]);
    let took = started.elapsed();
    holder.join().unwrap();

    assert_ok(&out, "add");
    // The sleep can only run long, so a slow machine should not trip this.
    assert!(took >= hold_for - Duration::from_millis(50), "finished after {took:?}, before the board was free");
    assert_eq!(cards(&dir), vec![(1, "patient".to_string())]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(!stderr.contains("Waiting"), "a short wait should go unmentioned: {stderr}");
}

/// A command started while the test holds the board, with what it writes to
/// stderr going to a file so it can be read while the command still runs.
struct Waiting {
    what: String,
    child: std::process::Child,
    stderr: PathBuf,
}

const WAIT_NOTICE: &str = "Waiting for another kando to finish with this board";

fn start_while_held(dir: &Path, args: &[&str]) -> Waiting {
    let what = args.join(" ");
    let stderr = dir.join(format!("stderr-{}.txt", what.replace(' ', "-")));
    let child = kando(dir, args)
        .stderr(std::fs::File::create(&stderr).unwrap())
        .spawn()
        .unwrap();
    Waiting { what, child, stderr }
}

impl Waiting {
    /// Come back once the command has said that it is waiting. A command
    /// that finishes instead did not wait for the board at all.
    fn until_it_says_so(&mut self) {
        let give_up = Instant::now() + TOO_LONG;
        loop {
            let said = std::fs::read_to_string(&self.stderr).unwrap_or_default();
            if said.contains(WAIT_NOTICE) {
                return;
            }
            if let Some(status) = self.child.try_wait().unwrap() {
                panic!("`kando {}` did not wait for the board, it ended with {status}: {said}", self.what);
            }
            assert!(Instant::now() < give_up, "`kando {}` never said it was waiting", self.what);
            std::thread::sleep(Duration::from_millis(20));
        }
    }

    fn finish(self) -> Output {
        self.child.wait_with_output().unwrap()
    }
}

/// Each of these is started while the board is held. Every one has to say
/// that it is waiting, which only a command that asked for the lock does, and
/// every one has to go through once the board is free.
#[test]
fn every_command_that_changes_the_board_waits_for_it() {
    let (_tmp, dir, ctx) = new_board();
    for i in 1..=6 {
        assert_ok(&run(&dir, &["add", &format!("card {i}")]), "add");
    }
    assert_ok(&run(&dir, &["delete", "4"]), "delete");
    assert_ok(&run(&dir, &["move", "5", "archive"]), "archive");
    assert_ok(&run(&dir, &["template", "add", "old", "--json"]), "template add");
    assert_ok(&run(&dir, &["hooks", "add", "post-move", "--json"]), "hooks add");

    let held = ctx.lock(Duration::ZERO).unwrap();
    let mut waiting: Vec<Waiting> = [
        vec!["add", "new"],
        vec!["move", "1", "in-progress"],
        vec!["edit", "2", "--title", "renamed"],
        vec!["delete", "3"],
        vec!["trash", "restore", "4"],
        vec!["archive", "restore", "5"],
        vec!["col", "add", "Review"],
        vec!["col", "hide", "done"],
        vec!["config", "wip", "in-progress", "3"],
        vec!["config", "stale-days", "9"],
        vec!["template", "add", "bug", "--json"],
        vec!["template", "remove", "old"],
        vec!["hooks", "add", "post-create", "--json"],
        vec!["hooks", "remove", "post-move"],
    ]
    .iter()
    .map(|args| start_while_held(&dir, args))
    .collect();
    for command in &mut waiting {
        command.until_it_says_so();
    }
    drop(held);
    for command in waiting {
        let what = command.what.clone();
        assert_ok(&command.finish(), &what);
    }

    // Emptying the trash would get in the way of the restore above, so it
    // has a turn of its own.
    let held = ctx.lock(Duration::ZERO).unwrap();
    let mut purge = start_while_held(&dir, &["trash", "purge"]);
    purge.until_it_says_so();
    drop(held);
    assert_ok(&purge.finish(), "trash purge");

    let titles: Vec<String> = cards(&dir).into_iter().map(|(_, title)| title).collect();
    for expected in ["new", "renamed", "card 4", "card 5"] {
        assert!(titles.iter().any(|t| t == expected), "{expected} is missing from {titles:?}");
    }
    assert!(!titles.iter().any(|t| t == "card 3"), "{titles:?}");
}

#[test]
fn reading_a_local_board_does_not_wait_for_the_lock() {
    let (_tmp, dir, ctx) = new_board();
    assert_ok(&run(&dir, &["add", "one"]), "add");
    assert_ok(&run(&dir, &["template", "add", "bug", "--json"]), "template add");
    let _held = ctx.lock(Duration::ZERO).unwrap();

    let started = Instant::now();
    for args in [
        vec!["list"],
        vec!["show", "1"],
        vec!["tags"],
        vec!["col", "list"],
        vec!["config", "show"],
        vec!["metrics"],
        vec!["log"],
        vec!["trash"],
        vec!["archive", "list"],
        vec!["template", "list"],
        vec!["hooks", "list"],
        vec!["doctor"],
        vec!["sync-status"],
    ] {
        assert_ok(&run(&dir, &args), &args.join(" "));
    }
    assert!(started.elapsed() < TOO_LONG, "reading waited for the lock");
}

#[test]
fn reading_a_local_board_leaves_no_lock_file() {
    let (_tmp, dir, ctx) = new_board();
    assert_ok(&run(&dir, &["list"]), "list");
    assert!(!ctx.lock_path().exists(), "list made a lock file");

    assert_ok(&run(&dir, &["add", "one"]), "add");
    assert!(ctx.lock_path().exists());
    // Listed from the start, so the first change does not touch the ignore
    // file of a board that is already committed.
    assert_eq!(
        std::fs::read_to_string(dir.join(".kando/.gitignore")).unwrap().replace("\r\n", "\n"),
        "local.toml\n.lock\n"
    );
}

/// The editor here is a script that runs kando itself. If the board were
/// still locked while the editor is open, that kando would wait for a minute
/// and give up.
#[cfg(unix)]
#[test]
fn an_open_editor_does_not_keep_the_board_locked() {
    use std::os::unix::fs::PermissionsExt;

    let (_tmp, dir, _ctx) = new_board();
    assert_ok(&run(&dir, &["add", "to edit"]), "add");
    let editor = dir.join("editor.sh");
    std::fs::write(
        &editor,
        "#!/bin/sh\n\"$KANDO_UNDER_TEST\" add \"added while editing $(basename \"$1\")\" >/dev/null 2>&1 || exit 7\n",
    )
    .unwrap();
    std::fs::set_permissions(&editor, std::fs::Permissions::from_mode(0o755)).unwrap();

    let started = Instant::now();
    for args in [
        vec!["edit", "1"],
        vec!["template", "add", "bug"],
        vec!["template", "edit", "bug"],
        vec!["hooks", "add", "post-create"],
        vec!["hooks", "edit", "post-create"],
    ] {
        let out = kando(&dir, &args)
            .env("EDITOR", &editor)
            .env("KANDO_UNDER_TEST", env!("CARGO_BIN_EXE_kando"))
            .output()
            .unwrap();
        assert_ok(&out, &args.join(" "));
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert!(!stderr.contains("exited with"), "the kando inside the editor failed: {stderr}");
    }
    assert!(started.elapsed() < TOO_LONG, "the editor's kando waited for the lock");

    let titles: Vec<String> = cards(&dir).into_iter().map(|(_, title)| title).collect();
    assert_eq!(
        titles,
        [
            "to edit",
            "added while editing 1.md",
            "added while editing bug.md",
            "added while editing bug.md",
            "added while editing post-create",
            "added while editing post-create",
        ]
    );
}
