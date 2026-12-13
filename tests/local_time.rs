//! What a person reads is in their own time zone. What a script reads with
//! `--json` or `--csv` is in UTC.
//!
//! The binary runs as a child process with `TZ` set, which is how a Unix
//! machine tells a program its time zone. Windows does not go by `TZ`, so
//! these tests run on Unix only. The zone names look backwards: `Etc/GMT-2`
//! is two hours ahead of UTC.
#![cfg(unix)]

use std::fs;
use std::path::Path;
use std::process::{Command, Stdio};

/// Two hours ahead of UTC.
const AHEAD: &str = "Etc/GMT-2";
/// The first place on earth to start a new day.
const FIRST: &str = "Etc/GMT-14";
/// The last place on earth to start a new day.
const LAST: &str = "Etc/GMT+12";

/// Half an hour before midnight in UTC, so already the next day in `AHEAD`.
const LATE: &str = "2026-03-09T23:30:00Z";

fn kando(dir: &Path, zone: &str, args: &[&str]) -> String {
    let out = Command::new(env!("CARGO_BIN_EXE_kando"))
        .args(args)
        .current_dir(dir)
        .env("TZ", zone)
        .env("KANDO_CACHE_DIR", dir.join("cache"))
        .stdin(Stdio::null())
        .output()
        .unwrap();
    assert!(
        out.status.success(),
        "kando {args:?} failed:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8_lossy(&out.stdout).into_owned()
}

/// Set `key = "value"` in the frontmatter of a file kando wrote, replacing
/// the line when the key is there and adding it when it is not.
fn set_time(path: &Path, key: &str, value: &str) {
    let text = fs::read_to_string(path).unwrap();
    let new_line = format!("{key} = \"{value}\"");
    let mut lines: Vec<String> = text.lines().map(str::to_string).collect();
    match lines.iter().position(|line| line.starts_with(&format!("{key} = "))) {
        Some(at) => lines[at] = new_line,
        None => {
            // The second `---` ends the frontmatter of a card.
            let end = lines.iter().rposition(|line| line == "---").unwrap();
            lines.insert(end, new_line);
        }
    }
    fs::write(path, lines.join("\n") + "\n").unwrap();
}

fn board() -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    kando(dir.path(), "UTC", &["init"]);
    dir
}

#[test]
fn the_trash_shows_local_time_to_a_person_and_utc_to_a_script() {
    let dir = board();
    kando(dir.path(), "UTC", &["add", "Thrown away"]);
    kando(dir.path(), "UTC", &["delete", "1"]);
    set_time(&dir.path().join(".kando/trash/_meta.toml"), "deleted", LATE);

    let seen_ahead = kando(dir.path(), AHEAD, &["trash"]);
    assert!(seen_ahead.contains("(2026-03-10 01:30)"), "{seen_ahead}");
    let seen_in_utc = kando(dir.path(), "UTC", &["trash"]);
    assert!(seen_in_utc.contains("(2026-03-09 23:30)"), "{seen_in_utc}");

    let json = kando(dir.path(), AHEAD, &["--json", "trash"]);
    assert!(json.contains(LATE), "{json}");
}

#[test]
fn the_archive_shows_the_local_day_to_a_person_and_the_utc_day_in_csv() {
    let dir = board();
    kando(dir.path(), "UTC", &["add", "Finished late"]);
    kando(dir.path(), "UTC", &["move", "1", "archive"]);
    set_time(&dir.path().join(".kando/columns/archive/1.md"), "completed", LATE);

    let seen_ahead = kando(dir.path(), AHEAD, &["archive", "list"]);
    assert!(seen_ahead.contains("completed 2026-03-10"), "{seen_ahead}");
    let seen_in_utc = kando(dir.path(), "UTC", &["archive", "list"]);
    assert!(seen_in_utc.contains("completed 2026-03-09"), "{seen_in_utc}");

    let csv = kando(dir.path(), AHEAD, &["list", "--column", "archive", "--csv"]);
    assert!(csv.trim_end().ends_with(",2026-03-09"), "{csv}");
    let json = kando(dir.path(), AHEAD, &["--json", "list", "--column", "archive"]);
    assert!(json.contains("2026-03-09T23:30:00"), "{json}");
}

#[test]
fn a_card_is_overdue_when_its_day_is_over_where_you_are() {
    // The day before today in the zone that is furthest ahead. There that
    // day is over. In the zone that is furthest behind, 26 hours earlier, it
    // is today at the latest.
    let today_in_first = (chrono::Utc::now() + chrono::TimeDelta::hours(14)).date_naive();
    let due = today_in_first.pred_opt().unwrap().to_string();

    let dir = board();
    kando(dir.path(), "UTC", &["add", "Hand in the report", "--due", &due]);

    let first = kando(dir.path(), FIRST, &["list", "--overdue"]);
    assert!(first.contains("Hand in the report"), "overdue where the day is over:\n{first}");
    assert!(first.contains("[overdue"), "{first}");

    let last = kando(dir.path(), LAST, &["list", "--overdue"]);
    assert!(!last.contains("Hand in the report"), "not overdue where the day is not over:\n{last}");
    let all = kando(dir.path(), LAST, &["list"]);
    assert!(all.contains(&format!("[due {due}]")), "{all}");
}

#[test]
fn a_due_date_counted_from_today_starts_at_the_local_day() {
    let dir = board();
    let templates = dir.path().join(".kando/templates");
    fs::create_dir_all(&templates).unwrap();
    let template = "---\npriority = \"normal\"\ntags = []\nassignees = []\ndue_offset_days = 0\n---\n";
    fs::write(templates.join("soon.md"), template).unwrap();

    kando(dir.path(), FIRST, &["add", "Made ahead", "--template", "soon"]);
    let json = kando(dir.path(), "UTC", &["--json", "list"]);
    let today_in_first = (chrono::Utc::now() + chrono::TimeDelta::hours(14)).date_naive();
    assert!(json.contains(&format!("\"due\": \"{today_in_first}\"")), "{json}");
}
