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
fn a_script_gets_the_cards_that_are_overdue_in_utc_wherever_it_runs() {
    let today = chrono::Utc::now().date_naive();
    let yesterday = today.pred_opt().unwrap().to_string();
    let dir = board();
    kando(dir.path(), "UTC", &["add", "Due yesterday in UTC", "--due", &yesterday]);
    kando(dir.path(), "UTC", &["add", "Due today in UTC", "--due", &today.to_string()]);

    // Where the day starts last, yesterday in UTC can still be today. Where
    // it starts first, today in UTC can already be yesterday. A script gets
    // the UTC answer either way.
    for zone in [FIRST, LAST, "UTC"] {
        for format in [&["--json", "list", "--overdue"][..], &["list", "--overdue", "--csv"]] {
            let out = kando(dir.path(), zone, format);
            assert!(out.contains("Due yesterday in UTC"), "{zone} {format:?}:\n{out}");
            assert!(!out.contains("Due today in UTC"), "{zone} {format:?}:\n{out}");
        }
    }
}

/// The `due` of the one card on the board, as `--json` prints it.
fn due_of_the_card(dir: &Path) -> String {
    let json = kando(dir, "UTC", &["--json", "list"]);
    let after = json.split("\"due\": \"").nth(1).unwrap_or_else(|| panic!("no due date in:\n{json}"));
    after[..10].to_string()
}

#[test]
fn a_due_date_counted_from_today_starts_at_the_local_day() {
    let template = "---\npriority = \"normal\"\ntags = []\nassignees = []\ndue_offset_days = 0\n---\n";
    // The same command at the same moment in the two zones that are 26
    // hours apart. It is never the same date in both, so the two cards get
    // different due dates if "today" is the local day and the same date if
    // it is not.
    let mut dues = Vec::new();
    for zone in [FIRST, LAST] {
        let dir = board();
        let templates = dir.path().join(".kando/templates");
        fs::create_dir_all(&templates).unwrap();
        fs::write(templates.join("soon.md"), template).unwrap();
        kando(dir.path(), zone, &["add", "Made there", "--template", "soon"]);
        dues.push(due_of_the_card(dir.path()));
    }
    assert!(dues[0] > dues[1], "first zone {} and last zone {}", dues[0], dues[1]);

    // The first zone is 14 hours ahead of UTC. The day may turn while the
    // test runs, so it is read before and after.
    let day_there = || (chrono::Utc::now() + chrono::TimeDelta::hours(14)).date_naive().to_string();
    let before = day_there();
    let dir = board();
    let templates = dir.path().join(".kando/templates");
    fs::create_dir_all(&templates).unwrap();
    fs::write(templates.join("soon.md"), template).unwrap();
    kando(dir.path(), FIRST, &["add", "Made ahead", "--template", "soon"]);
    let due = due_of_the_card(dir.path());
    assert!(due == before || due == day_there(), "due {due}, today there {before}");
}

#[test]
fn the_metrics_count_a_week_from_the_local_monday_for_a_person_and_from_utc_for_a_script() {
    use chrono::Datelike;
    // The last Sunday that is over, half an hour before midnight in UTC. Two
    // hours further east that is Monday of the week after.
    let today = chrono::Utc::now().date_naive();
    let days_back = match today.weekday().num_days_from_sunday() {
        0 => 7,
        days => u64::from(days),
    };
    let sunday = today.checked_sub_days(chrono::Days::new(days_back)).unwrap();
    assert_eq!(sunday.weekday(), chrono::Weekday::Sun);
    let monday = sunday.succ_opt().unwrap();
    let week = |day: chrono::NaiveDate| format!("{}-W{:02}", day.iso_week().year(), day.iso_week().week());
    assert_ne!(week(sunday), week(monday));

    let dir = board();
    kando(dir.path(), "UTC", &["add", "Finished on Sunday night"]);
    kando(dir.path(), "UTC", &["move", "1", "done"]);
    let card = dir.path().join(".kando/columns/done/1.md");
    let finished = format!("{sunday}T23:30:00Z");
    for key in ["created", "updated", "started", "completed"] {
        set_time(&card, key, &finished);
    }

    let seen_ahead = kando(dir.path(), AHEAD, &["metrics", "--weeks", "3"]);
    assert!(seen_ahead.contains(&week(monday)), "{seen_ahead}");
    assert!(!seen_ahead.contains(&week(sunday)), "{seen_ahead}");
    let seen_in_utc = kando(dir.path(), "UTC", &["metrics", "--weeks", "3"]);
    assert!(seen_in_utc.contains(&week(sunday)), "{seen_in_utc}");

    let csv = kando(dir.path(), AHEAD, &["metrics", "--weeks", "3", "--csv"]);
    assert!(csv.contains(&week(sunday)) && !csv.contains(&week(monday)), "{csv}");
    let json = kando(dir.path(), AHEAD, &["--json", "metrics", "--weeks", "3"]);
    assert!(json.contains(&week(sunday)) && !json.contains(&week(monday)), "{json}");
}
