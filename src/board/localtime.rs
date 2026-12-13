//! Dates and times the way the person at this machine sees them.
//!
//! Everything kando stores is in UTC. `--json` and `--csv` print it that
//! way too, so that a board reads the same on every machine. What a person
//! reads on screen is in their own time zone. "Today" is their day as well:
//! a card due on the 12th is overdue when the 13th starts where they are,
//! not when it starts in Greenwich.

use chrono::{DateTime, Local, NaiveDate, TimeZone, Utc};

/// The calendar day of `time` in `zone`.
pub fn day_in<Tz: TimeZone>(time: DateTime<Utc>, zone: &Tz) -> NaiveDate {
    time.with_timezone(zone).date_naive()
}

/// `time` in `zone` to the minute, as `2026-03-09 23:30`.
pub fn minute_in<Tz: TimeZone>(time: DateTime<Utc>, zone: &Tz) -> String
where
    Tz::Offset: std::fmt::Display,
{
    time.with_timezone(zone).format("%Y-%m-%d %H:%M").to_string()
}

/// Whether two moments fall on the same calendar day in `zone`.
pub fn same_day_in<Tz: TimeZone>(a: DateTime<Utc>, b: DateTime<Utc>, zone: &Tz) -> bool {
    day_in(a, zone) == day_in(b, zone)
}

/// Whether two moments fall on the same calendar day on this machine.
pub fn same_day(a: DateTime<Utc>, b: DateTime<Utc>) -> bool {
    same_day_in(a, b, &Local)
}

/// The calendar day of `time` on this machine.
pub fn day(time: DateTime<Utc>) -> NaiveDate {
    day_in(time, &Local)
}

/// Today's date on this machine.
pub fn today() -> NaiveDate {
    day(Utc::now())
}

/// `time` on this machine to the minute, as `2026-03-09 23:30`.
pub fn minute(time: DateTime<Utc>) -> String {
    minute_in(time, &Local)
}

#[cfg(test)]
mod tests {
    use super::*;
    use chrono::FixedOffset;

    fn at(text: &str) -> DateTime<Utc> {
        text.parse().unwrap()
    }

    #[test]
    fn the_day_is_the_one_in_the_zone_asked_for() {
        let late = at("2026-03-09T23:30:00Z");
        let oslo = FixedOffset::east_opt(3600).unwrap();
        let new_york = FixedOffset::west_opt(5 * 3600).unwrap();

        assert_eq!(day_in(late, &Utc).to_string(), "2026-03-09");
        assert_eq!(day_in(late, &oslo).to_string(), "2026-03-10", "already tomorrow in Oslo");
        assert_eq!(day_in(late, &new_york).to_string(), "2026-03-09");

        let early = at("2026-03-09T02:00:00Z");
        assert_eq!(day_in(early, &new_york).to_string(), "2026-03-08", "still yesterday in New York");
    }

    #[test]
    fn the_time_is_the_one_in_the_zone_asked_for() {
        let late = at("2026-03-09T23:30:00Z");
        let oslo = FixedOffset::east_opt(3600).unwrap();
        assert_eq!(minute_in(late, &Utc), "2026-03-09 23:30");
        assert_eq!(minute_in(late, &oslo), "2026-03-10 00:30");
    }

    #[test]
    fn two_seconds_apart_can_be_two_days_and_which_two_depends_on_the_zone() {
        let before = at("2025-06-14T23:59:59Z");
        let after = at("2025-06-15T00:00:01Z");
        let oslo = FixedOffset::east_opt(2 * 3600).unwrap();

        assert!(!same_day_in(before, after, &Utc));
        assert!(same_day_in(before, after, &oslo), "both are a little before 02:00 on the 15th in Oslo");

        // Midnight in Oslo is 22:00 UTC.
        assert!(!same_day_in(at("2025-06-14T21:59:59Z"), at("2025-06-14T22:00:01Z"), &oslo));
        assert!(same_day_in(at("2025-06-14T21:59:59Z"), at("2025-06-14T22:00:01Z"), &Utc));
    }

    #[test]
    fn this_machine_agrees_with_its_own_zone() {
        let now = Utc::now();
        assert_eq!(day(now), day_in(now, &Local));
        assert_eq!(minute(now), minute_in(now, &Local));
    }
}
