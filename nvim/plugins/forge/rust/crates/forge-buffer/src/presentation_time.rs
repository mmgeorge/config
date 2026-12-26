use std::time::{SystemTime, UNIX_EPOCH};

struct Timestamp {
    year: i64,
    month: i64,
    day: i64,
    epoch: i64,
}

/// Format the newest timestamp, falling back to the shortest age or the last label in lexical order.
pub fn latest_activity<'source>(values: impl IntoIterator<Item = &'source str>) -> String {
    let mut latest: Option<(&str, i64)> = None;
    let mut relative_fallback: Option<(&str, u64)> = None;
    let mut fallback = "";
    for value in values {
        if let Some(timestamp) = parse(value) {
            if latest.is_none_or(|(_, epoch)| timestamp.epoch > epoch) {
                latest = Some((value, timestamp.epoch));
            }
        } else if let Some(days) = relative_days(value) {
            if relative_fallback.is_none_or(|(_, current)| days < current) {
                relative_fallback = Some((value, days));
            }
        } else if value > fallback {
            fallback = value;
        }
    }
    relative(latest.map_or_else(
        || relative_fallback.map_or(fallback, |(value, _)| value),
        |(value, _)| value,
    ))
}

fn relative_days(value: &str) -> Option<u64> {
    let (count, suffix) = value.trim().split_once(' ')?;
    matches!(suffix, "day ago" | "days ago")
        .then(|| count.parse().ok())
        .flatten()
}

/// Format a timestamp relative to the current clock, preserving unrecognized labels.
pub fn relative(value: &str) -> String {
    let now = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |duration| duration.as_secs().min(i64::MAX as u64) as i64);
    relative_at(value, now)
}

/// Format a Unix millisecond timestamp relative to the supplied Unix millisecond clock.
pub fn relative_ms(timestamp_ms: i64, now_ms: i64) -> String {
    let epoch = timestamp_ms.div_euclid(1_000);
    relative_epoch(epoch, now_ms.div_euclid(1_000), || civil_date(epoch))
}

fn relative_at(value: &str, now: i64) -> String {
    let value = value.trim();
    let Some(timestamp) = parse(value) else {
        return value.into();
    };
    relative_epoch(timestamp.epoch, now, || {
        (timestamp.year, timestamp.month, timestamp.day)
    })
}

fn relative_epoch(epoch: i64, now: i64, date: impl FnOnce() -> (i64, i64, i64)) -> String {
    let seconds = now.saturating_sub(epoch);
    if seconds < 60 {
        return "just now".into();
    }
    if seconds < 3600 {
        return ago(seconds / 60, "minute");
    }
    if seconds < 86400 {
        return ago(seconds / 3600, "hour");
    }
    let days = now.div_euclid(86400) - epoch.div_euclid(86400);
    match days {
        1 => "Yesterday".into(),
        2..=6 | 14..=29 => ago(days, "day"),
        7..=13 => "Last week".into(),
        30..=59 => "Last month".into(),
        _ => {
            let (year, month, day) = date();
            let months = [
                "January",
                "February",
                "March",
                "April",
                "May",
                "June",
                "July",
                "August",
                "September",
                "October",
                "November",
                "December",
            ];
            format!("{} {day}, {year}", months[month as usize - 1])
        }
    }
}

fn civil_date(epoch: i64) -> (i64, i64, i64) {
    // Count from the same March-based Gregorian era as the timestamp parser.
    let days = epoch.div_euclid(86_400) + 719_468;
    let era = days.div_euclid(146_097);
    let day_of_era = days.rem_euclid(146_097);
    let year_of_era =
        (day_of_era - day_of_era / 1_460 + day_of_era / 36_524 - day_of_era / 146_096) / 365;
    let day_of_year = day_of_era - (365 * year_of_era + year_of_era / 4 - year_of_era / 100);
    let march_month = (5 * day_of_year + 2) / 153;
    let day = day_of_year - (153 * march_month + 2) / 5 + 1;
    let month = if march_month < 10 {
        march_month + 3
    } else {
        march_month - 9
    };
    let year = era * 400 + year_of_era + i64::from(month <= 2);
    (year, month, day)
}

fn ago(count: i64, unit: &str) -> String {
    format!("{count} {unit}{} ago", if count == 1 { "" } else { "s" })
}

fn parse(value: &str) -> Option<Timestamp> {
    let value = value.trim();
    if value.len() < 19
        || value.get(4..5)? != "-"
        || value.get(7..8)? != "-"
        || !matches!(value.get(10..11)?, "T" | " ")
        || value.get(13..14)? != ":"
        || value.get(16..17)? != ":"
    {
        return None;
    }
    let number = |start, end| value.get(start..end)?.parse::<i64>().ok();
    let year = number(0, 4)?;
    let month = number(5, 7)?;
    let day = number(8, 10)?;
    let hour = number(11, 13)?;
    let minute = number(14, 16)?;
    let second = number(17, 19)?;
    let leap = year % 4 == 0 && (year % 100 != 0 || year % 400 == 0);
    let month_length = [
        31,
        if leap { 29 } else { 28 },
        31,
        30,
        31,
        30,
        31,
        31,
        30,
        31,
        30,
        31,
    ];
    if !(1..=12).contains(&month)
        || !(1..=month_length[month as usize - 1]).contains(&day)
        || !(0..24).contains(&hour)
        || !(0..60).contains(&minute)
        || !(0..60).contains(&second)
    {
        return None;
    }
    let suffix = value.get(19..)?;
    let zone = if let Some(fraction) = suffix.strip_prefix('.') {
        fraction.trim_start_matches(|character: char| character.is_ascii_digit())
    } else {
        suffix
    };
    let offset = match zone {
        "" | "Z" | "z" => 0,
        _ if zone.len() == 6 && matches!(zone.get(0..1)?, "+" | "-") && zone.get(3..4)? == ":" => {
            let zone_hour = zone.get(1..3)?.parse::<i64>().ok()?;
            let zone_minute = zone.get(4..6)?.parse::<i64>().ok()?;
            if zone_hour > 23 || zone_minute > 59 {
                return None;
            }
            (zone_hour * 3600 + zone_minute * 60) * if zone.starts_with('-') { -1 } else { 1 }
        }
        _ => return None,
    };
    let adjusted_year = year - i64::from(month <= 2);
    let era = adjusted_year.div_euclid(400);
    let year_in_era = adjusted_year - era * 400;
    let adjusted_month = month + if month > 2 { -3 } else { 9 };
    let day_in_year = (153 * adjusted_month + 2) / 5 + day - 1;
    let days = era * 146097 + year_in_era * 365 + year_in_era / 4 - year_in_era / 100 + day_in_year
        - 719468;
    Some(Timestamp {
        year,
        month,
        day,
        epoch: days * 86400 + hour * 3600 + minute * 60 + second - offset,
    })
}
