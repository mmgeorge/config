use forge_buffer::presentation_time::relative_ms;

#[test]
fn updates_relative_minutes_from_a_fixed_clock() {
    let created_at = 1_709_208_000_000;

    assert_eq!(relative_ms(created_at, created_at + 59_999), "just now");
    assert_eq!(relative_ms(created_at, created_at + 60_000), "1 minute ago");
    assert_eq!(
        relative_ms(created_at, created_at + 120_000),
        "2 minutes ago"
    );
}

#[test]
fn formats_an_old_leap_day_as_a_calendar_date() {
    let leap_day = 1_709_208_000_000;
    let now = 1_717_243_200_000;

    assert_eq!(relative_ms(leap_day, now), "February 29, 2024");
}
