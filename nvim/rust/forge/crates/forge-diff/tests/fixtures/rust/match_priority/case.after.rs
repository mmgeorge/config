enum Tick {
    Beat(u32),
    Pause,
}

/// Format the current metronome state.
fn label(tick: Tick) -> &'static str {
    match tick {
        Tick::Beat(n) if n % 4 == 0 => "accent",
        Tick::Beat(_) => "beat",
        Tick::Pause => "pause",
    }
}
