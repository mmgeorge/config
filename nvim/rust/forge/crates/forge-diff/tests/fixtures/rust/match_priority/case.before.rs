enum Tick {
    Beat(u32),
    Pause,
}

/// Format the current metronome state.
fn label(tick: Tick) -> &'static str {
    match tick {
        Tick::Beat(_) => "beat",
        Tick::Pause => "pause",
    }
}
