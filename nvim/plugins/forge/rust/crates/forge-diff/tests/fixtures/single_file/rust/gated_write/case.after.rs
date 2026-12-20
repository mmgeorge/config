fn record(track: &mut Track, level: i16) {
    track.meter(level);
    if !track.paused() {
        track.encode(level);
        track.flush();
    }
    track.tick();
}
