fn record(track: &mut Track, level: i16) {
    track.meter(level);
    track.encode(level);
    track.flush();
    track.tick();
}
