fn send(track: &mut Track, level: i16) {
    track.capture();
    track.tag();
    track.tick();
    if track.armed() {
        if level >= 8 {
            track.compress(level);
            track.flush();
        }
    }
    track.finish();
}
