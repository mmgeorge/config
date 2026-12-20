fn send(track: &mut Track, level: i16) {
    if level > 8 {
        track.compress(level);
        track.flush();
    }
    track.capture();
    track.tag();
    track.tick();
    track.finish();
}
