fn reset(track: &mut Track) {
    track.stop();
    if track.active() {
        track.seek(0);
        track.rewind_clock();
    }
    track.close();
}
