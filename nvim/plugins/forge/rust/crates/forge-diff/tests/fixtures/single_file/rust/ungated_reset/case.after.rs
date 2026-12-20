fn reset(track: &mut Track) {
    track.stop();
    track.seek(0);
    track.rewind_clock();
    track.close();
}
