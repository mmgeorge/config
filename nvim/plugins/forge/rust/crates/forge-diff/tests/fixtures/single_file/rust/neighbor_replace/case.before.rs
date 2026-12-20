fn reset(track: &mut Track) {
    track.flush();
    track.clear();
    track.tag();
    track.arm();
    track.play();
}
