fn reset(track: &mut Track) {
    track.rewind();
    track.tag();
    track.arm();
    track.flush();
    track.play();
}
