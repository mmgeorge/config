fn routing(mixer: &mut Mixer) {
    mixer.open_left();
    mixer.open_right();
    mixer.tune_left();
    mixer.tune_right();
    mixer.arm_left();
    mixer.arm_right();
    mixer.start();
}
