fn render(mixer: &mut Mixer) {
    mixer.render(0, |x| x.clamp(-1.0, 1.0));
    mixer.render(2, |x| x.clamp(-1.0, 0.8));
}
