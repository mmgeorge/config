fn render(signal: &mut Track) {
    signal.compress();
    signal.filter();
    signal.normalize();
    signal.write();
}
