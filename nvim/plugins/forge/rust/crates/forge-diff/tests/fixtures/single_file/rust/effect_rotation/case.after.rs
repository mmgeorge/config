fn render(signal: &mut Track) {
    signal.filter();
    signal.normalize();
    signal.compress();
    signal.write();
}
