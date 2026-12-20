int cooldown(int tick) {
    return tick + 20;
}

int current_limit() {
    return limits::daily + limits::extra;
}
