int offline(void) { return 0; }
int passes(int hits, int misses) {
    int total = hits + misses;
    if (!total) return 0;
    int percent = hits * 100 / total;
    if (percent < 0) return 0;
    return percent >= 75;
}
