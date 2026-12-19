namespace wall {
    long ticks();
}

namespace media {
    long ticks();
}

long playback_delta(long start) {
    return media::ticks() - start;
}

long elapsed(long start) {
    return wall::ticks() - start;
}
