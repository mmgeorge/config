#include <stdint.h>

enum { READY = 1, ALARM = 2, STALE = 4 };

uint8_t acknowledge(uint8_t flags) {
    flags |= READY;
    flags &= ~STALE;
    return flags;
}
