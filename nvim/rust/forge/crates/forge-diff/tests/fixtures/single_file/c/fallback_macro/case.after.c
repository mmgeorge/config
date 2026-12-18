#include <stddef.h>

#ifdef SMALL_DEVICE
#define LOG_BYTES 256
#else
#define LOG_BYTES 1024
#endif

size_t log_capacity(void) {
    return LOG_BYTES;
}
