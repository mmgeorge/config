#ifndef STATION_ARCHIVE_H
#define STATION_ARCHIVE_H

#include "receiver.h"

#include <stdio.h>

#define ARCHIVE_FRAME_BYTES 9
#define ARCHIVE_LANES 2

#if defined(__STDC_VERSION__) && __STDC_VERSION__ >= 202311L
#define ARCHIVE_RESULT [[nodiscard]]
#else
#define ARCHIVE_RESULT
#endif

// The wire format has no padding. A reset still occupies an entire frame.
typedef uint8_t archive_frame[ARCHIVE_FRAME_BYTES];
typedef int16_t archive_pair[ARCHIVE_LANES];
typedef struct archive archive;
typedef struct archive_batch archive_batch;

typedef enum archive_status {
    ARCHIVE_OK = 0,
    ARCHIVE_BAD_KIND,
    ARCHIVE_BAD_SEQUENCE,
    ARCHIVE_FULL,
    ARCHIVE_NO_MEMORY,
    ARCHIVE_TRUNCATED,
    ARCHIVE_IO_ERROR,
} archive_status;

enum archive_channel { PORT = 0, STARBOARD = 1 };

typedef struct {
    unsigned include_resets : 1;
    unsigned include_faults : 1;
    unsigned include_samples : 1;
} archive_filter;

struct archive_stats {
    size_t accepted, rejected;
    size_t faults;
    uint16_t peak[ARCHIVE_LANES];
    struct {
        uint32_t first, last;
    } sequence;
};

union archive_detail {
    struct {
        uint32_t expected, actual;
    } sequence;
    size_t bytes_read;
    unsigned kind;
};

struct archive_error {
    archive_status status;
    size_t index;
    union archive_detail detail;
};

struct archive_batch {
    size_t count;
    struct event events[];
};

typedef bool archive_visitor(const struct event *event, void *context);
typedef void (*archive_logger)(const char *message, void *context);

extern const archive_filter archive_everything;
extern _Thread_local struct archive_error archive_last_error;

static inline bool archive_matches(archive_filter filter, enum event_kind kind) {
    switch (kind) {
    case SAMPLE: return filter.include_samples;
    case RESET: return filter.include_resets;
    case FAULT: return filter.include_faults;
    default: return false;
    }
}

ARCHIVE_RESULT archive *archive_create(size_t capacity);
void archive_destroy(archive *log);
unsigned archive_live_count(void);
struct archive_stats archive_statistics(const archive *log);

void archive_set_logger(archive *log, archive_logger logger, void *context);
const char *archive_status_name(archive_status status);

// Rejected frames leave the receiver and the accepted prefix untouched.
ARCHIVE_RESULT archive_status archive_append(archive *log, const struct event *event);
ARCHIVE_RESULT archive_status archive_read(archive *log, FILE *input);
ARCHIVE_RESULT archive_status archive_write(const archive *log, FILE *output);

size_t archive_visit(
    const archive *log,
    archive_filter filter,
    archive_visitor *visit,
    void *context
);

// The caller owns the returned snapshot and releases it with free().
ARCHIVE_RESULT archive_batch *archive_select(const archive *log, archive_filter filter);

void archive_encode(
    const struct event *restrict event,
    uint8_t output[restrict static ARCHIVE_FRAME_BYTES]
);

ARCHIVE_RESULT archive_status archive_decode(
    const uint8_t input[restrict static ARCHIVE_FRAME_BYTES],
    struct event *restrict event
);

#endif
