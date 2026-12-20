#include "archive.h"

#include <stdarg.h>
#include <stdatomic.h>
#include <stdlib.h>

#define ARCHIVE_STATES(X)       \
    X(OK)                       \
    X(BAD_KIND)                 \
    X(BAD_SEQUENCE)             \
    X(FULL)                     \
    X(NO_MEMORY)                \
    X(TRUNCATED)                \
    X(IO_ERROR)

#define ARCHIVE_LOG(log, ...)                    \
    do {                                         \
        if ((log)->logger != NULL) {              \
            log_message((log), __VA_ARGS__);      \
        }                                        \
    } while (0)

struct archive {
    struct receiver receiver;
    struct archive_stats stats;
    archive_logger logger;
    void *context;
    size_t capacity;
    struct event events[];
};

static _Atomic unsigned live_count;
_Thread_local struct archive_error archive_last_error;

const archive_filter archive_everything = {
    .include_samples = true,
    .include_faults = true,
    .include_resets = true,
};

const char *archive_status_name(archive_status status) {
    switch (status) {
#define STATUS_CASE(name) case ARCHIVE_##name: return #name;
        ARCHIVE_STATES(STATUS_CASE)
#undef STATUS_CASE
    default: return "UNKNOWN";
    }
}

static void log_message(const archive *log, const char *format, ...) {
    va_list arguments;
    va_start(arguments, format);
    va_list copy;
    va_copy(copy, arguments);
    int length = vsnprintf(NULL, 0, format, copy);
    va_end(copy);
    if (length >= 0 && (uintmax_t)length < SIZE_MAX) {
        size_t bytes = (size_t)length + 1;
        char *message = malloc(bytes);
        if (message != NULL) {
            if (vsnprintf(message, bytes, format, arguments) == length) {
                log->logger(message, log->context);
            }
            free(message);
        }
    }
    va_end(arguments);
}

static archive_status reject(archive *log, archive_status status, union archive_detail detail) {
    const size_t index = log->stats.accepted + log->stats.rejected;
    log->stats.rejected++;
    ARCHIVE_LOG(log, "Frame %zu rejected (%s)", index, archive_status_name(status));
    archive_last_error = (struct archive_error){ .status = status, .index = index, .detail = detail };
    return status;
}

// Archives have one writer each. Only the process-wide count crosses threads.
archive *archive_create(size_t capacity) {
    if (capacity > (SIZE_MAX - sizeof(archive)) / sizeof(struct event)) {
        goto unavailable;
    }
    archive *log = malloc(sizeof(*log) + capacity * sizeof(log->events[0]));
    if (!log) goto unavailable;

    *log = (archive){ .capacity = capacity };
    atomic_fetch_add_explicit(&live_count, 1, memory_order_relaxed);
    return log;

unavailable:
    archive_last_error = (struct archive_error){ .status = ARCHIVE_NO_MEMORY };
    return NULL;
}

void archive_destroy(archive *log) {
    if (!log) return;
    free(log);
    atomic_fetch_sub_explicit(&live_count, 1, memory_order_relaxed);
}

unsigned archive_live_count(void) {
    return atomic_load_explicit(&live_count, memory_order_relaxed);
}

struct archive_stats archive_statistics(const archive *log) {
    return log->stats;
}

void archive_set_logger(archive *log, archive_logger logger, void *context) {
    log->logger = logger;
    log->context = context;
}

static void record_peaks(const archive *log, struct archive_stats *stats) {
    // Preserve the high-water marks across instrument resets.
    for (size_t lane = 0; lane < ARCHIVE_LANES; ++lane) {
        uint16_t peak = log->receiver.peak[lane];
        if (peak > stats->peak[lane]) stats->peak[lane] = peak;
    }
}

archive_status archive_append(archive *log, const struct event *event) {
    struct archive_stats *stats = &log->stats;
    if (stats->accepted == log->capacity) {
        return reject(log, ARCHIVE_FULL, (union archive_detail){0});
    }
    if (!archive_matches(archive_everything, event->kind)) {
        return reject(log, ARCHIVE_BAD_KIND, (union archive_detail){ .kind = event->kind });
    }
    if (!receive(&log->receiver, event)) {
        union archive_detail detail = {
            .sequence = {
                .expected = log->receiver.sequence + 1u,
                .actual = event->sequence,
            },
        };
        return reject(log, ARCHIVE_BAD_SEQUENCE, detail);
    }

    if (stats->accepted == 0) stats->sequence.first = event->sequence;
    stats->sequence.last = event->sequence;
    if (event->kind == FAULT) stats->faults++;

    record_peaks(log, stats);
    log->events[stats->accepted++] = *event;
    return ARCHIVE_OK;
}

archive_status archive_read(archive *log, FILE *input) {
    _Alignas(uint32_t) archive_frame frame;
    for (;;) {
        size_t bytes = fread(frame, 1, sizeof(frame), input);
        if (bytes != sizeof(frame)) {
            if (!bytes && !ferror(input)) return ARCHIVE_OK;
            archive_status status = ferror(input) ? ARCHIVE_IO_ERROR : ARCHIVE_TRUNCATED;
            return reject(log, status, (union archive_detail){ .bytes_read = bytes });
        }

        struct event event;
        archive_status status = archive_decode(frame, &event);
        if (status != ARCHIVE_OK) {
            return reject(log, status, (union archive_detail){ .kind = frame[0] });
        }
        status = archive_append(log, &event);
        if (status != ARCHIVE_OK) return status;
    }
}

archive_status archive_write(const archive *log, FILE *output) {
    archive_frame frame;
    for (size_t index = 0; index < log->stats.accepted; ++index) {
        archive_encode(&log->events[index], frame);
        if (fwrite(frame, 1, sizeof(frame), output) != sizeof(frame)) {
            return ARCHIVE_IO_ERROR;
        }
    }
    return ARCHIVE_OK;
}

size_t archive_visit(
    const archive *log,
    archive_filter filter,
    archive_visitor *visit,
    void *context
) {
    size_t count = 0;
    const size_t end = log->stats.accepted;
    for (size_t index = 0; index < end; ++index) {
        const struct event *event = &log->events[index];
        if (!archive_matches(filter, event->kind)) continue;
        ++count;
        if (!visit(event, context)) break;
    }
    return count;
}

static bool collect(const struct event *event, void *context) {
    archive_batch *batch = context;
    batch->events[batch->count++] = *event;
    return true;
}

archive_batch *archive_select(const archive *log, archive_filter filter) {
    size_t count = 0;
    for (size_t index = 0; index < log->stats.accepted; ++index) {
        if (archive_matches(filter, log->events[index].kind)) ++count;
    }

    // The archive already holds at least count events plus its larger header.
    _Static_assert(sizeof(archive_batch) <= sizeof(archive), "Batch header must fit");
    archive_batch *batch = malloc(sizeof(*batch) + count * sizeof(batch->events[0]));
    if (batch) {
        batch->count = 0;
        archive_visit(log, filter, collect, batch);
    } else {
        archive_last_error = (struct archive_error){ .status = ARCHIVE_NO_MEMORY };
    }
    return batch;
}
