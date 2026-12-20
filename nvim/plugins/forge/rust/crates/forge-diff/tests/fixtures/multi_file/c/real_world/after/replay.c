#include "archive.h"

#include <inttypes.h>
#include <stdlib.h>

typedef struct {
    FILE *stream;
    enum { DETAIL, TOTALS } mode;
    union {
        struct {
            unsigned count;
            archive_pair last;
        } samples;
        struct {
            unsigned count;
            uint16_t last;
        } faults;
    };
} report;

#define PRINT_REPORT(output, value) _Generic((value), \
    struct archive_stats: print_stats,                \
    struct archive_error: print_error                 \
)((output), (value))

static void print_stats(FILE *stream, struct archive_stats stats) {
    fprintf(stream, "%zu frames · %zu faults · %zu rejected\n",
            stats.accepted, stats.faults, stats.rejected);
    fprintf(stream, "Port %u ↔ Starboard %u\n",
            (unsigned)stats.peak[PORT], (unsigned)stats.peak[STARBOARD]);
}

static void print_error(FILE *stream, struct archive_error error) {
    fprintf(stream, "%s at frame %zu\n", archive_status_name(error.status), error.index);
    if (error.status == ARCHIVE_BAD_SEQUENCE) {
        fprintf(stream, "Expected %" PRIu32 ", got %" PRIu32 "\n",
                error.detail.sequence.expected, error.detail.sequence.actual);
    }
}

static bool collect_sample(const struct event *event, void *context) {
    report *output = context;
    output->samples.count++;
    output->samples.last[PORT] = event->data.sample.left;
    output->samples.last[STARBOARD] = event->data.sample.right;
    if (output->mode == DETAIL) {
        fprintf(output->stream, "#%" PRIu32 "  %d / %d\n", event->sequence,
                (int)output->samples.last[PORT], (int)output->samples.last[STARBOARD]);
    }
    return true;
}

static void note_fault(uint16_t code, void *context) {
    report *output = context;
    output->faults.count++;
    output->faults.last = code;
    if (output->mode == DETAIL) {
        fprintf(output->stream, "Fault 0x%04X\n", (unsigned)code);
    }
}

static void trace(const char *message, void *context) {
    FILE *stream = context;
    fprintf(stream, "Receiver · %s\n", message);
}

static _Noreturn void fail(const char *operation) {
    fprintf(stderr, "Could not %s\n", operation);
    exit(EXIT_FAILURE);
}

int main(void) {
    static const struct event stream[] = {
        { .kind = RESET, .sequence = 40 },
        { .kind = SAMPLE, .sequence = 41, .data.sample = { -37, 82 } },
        { .kind = FAULT, .sequence = 42, .data.fault_code = 0x03 },
        { .kind = SAMPLE, .sequence = 43, .data.sample = { 54, -71 } },
    };
    const size_t count = sizeof(stream) / sizeof(stream[0]);
    archive *original = archive_create(count);
    archive *restored = archive_create(count);
    if (!original || !restored) fail("reserve archive space");

    archive_set_logger(original, trace, stderr);
    for (size_t index = 0; index < count; ++index) {
        if (archive_append(original, &stream[index]) != ARCHIVE_OK) {
            PRINT_REPORT(stderr, archive_last_error);
            fail("record event");
        }
    }

    FILE *file = tmpfile();
    if (!file || archive_write(original, file) != ARCHIVE_OK) fail("write archive");
    if (fseek(file, 0, SEEK_SET) != 0) fail("rewind archive");
    if (archive_read(restored, file) != ARCHIVE_OK) {
        PRINT_REPORT(stderr, archive_last_error);
        fail("restore archive");
    }
    fclose(file);
    archive_destroy(original);

    report samples = { .stream = stdout, .mode = DETAIL, .samples = {0} };
    report faults = { .stream = stdout, .mode = DETAIL, .faults = {0} };
    archive_filter only_samples = { .include_samples = true };
    archive_visit(restored, only_samples, collect_sample, &samples);
    PRINT_REPORT(stdout, archive_statistics(restored));

    archive_batch *batch = archive_select(restored, archive_everything);
    if (!batch) fail("take replay snapshot");
    archive_destroy(restored);

    struct receiver receiver = { .on_fault = note_fault, .context = &faults };
    size_t delivered = replay(&receiver, batch->events, batch->count);
    printf("%zu events replayed · %u samples · %u faults\n",
           delivered, samples.samples.count, faults.faults.count);
    free(batch);
    return delivered == count && archive_live_count() == 0 ? EXIT_SUCCESS : EXIT_FAILURE;
}
