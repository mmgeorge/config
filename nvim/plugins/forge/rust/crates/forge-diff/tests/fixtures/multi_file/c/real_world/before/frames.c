#include "archive.h"

#include <limits.h>

_Static_assert(CHAR_BIT == 8, "Archive frames require eight-bit bytes");
_Static_assert(sizeof(archive_frame) == 1 + 4 + 2 * 2, "Unexpected frame layout");

enum frame_offset {
    KIND_BYTE = 0,
    SEQUENCE_BYTE = 1,
    PAYLOAD_BYTE = 5,
    RIGHT_BYTE = 7,
};

static uint16_t read_word(const uint8_t bytes[static 2]) {
    return (uint16_t)((uint16_t)bytes[0] | ((uint16_t)bytes[1] << 8));
}

static uint32_t read_sequence(const uint8_t bytes[static 4]) {
    uint32_t low = read_word(bytes);
    uint32_t high = read_word(bytes + 2);
    return low | (high << 16);
}

static void write_word(uint8_t bytes[static 2], uint16_t value) {
    bytes[0] = (uint8_t)value;
    bytes[1] = (uint8_t)(value >> 8);
}

static void write_sequence(uint8_t bytes[static 4], uint32_t value) {
    write_word(bytes, (uint16_t)value);
    write_word(bytes + 2, (uint16_t)(value >> 16));
}

// Decode negative values without converting an out-of-range unsigned word directly.
static int16_t signed_sample(const uint8_t bytes[static 2]) {
    uint16_t value = read_word(bytes);
    int32_t sample = value <= INT16_MAX ? (int32_t)value : (int32_t)value - 65536;
    return (int16_t)sample;
}

static void decode_sample(const uint8_t *payload, struct event *event) {
    event->data.sample.left = signed_sample(payload);
    event->data.sample.right = signed_sample(payload + 2);
}

static void decode_reset(const uint8_t *payload, struct event *event) {
    (void)payload;
    event->data.fault_code = 0;
}

static void decode_fault(const uint8_t *payload, struct event *event) {
    event->data.fault_code = read_word(payload);
}

typedef void (*payload_decoder)(const uint8_t *, struct event *);

static payload_decoder decoder_for(unsigned kind) {
    static const payload_decoder decoders[] = {
        [SAMPLE] = decode_sample,
        [RESET] = decode_reset,
        [FAULT] = decode_fault,
    };
    return kind < sizeof(decoders) / sizeof(decoders[0]) ? decoders[kind] : NULL;
}

archive_status archive_decode(
    const uint8_t input[restrict static ARCHIVE_FRAME_BYTES],
    struct event *restrict event
) {
    const unsigned kind = input[KIND_BYTE];
    payload_decoder decode = decoder_for(kind);
    if (!decode) return ARCHIVE_BAD_KIND;

    *event = (struct event){
        .kind = (enum event_kind)kind,
        .sequence = read_sequence(input + SEQUENCE_BYTE),
    };
    decode(input + PAYLOAD_BYTE, event);
    return ARCHIVE_OK;
}

void archive_encode(
    const struct event *restrict event,
    uint8_t output[restrict static ARCHIVE_FRAME_BYTES]
) {
    output[KIND_BYTE] = (uint8_t)event->kind;
    write_sequence(output + SEQUENCE_BYTE, event->sequence);
    switch (event->kind) {
    case SAMPLE:
        write_word(output + PAYLOAD_BYTE, (uint16_t)event->data.sample.left);
        write_word(output + RIGHT_BYTE, (uint16_t)event->data.sample.right);
        break;
    case FAULT:
        write_word(output + PAYLOAD_BYTE, event->data.fault_code);
        write_word(output + RIGHT_BYTE, 0);
        break;
    case RESET:
        write_sequence(output + PAYLOAD_BYTE, 0);
        break;
    }
}
