#ifndef RECEIVER_H
#define RECEIVER_H

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

enum event_kind {
    SAMPLE,
    RESET,
    FAULT
};

struct event {
    uint32_t sequence;
    enum event_kind kind;
    union {
        struct {
            int16_t left, right;
        } sample;
        uint16_t fault_code;
    } data;
};

typedef void (*fault_handler)(uint16_t code, void *context);

struct receiver {
    uint32_t sequence;
    uint16_t peak[2];
    size_t received;
    bool active;
    fault_handler on_fault;
    void *context;
};

bool receive(struct receiver *state, const struct event *event);
size_t replay(struct receiver *state, const struct event *events, size_t count);

#endif
