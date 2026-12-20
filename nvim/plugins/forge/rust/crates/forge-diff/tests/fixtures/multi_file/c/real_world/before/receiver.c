#include "receiver.h"

static uint16_t magnitude(int16_t sample) {
    int32_t value = sample;
    return (uint16_t)(value < 0 ? -value : value);
}

static void observe(uint16_t *peak, int16_t sample) {
    uint16_t value = magnitude(sample);
    if (value > *peak) {
        *peak = value;
    }
}

bool receive(struct receiver *state, const struct event *event) {
    if (event->kind != RESET && state->active && event->sequence != state->sequence + 1u) {
        return false;
    }

    switch (event->kind) {
    case RESET:
        *state = (struct receiver){
            .on_fault = state->on_fault,
            .context = state->context,
        };
        break;
    case SAMPLE:
        observe(&state->peak[0], event->data.sample.left);
        observe(&state->peak[1], event->data.sample.right);
        state->received++;
        break;
    case FAULT:
        if (state->on_fault != NULL) {
            state->on_fault(event->data.fault_code, state->context);
        }
        break;
    default:
        return false;
    }

    state->active = true;
    state->sequence = event->sequence;
    return true;
}

size_t replay(struct receiver *state, const struct event *events, size_t count) {
    size_t accepted = 0;
    for (size_t index = 0; index < count; ++index) {
        if (receive(state, &events[index])) {
            ++accepted;
        }
    }
    return accepted;
}
