#define DOUBLE(value) ((value) + (value))

int frame_width(int stroke, int inner) {
    return inner + DOUBLE(stroke & 0xff);
}

int border_width(int padding) {
    return DOUBLE(padding);
}
