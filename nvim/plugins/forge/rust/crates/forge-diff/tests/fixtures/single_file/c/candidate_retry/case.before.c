#include <stdio.h>

int next_segment(FILE *input) {
    int marker = fgetc(input);
    if (marker != ':') return EOF;
    fgetc(input);
    fgetc(input);
    return fgetc(input);
}
