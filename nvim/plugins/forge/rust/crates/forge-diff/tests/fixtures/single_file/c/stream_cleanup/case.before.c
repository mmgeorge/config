#include <stdio.h>

int write_footer(FILE *out, int records) {
    if (fprintf(out, "count=%d\n", records) < 0)
        return -1;
    int result = fflush(out);
    fclose(out);
    return result;
}
