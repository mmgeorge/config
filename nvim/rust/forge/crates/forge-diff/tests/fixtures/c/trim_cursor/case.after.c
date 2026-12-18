#include <stddef.h>

struct label { const char *text; size_t length; };

size_t leading_spaces(struct label label) {
    const char *cursor = label.text;
    size_t count = 0;
    while (count < label.length && cursor[count] == ' ')
        ++count;
    return count;
}
