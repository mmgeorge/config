#include <stddef.h>

struct label { const char *text; size_t length; };

size_t leading_spaces(struct label label) {
    const char *text = label.text;
    size_t count = 0;
    while (count < label.length && text[count] == ' ')
        ++count;
    return count;
}
