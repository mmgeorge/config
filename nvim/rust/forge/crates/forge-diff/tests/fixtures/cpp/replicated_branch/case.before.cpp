#include <algorithm>

int brightness(int value) {
    return std::clamp(value, 0, 255);
}

float brightness(float value) {
    value = std::clamp(value, 0.0f, 255.0f);
    return value / 255.0f;
}
