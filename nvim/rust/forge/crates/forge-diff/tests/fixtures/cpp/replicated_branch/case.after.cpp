#include <algorithm>

int brightness(int value) {
    return std::clamp(value, 0, 255);
}

float brightness(float value) {
    return value / 255.0f;
}
