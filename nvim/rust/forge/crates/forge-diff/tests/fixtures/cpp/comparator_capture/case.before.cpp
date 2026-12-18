#include <functional>

std::function<bool(int)> larger_than(int limit) {
    return [&limit](int value) {
        return value > limit;
    };
}
