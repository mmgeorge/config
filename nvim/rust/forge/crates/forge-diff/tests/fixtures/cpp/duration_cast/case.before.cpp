#include <chrono>
#include <string>

std::string elapsed(std::chrono::nanoseconds delta) {
    using namespace std::chrono;
    auto count = duration_cast<milliseconds>(delta).count();
    return std::to_string(count) + " ms";
}
