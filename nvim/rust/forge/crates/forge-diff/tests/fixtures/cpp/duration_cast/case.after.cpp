#include <chrono>
#include <string>

std::string elapsed(std::chrono::nanoseconds delta) {
    using namespace std::chrono;
    auto count = duration_cast<microseconds>(delta).count();
    return std::to_string(count) + " µs";
}
