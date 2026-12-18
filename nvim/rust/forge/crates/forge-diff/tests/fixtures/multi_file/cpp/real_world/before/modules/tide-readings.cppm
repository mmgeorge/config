module;
#include <chrono>
#include <string>

export module tide:readings;

export namespace tide {
    using Minute = std::chrono::sys_time<std::chrono::minutes>;

    enum class Quality { measured, estimated, offline };
    enum class Phase { falling, steady, rising };

    struct Reading {
        Minute at;
        double height;
        Quality quality = Quality::measured;

        [[nodiscard]] bool usable() const noexcept {
            return quality != Quality::offline;
        }
    };

    struct Peak {
        std::string station;
        Reading high;
        std::chrono::minutes sustained;
    };

    template<class T>
    concept Sample = requires(const T& value) {
        value.height;
        value.at;
        value.usable();
    };

    template<Sample T>
    constexpr Phase trend(const T& first, const T& last, double tolerance = 0.02) {
        const auto change = last.height - first.height;
        if (change > tolerance) return Phase::rising;
        if (change < -tolerance) return Phase::falling;
        return Phase::steady;
    }
}
