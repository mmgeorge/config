module;
#include <chrono>
#include <optional>
#include <span>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

module tide;
import :readings;

namespace tide {
    bool Policy::accepts(const Reading& reading) const {
        return reading.usable()
            && (include_estimates || reading.quality == Quality::measured);
    }

    Station::Station(std::string name, Policy policy)
        : name_(std::move(name)), policy_(policy) {
        if (name_.empty()) throw std::invalid_argument("missing station name");
    }

    void Station::observe(Reading reading) {
        if (!history_.empty() && history_.back().at >= reading.at) {
            throw std::invalid_argument("reading is out of order");
        }
        history_.push_back(reading);
    }

    void Station::observe_batch(std::span<const Reading> batch) {
        for (const auto& reading : batch) observe(reading);
    }

    bool Station::above_threshold(const Reading& reading) const {
        return policy_.accepts(reading) && reading.height >= policy_.threshold;
    }

    // A gap in coverage ends the current high-water interval.
    std::vector<Peak> Station::peaks() const {
        std::vector<Peak> result;
        std::optional<Minute> start;
        Minute last{};

        for (const auto& reading : history_) {
            if (!above_threshold(reading)) {
                start.reset();
                continue;
            }

            if (!start || reading.at - last > policy_.maximum_gap) {
                result.push_back({name_, reading, std::chrono::minutes::zero()});
                start = reading.at;
            }
            auto& peak = result.back();
            if (reading.height > peak.high.height) peak.high = reading;
            peak.sustained = reading.at - *start;
            last = reading.at;
        }
        return result;
    }

    std::optional<Phase> Station::direction() const {
        if (history_.size() < 2) return std::nullopt;

        const auto& previous = history_[history_.size() - 2];
        const auto& current = history_.back();
        if (!policy_.accepts(previous) || !policy_.accepts(current)) return std::nullopt;
        if (current.at - previous.at > policy_.maximum_gap) return std::nullopt;
        return trend(previous, current, 0.03);
    }

}
