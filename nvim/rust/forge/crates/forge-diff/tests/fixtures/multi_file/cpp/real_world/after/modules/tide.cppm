module;
#include <chrono>
#include <optional>
#include <span>
#include <string>
#include <vector>

export module tide;
export import :readings;

export namespace tide {
    struct Policy {
        double threshold = 1.8;
        std::chrono::minutes maximum_gap{15};
        bool include_estimates = false;

        [[nodiscard]] bool accepts(const Reading& reading) const;
    };

    class Station {
    public:
        explicit Station(std::string name, Policy policy = {});

        void observe(Reading reading);
        void observe_batch(std::span<const Reading> batch);

        [[nodiscard]] std::optional<Phase> direction() const;
        [[nodiscard]] std::vector<Peak> peaks() const;

    private:
        [[nodiscard]] bool above_threshold(const Reading& reading) const;
        std::string name_;
        Policy policy_;
        std::vector<Reading> history_;
    };
}
