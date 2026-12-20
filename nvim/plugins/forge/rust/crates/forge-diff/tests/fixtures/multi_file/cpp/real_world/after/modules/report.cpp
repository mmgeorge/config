#include <array>
#include <chrono>
#include <iostream>

import tide;

int main() {
    using namespace std::chrono_literals;
    using tide::Reading;
    const tide::Minute start{std::chrono::sys_days{2026y / std::chrono::May / 12}};
    const std::array observations{
        Reading{start, 1.7},
        Reading{start + 5min, 1.9},
        Reading{start + 10min, 2.2},
        Reading{start + 15min, 2.1},
        Reading{start + 20min, 1.95, tide::Quality::estimated},
        Reading{start + 25min, 1.6},
    };

    tide::Station bay{"Baie d’Été · jetée nord", {.threshold = 1.8, .include_estimates = true}};
    bay.observe_batch(observations);
    for (const auto& [station, high, sustained] : bay.peaks()) {
        std::cout << station << ": " << high.height << " m for "
                  << sustained.count() << " min\n";
    }
}
