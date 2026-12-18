#include "station.hpp"

#include <coroutine>
#include <exception>
#include <iostream>
#include <ranges>

namespace sites = hydro::stations;
using namespace hydro::literals;

namespace hydro::field {

/// Own the suspended scan. The frame keeps a copy of each matching reading.
class DepthScan {
public:
    struct promise_type;
    using Handle = std::coroutine_handle<promise_type>;

    struct promise_type {
        Observation<Depth> current{};
        std::exception_ptr failure;

        DepthScan get_return_object() {
            return DepthScan{Handle::from_promise(*this)};
        }

        std::suspend_always initial_suspend() noexcept { return {}; }
        std::suspend_always final_suspend() noexcept { return {}; }

        std::suspend_always yield_value(Observation<Depth> reading) noexcept {
            current = reading;
            return {};
        }

        void return_void() noexcept {}
        void unhandled_exception() noexcept { failure = std::current_exception(); }
    };

    DepthScan(const DepthScan&) = delete;
    DepthScan& operator=(const DepthScan&) = delete;
    DepthScan(DepthScan&& other) noexcept : frame_(std::exchange(other.frame_, {})) {}

    ~DepthScan() {
        if (frame_) frame_.destroy();
    }

    std::optional<Observation<Depth>> next() {
        if (!frame_ || frame_.done()) return std::nullopt;
        frame_.resume();
        auto& state = frame_.promise();
        if (state.failure) std::rethrow_exception(state.failure);
        if (frame_.done()) return std::nullopt;
        return state.current;
    }

private:
    explicit DepthScan(Handle frame) : frame_(frame) {}
    Handle frame_;
};

DepthScan depths(std::vector<sites::Recorder::Entry> entries, sites::StationId id) {
    for (const auto& [station, sample] : entries) {
        if (station != id) continue;
        if (const auto* reading = std::get_if<Observation<Depth>>(&sample)) {
            co_yield *reading;
        }
    }
}

void print_extremes(DepthScan scan, std::ostream& output) {
    History<Depth, 12> history;
    while (auto reading = scan.next()) history.push(*reading);

    if (const auto bounds = history.extent()) {
        const auto [low, high] = *bounds;
        output << "Depth range " << low << "–" << high << " mm\n";
    }
    output << history.rejected() << " flagged readings\n";
}

} // namespace hydro::field

int main() {
    using namespace hydro;
    using enum Channel;

    constexpr std::array packets{
        sites::Packet{depth, 10, {.millimetres = 1470}},
        sites::Packet{rainfall, 11, {.tenths = 13}},
        sites::Packet{temperature, 12, {.hundredths = 920}},
        sites::Packet{depth, 13, {.millimetres = 2012}, suspect},
        sites::Packet{depth, 14, {.millimetres = 1493}},
    };

    sites::Recorder recorder;
    sites::Station station{42, "Île Verte", recorder};
    station.calibrate(15_mm)
           .calibrate(Temperature{-10});
    station.on_failure([](sites::StationId id, std::string_view reason) {
        std::cerr << id << " · " << reason << '\n';
    });
    station.accept(packets);
    station.accept(packets.back());

    auto report = sites::make_report(std::cout);
    const auto trusted = [](const auto& entry) {
        return std::visit([](const auto& sample) { return sample.trusted(); }, entry.sample);
    };
    for (const auto& entry : recorder.entries() | std::views::filter(trusted)) {
        report->accept(station, entry.sample);
    }
    report->flush();

    History<Depth, 2> references;
    references.ingest(Observation{1u, 1450_mm}, Observation{2u, 1500_mm});
    references.visit([](std::size_t index, Depth reference) {
        std::cout << "Reference " << index << " = " << reference.ticks() << " mm\n";
    });

    if (auto summary = station.summary(); summary && recorder.size() == summary.accepted) {
        std::cout << "Packet v" << sites::hydro_packet_version() << " · first station "
                  << recorder[0].station << '\n';
        field::print_extremes(field::depths(std::move(recorder).entries(), station.id()), std::cout);
    }
}
