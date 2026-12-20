#pragma once

#include "measurements.hpp"

#include <cstdint>
#include <iosfwd>
#include <memory>
#include <string>
#include <variant>
#include <vector>

namespace hydro::stations {

using Sample = std::variant<Observation<Depth>, Observation<Rainfall>, Observation<Temperature>>;
using StationId = std::uint32_t;
typedef void (*FailureHandler)(StationId, std::string_view);

/// A packet has exactly one active payload selected by its channel.
struct Packet {
    union Payload {
        int millimetres;
        int tenths;
        int hundredths;
    };

    Channel kind;
    unsigned sequence;
    Payload payload;
    unsigned quality : 3 = measured;
    unsigned reserved : 5 = 0;

    [[nodiscard]] Sample decode() const;
};

class Station;

struct Sink {
    virtual ~Sink() = default;
    virtual void accept(const Station& station, const Sample& sample) = 0;
    virtual void flush() {}
};

class Labelled {
public:
    [[nodiscard]] std::string_view name() const noexcept { return name_; }

protected:
    explicit Labelled(std::string name);
    ~Labelled() = default;

private:
    std::string name_;
};

/// Connect a stream of instrument packets to a single reporting destination.
class Station final : public Labelled {
public:
    struct Summary {
        std::size_t accepted{};
        std::size_t rejected{};
        std::optional<unsigned> last;

        explicit operator bool() const noexcept { return accepted != 0; }
    };

    Station(StationId id, std::string name, Sink& target);
    Station(StationId id, Sink& target);
    Station(const Station&) = delete;
    Station& operator=(const Station&) = delete;
    Station(Station&&) = default;
    Station& operator=(Station&&) = default;
    ~Station() = default;

    [[nodiscard]] StationId id() const noexcept { return id_; }
    [[nodiscard]] Summary summary() const noexcept { return summary_; }

    void on_failure(FailureHandler handler) noexcept { failure_ = handler; }
    void accept(const Packet& packet);
    void accept(std::span<const Packet> packets);

    Station& calibrate(Depth offset) &;
    Station& calibrate(Temperature offset) &;
    Station& calibrate(Rainfall) & = delete;

private:
    class Calibration {
    public:
        Depth depth{};
        Temperature temperature{};

        void operator()(Observation<Depth>& sample) const;
        void operator()(Observation<Temperature>& sample) const;
        void operator()(Observation<Rainfall>&) const noexcept {}
    };

    void reject(std::string_view reason);

    StationId id_;
    std::reference_wrapper<Sink> target_;
    Calibration calibration_;
    Summary summary_;
    FailureHandler failure_{};
};

class Recorder final : public Sink {
public:
    struct Entry {
        StationId station;
        Sample sample;
    };

    void accept(const Station& station, const Sample& sample) override;
    [[nodiscard]] const Entry& operator[](std::size_t index) const;
    [[nodiscard]] std::size_t size() const noexcept { return entries_.size(); }

    const std::vector<Entry>& entries() const & noexcept { return entries_; }
    std::vector<Entry> entries() && noexcept { return std::move(entries_); }

private:
    std::vector<Entry> entries_;
};

class TextReport final : public Labelled, public Sink {
public:
    TextReport(std::string name, std::ostream& stream);
    void accept(const Station& station, const Sample& sample) override;
    void flush() override;

private:
    std::ostream& stream_;
};

/// Link external ingest code to the active packet decoder.
extern "C" unsigned hydro_packet_version() noexcept;
std::unique_ptr<Sink> make_report(std::ostream& stream);

} // namespace hydro::stations
