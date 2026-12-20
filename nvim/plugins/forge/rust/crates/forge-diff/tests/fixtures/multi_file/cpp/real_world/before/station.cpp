#include "station.hpp"

#include <ostream>

namespace hydro::stations {
namespace {

template<Measurement T>
void apply_offset(Observation<T>& sample, T offset) {
    if (offset.ticks() == 0) return;
    sample.value += offset;
    sample.quality |= corrected;
}

std::string station_name(StationId id) {
    return "Gauge " + std::to_string(id);
}

} // namespace

extern "C" unsigned hydro_packet_version() noexcept { return 2; }

Sample Packet::decode() const {
    if (reserved != 0) throw std::invalid_argument("Unsupported packet flags");
    switch (kind) {
    case Channel::depth:
        return Observation{sequence, Depth{payload.millimetres}, unsigned(quality)};
    case Channel::rainfall:
        return Observation{sequence, Rainfall{payload.tenths}, unsigned(quality)};
    case Channel::temperature:
        return Observation{sequence, Temperature{payload.hundredths}, unsigned(quality)};
    }
    throw std::invalid_argument("Unknown channel");
}

Labelled::Labelled(std::string name) : name_(std::move(name)) {
    if (name_.empty()) throw std::invalid_argument("A display name is required");
}

Station::Station(StationId id, std::string name, Sink& target)
    : Labelled(std::move(name)), id_(id), target_(target) {}

Station::Station(StationId id, Sink& target)
    : Station(id, station_name(id), target) {}

Station& Station::calibrate(Depth offset) & {
    calibration_.depth = offset;
    return *this;
}

Station& Station::calibrate(Temperature offset) & {
    calibration_.temperature = offset;
    return *this;
}

void Station::Calibration::operator()(Observation<Depth>& sample) const {
    apply_offset(sample, depth);
}

void Station::Calibration::operator()(Observation<Temperature>& sample) const {
    apply_offset(sample, temperature);
}

void Station::reject(std::string_view reason) {
    ++summary_.rejected;
    if (failure_) failure_(id_, reason);
}

void Station::accept(const Packet& packet) {
    if (summary_.last && packet.sequence <= *summary_.last) {
        reject("Out-of-order packet");
        return;
    }

    std::optional<Sample> decoded;
    try {
        decoded = packet.decode();
        std::visit(calibration_, *decoded);
    } catch (const std::invalid_argument& error) {
        return reject(error.what());
    } catch (const std::overflow_error& error) {
        return reject(error.what());
    }

    target_.get().accept(*this, *decoded);
    summary_.last = packet.sequence;
    ++summary_.accepted;
}

void Station::accept(std::span<const Packet> packets) {
    for (const auto& packet : packets) accept(packet);
    target_.get().flush();
}

void Recorder::accept(const Station& station, const Sample& sample) {
    entries_.push_back({station.id(), sample});
}

auto Recorder::operator[](std::size_t index) const -> const Entry& {
    return entries_.at(index);
}

TextReport::TextReport(std::string name, std::ostream& stream)
    : Labelled(std::move(name)), stream_(stream) {}

void TextReport::accept(const Station& station, const Sample& sample) {
    std::visit([this, &station]<Measurement T>(const Observation<T>& reading) {
        stream_ << station.name() << " · " << reading.sequence << " → "
                << static_cast<double>(reading.value) << ' ' << symbol<T::channel>;
        if (!reading.trusted()) stream_ << " (verify)";
        stream_ << '\n';
    }, sample);
}

void TextReport::flush() {
    stream_.flush();
}

std::unique_ptr<Sink> make_report(std::ostream& stream) {
    return std::make_unique<TextReport>("Field log", stream);
}

} // namespace hydro::stations
