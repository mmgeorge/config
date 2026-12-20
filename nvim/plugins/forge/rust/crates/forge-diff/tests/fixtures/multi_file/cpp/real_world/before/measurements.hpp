#pragma once

#include "window.hpp"

#include <compare>
#include <limits>
#include <stdexcept>
#include <string_view>
#include <type_traits>

namespace hydro {
inline namespace telemetry {

enum class Channel : unsigned char { depth, rainfall, temperature };
enum Quality : unsigned { measured = 1u, corrected = 2u, suspect = 4u };

template<Channel Kind>
struct Scale;

template<>
struct Scale<Channel::depth> {
    static constexpr std::string_view symbol = "m";
    static constexpr double divisor = 1000.0;
};

template<>
struct Scale<Channel::rainfall> {
    static constexpr std::string_view symbol = "mm";
    static constexpr double divisor = 10.0;
};

template<>
struct Scale<Channel::temperature> {
    static constexpr std::string_view symbol = "°C";
    static constexpr double divisor = 100.0;
};

template<Channel Kind>
inline constexpr std::string_view symbol = Scale<Kind>::symbol;

/// Instrument ticks stay integral until a report needs display units.
template<Channel Kind, std::signed_integral Rep = int>
class Quantity {
public:
    using rep = Rep;
    static constexpr Channel channel = Kind;

    constexpr Quantity() = default;
    explicit constexpr Quantity(Rep value) noexcept : ticks_(value) {}

    template<std::signed_integral Other>
    explicit(sizeof(Other) > sizeof(Rep))
    constexpr Quantity(Quantity<Kind, Other> other) {
        if (!std::in_range<Rep>(other.ticks())) {
            throw std::range_error("Reading exceeds instrument range");
        }
        ticks_ = static_cast<Rep>(other.ticks());
    }

    [[nodiscard]] constexpr Rep ticks() const noexcept { return ticks_; }

    explicit constexpr operator double() const noexcept {
        return static_cast<double>(ticks_) / Scale<Kind>::divisor;
    }

    constexpr Quantity& operator+=(Quantity offset) {
        const auto delta = offset.ticks_;
        if ((delta > 0 && ticks_ > std::numeric_limits<Rep>::max() - delta) ||
            (delta < 0 && ticks_ < std::numeric_limits<Rep>::min() - delta)) {
            throw std::overflow_error("Calibration moves reading outside range");
        }
        ticks_ += delta;
        return *this;
    }

    friend constexpr Quantity operator+(Quantity reading, Quantity offset) {
        return reading += offset;
    }

    friend constexpr auto operator<=>(Quantity, Quantity) = default;

private:
    Rep ticks_{};
};

using Depth = Quantity<Channel::depth>;
using Rainfall = Quantity<Channel::rainfall>;
using Temperature = Quantity<Channel::temperature>;

namespace literals {
consteval Depth operator""_mm(unsigned long long ticks) {
    if (ticks > std::numeric_limits<int>::max()) throw "Depth is too large";
    return Depth{static_cast<int>(ticks)};
}
} // namespace literals

template<class T>
concept Measurement = requires(const T& sample) {
    typename T::rep;
    { T::channel } -> std::convertible_to<Channel>;
    { sample.ticks() } noexcept -> std::same_as<typename T::rep>;
    { static_cast<double>(sample) } -> std::same_as<double>;
};

template<Measurement T>
struct Observation {
    unsigned sequence;
    T value;
    unsigned quality = measured;

    [[nodiscard]] constexpr bool trusted() const {
        return (quality & suspect) == 0;
    }
};

template<Measurement T>
Observation(unsigned, T) -> Observation<T>;

template<Measurement T>
Observation(unsigned, T, unsigned) -> Observation<T>;

template<class T>
struct WireTag;

template<Channel Kind, std::signed_integral Rep>
struct WireTag<Quantity<Kind, Rep>> {
    static constexpr auto channel = Kind;
    static constexpr auto width = sizeof(Rep);
};

template<Measurement T>
struct WireTag<Observation<T>> : WireTag<T> {
    static constexpr auto width = WireTag<T>::width + 2 * sizeof(unsigned);
};

template<Measurement T, std::size_t Count>
using TickWindow = Window<typename T::rep, Count>;

template<Measurement T, std::size_t Count>
class History {
public:
    using sample_type = Observation<T>;
    using bounds_type = Bounds<typename T::rep>;

    void push(const sample_type& sample) {
        if (!sample.trusted()) {
            ++rejected_;
            return;
        }
        samples_.push(sample.value.ticks());
    }

    template<class... Samples>
        requires (std::same_as<Samples, sample_type> && ...)
    void ingest(const Samples&... input) {
        (push(input), ...);
    }

    [[nodiscard]] std::optional<bounds_type> extent() const {
        return samples_.extent();
    }

    template<class Visitor>
        requires std::invocable<Visitor&, std::size_t, T>
    void visit(Visitor&& visitor) const {
        samples_.visit([&visitor](std::size_t index, auto ticks) {
            std::invoke(visitor, index, T{ticks});
        });
    }

    [[nodiscard]] std::size_t rejected() const { return rejected_; }

private:
    TickWindow<T, Count> samples_;
    std::size_t rejected_{};
};

static_assert(Measurement<Depth>);
static_assert(!std::is_convertible_v<Rainfall, Depth>);
static_assert(WireTag<Observation<Depth>>::channel == Channel::depth);

} // inline namespace telemetry
} // namespace hydro
