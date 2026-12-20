#pragma once

#include <algorithm>
#include <array>
#include <concepts>
#include <cstddef>
#include <functional>
#include <optional>
#include <span>
#include <utility>

namespace hydro {

template<class T>
concept Reading = std::integral<T> || std::floating_point<T>;

template<Reading T>
struct Bounds {
    T low;
    T high;

    constexpr bool contains(T value) const {
        return low <= value && value <= high;
    }

    friend constexpr bool operator==(Bounds, Bounds) = default;
};

template<Reading T, std::size_t Capacity>
    requires (Capacity > 0)
class Window {
public:
    using value_type = T;
    static constexpr auto capacity = Capacity;

    void push(T value) {
        data_[next_] = value;
        next_ = (next_ + 1) % capacity;
        size_ = std::min(capacity, size_ + 1);
    }

    template<class Predicate>
    void ingest(std::span<const T> input, Predicate accept) {
        for (auto value : input) {
            if (std::invoke(accept, value)) {
                push(value);
            }
        }
    }

    [[nodiscard]] std::optional<Bounds<T>> extent() const {
        if (size_ == 0) {
            return std::nullopt;
        }
        const auto [low, high] = std::minmax_element(
            data_.begin(), data_.begin() + size_
        );
        return Bounds<T>{*low, *high};
    }

    template<class Visitor>
    void visit(Visitor&& visitor) const {
        auto start = size_ == capacity ? next_ : 0;
        for (std::size_t offset = 0; offset < size_; ++offset) {
            std::invoke(visitor,
                        offset,
                        data_[(start + offset) % capacity]);
        }
    }

private:
    std::array<T, Capacity> data_{};
    std::size_t next_ = 0;
    std::size_t size_ = 0;
};

inline auto recent_depth(std::span<const double> input, Bounds<double> limits) {
    Window<double, 12> depths;
    depths.ingest(input, [limits](double value) { return limits.contains(value); });
    return depths.extent();
}

} // namespace hydro
