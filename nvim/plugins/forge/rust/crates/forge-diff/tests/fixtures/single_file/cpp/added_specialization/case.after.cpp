#include <cstdint>

template<class T> struct Quantizer;

template<> struct Quantizer<std::uint8_t> {
    static constexpr int midpoint = 128;
};

template<> struct Quantizer<std::int8_t> {
    static constexpr int midpoint = 0;
};
