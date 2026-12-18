#include <cstdint>

template<class T> struct Quantizer;

template<> struct Quantizer<std::int8_t> {
    static constexpr int midpoint = 0;
};
