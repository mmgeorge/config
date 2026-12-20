#include <cstdint>

template<class Sample> struct Levels {
    static constexpr int silence = 0;
};

template<> struct Levels<std::uint8_t> {
    static constexpr int silence = 128;
};

template<> struct Levels<std::uint16_t> {
    static constexpr int silence = 32768;
};
