#include <array>

struct Tile {
    std::array<float, 4> samples;

    float* data() { return samples.data(); }
    const float* data() const noexcept { return samples.data(); }
};
