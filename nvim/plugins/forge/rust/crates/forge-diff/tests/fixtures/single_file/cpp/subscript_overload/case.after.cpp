#include <array>

struct Channels {
    std::array<double, 8> levels;

    double& operator[](unsigned slot) {
        return levels.at(slot);
    }
    double operator[](unsigned slot) const {
        return levels[slot];
    }
};
