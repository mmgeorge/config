static const uint Occupied = 1u << 0;
static const uint Surveyed = 1u << 1;
static const uint Selected = 1u << 2u;

bool IsVisible(uint flags) {
    return (flags & (Occupied | Selected)) != 0;
}
