#include <string_view>

enum class Image { Vector, VectorCompressed, Unknown };

Image identify(std::string_view tag) {
    if (tag.starts_with("svgz")) return Image::VectorCompressed;
    if (tag.starts_with("svg")) return Image::Vector;
    return Image::Unknown;
}
