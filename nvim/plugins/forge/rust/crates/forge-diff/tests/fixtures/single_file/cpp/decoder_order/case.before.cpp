#include <string_view>

enum class Image { Vector, VectorCompressed, Unknown };

Image identify(std::string_view tag) {
    if (tag.starts_with("svg")) return Image::Vector;
    if (tag.starts_with("svgz")) return Image::VectorCompressed;
    return Image::Unknown;
}
