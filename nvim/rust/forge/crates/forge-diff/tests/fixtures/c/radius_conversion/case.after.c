double dial_radius(double span, double inset) {
    double radius = span / 2.0 - inset;
    return radius < 0.0 ? 0.0 : radius;
}
