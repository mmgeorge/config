double dial_radius(double span, double inset) {
    double half = span / 2.0;
    double radius = half - inset;
    return radius < 0.0 ? 0.0 : radius;
}
