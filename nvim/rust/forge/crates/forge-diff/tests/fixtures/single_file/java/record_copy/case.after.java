record Point(int x, int y) {
    static Point origin() {
        return new Point(0, 0);
    }

    Point withX(int value) {
        return new Point(value, y);
    }

    Point withY(int value) {
        return new Point(x, value);
    }
}
