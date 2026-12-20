class Fractions {
    static double percent(int value) {
        return value / 100.0;
    }

    static double parsePercent(String value) {
        return percent(Integer.parseInt(value));
    }

    static double adjustment(String fee, int rebate) {
        return parsePercent(fee) - percent(rebate);
    }
}
