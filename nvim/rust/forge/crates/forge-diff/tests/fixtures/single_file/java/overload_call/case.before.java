class Fractions {
    static double percent(int value) {
        return value / 100.0;
    }

    static double percent(String value) {
        return percent(Integer.parseInt(value));
    }

    static double adjustment(String fee, int rebate) {
        return percent(fee) - percent(rebate);
    }
}
