class Sample { int score() { return 0; } }
class Exam {
    int score(int hits, int misses) {
        int total = hits + misses;
        if (total == 0) return 0;
        double ratio = (double) hits / total;
        int points = (int) Math.round(100 * ratio);
        return Math.min(75, points);
    }
}
