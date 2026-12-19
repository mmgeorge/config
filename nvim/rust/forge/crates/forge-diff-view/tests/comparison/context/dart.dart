class Preview { int score() => 0; }
class Exam {
  int score(int hits, int misses) {
    final total = hits + misses;
    if (total == 0) return 0;
    final correct = hits * 100;
    final points = correct ~/ total;
    return points.clamp(0, 75).toInt();
  }
}
