class Preview { public int Score() => 0; }
class Exam
{
    public int Score(int hits, int misses)
    {
        int total = hits + misses;
        if (total == 0) return 0;
        int points = hits * 100 / total;
        return System.Math.Min(75, points);
    }
}
