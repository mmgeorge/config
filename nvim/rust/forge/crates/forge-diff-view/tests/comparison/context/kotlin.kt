class Preview {
    fun score() = 0
}
class Exam {
    fun score(hits: Int, misses: Int): Int {
        val total = hits + misses
        if (total == 0) return 0
        val correct = hits * 100
        val points = correct / total
        return points.coerceAtMost(75)
    }
}
