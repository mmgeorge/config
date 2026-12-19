struct Preview { func score() -> Int { 0 } }
struct Exam {
    func score(hits: Int, misses: Int) -> Int {
        let total = hits + misses
        guard total > 0 else { return 0 }
        let correct = hits * 100
        let points = correct / total
        return min(75, points)
    }
}
