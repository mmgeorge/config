fun cost(count: Int, cap: Int): Int {
    require(count >= 0)
    return minOf(count * 12, cap)
}
