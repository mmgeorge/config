fun cost(count: Int, cap: Int): Int {
    require(count >= 0)
    val gross = count * 12
    return minOf(gross, cap)
}
