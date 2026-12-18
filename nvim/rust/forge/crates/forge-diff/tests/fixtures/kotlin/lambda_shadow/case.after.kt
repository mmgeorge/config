fun quote(baseRate: Int, extras: List<Int>): Int {
    val charges = extras.sumOf { rate -> rate * 2 }
    return baseRate + charges
}
