fun quote(rate: Int, extras: List<Int>): Int {
    val charges = extras.sumOf { rate -> rate * 2 }
    return rate + charges
}
