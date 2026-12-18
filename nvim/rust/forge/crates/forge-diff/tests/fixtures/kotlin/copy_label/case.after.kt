data class Card(val title: String, val size: Int)

fun previews(original: Card): List<Card> {
    return listOf(
        original.copy(size = 80),
        original.copy(size = 120),
        original.copy(size = 240),
    )
}
