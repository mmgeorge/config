data class Tour(val guide: String?, val host: String)

fun badge(tour: Tour): String {
    val host = tour.host.trim()
    val guide = tour.guide?.trim() ?: host
    return "$guide ($host)"
}
