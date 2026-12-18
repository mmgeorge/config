fun scanBadges(raw: List<String>): List<String> {
    return raw.asSequence()
        .map { it.trim() }
        .filter { it.isNotBlank() }
        .distinct()
        .toList()
}
