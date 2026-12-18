sealed interface Scan {
    data class Found(val page: Int) : Scan
    object Empty : Scan
}

fun status(scan: Scan) = when (scan) {
    is Scan.Found -> "Page ${scan.page}"
    Scan.Empty -> "No pages"
}
