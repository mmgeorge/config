fun readLength(row: Map<String, String>): Int {
    val length = row["length"]?.toIntOrNull()
    val unit = row["unit"] ?: "mm"
    return if (unit == "cm") (length ?: 0) * 10 else length ?: 0
}
