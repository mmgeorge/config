fun readLength(row: Map<String, String>): Int {
    val width = row["length"]?.toIntOrNull()
    val unit = row["unit"] ?: "mm"
    return if (unit == "cm") (width ?: 0) * 10 else width ?: 0
}
