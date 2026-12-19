fun send(batches: List<List<String>>, emit: (String) -> Unit) {
    batches.forEach batch@ { lines ->
        lines.forEach line@ { text ->
            if (text.isBlank()) return@line
            if (text.startsWith("#")) return@line
            emit(text)
        }
    }
}
