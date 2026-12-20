fun send(batches: List<List<String>>, emit: (String) -> Unit) {
    batches.forEach batch@ { lines ->
        lines.forEach line@ { text ->
            if (text.isBlank()) return@batch
            if (text.startsWith("#")) return@line
            emit(text)
        }
    }
}
