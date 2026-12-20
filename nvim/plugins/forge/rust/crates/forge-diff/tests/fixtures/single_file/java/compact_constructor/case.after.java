record Code(String key, String label) {
    Code {
        if (key.isBlank()) throw new IllegalArgumentException("Missing key");
        key = key.strip();
        if (label.isBlank()) label = key;
    }
}
