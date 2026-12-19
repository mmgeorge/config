record Code(String key, String label) {
    Code {
        if (key.isBlank()) throw new IllegalArgumentException("Missing key");
        if (label.isBlank()) label = key;
    }
}
