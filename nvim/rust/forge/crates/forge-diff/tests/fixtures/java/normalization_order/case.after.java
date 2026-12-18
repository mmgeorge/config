class Headings {
    String normalize(String text) {
        text = text.replace("_", " ");
        text = text.strip();
        return text.isEmpty() ? "Untitled" : text;
    }
}
