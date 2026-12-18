class Headings {
    String normalize(String text) {
        text = text.strip();
        text = text.replace("_", " ");
        return text.isEmpty() ? "Untitled" : text;
    }
}
