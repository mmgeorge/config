struct Label {
    text: String,
}

impl Label {
    /// Read the visible text.
    fn title(&self) -> &str {
        &self.text
    }

    /// Count bytes before trimming.
    fn size(&self) -> usize {
        self.text.len()
    }
}
