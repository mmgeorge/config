struct Label {
    text: String,
}

impl Label {
    /// Read the visible text.
    fn title(&self) -> String {
        self.text.clone()
    }

    /// Count bytes before trimming.
    fn size(&self) -> usize {
        self.text.len()
    }
}
