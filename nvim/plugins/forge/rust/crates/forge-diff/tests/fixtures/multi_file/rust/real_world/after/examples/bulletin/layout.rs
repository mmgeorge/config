use super::message::Bulletin;

#[derive(Clone, Copy, Default)]
pub enum Format {
    #[default]
    Platform,
    Archive,
}

/// Reuse the desk heading and display options across a batch of notices.
#[derive(Default)]
pub struct Layout<'a> {
    heading: &'a str,
    format: Format,
    show_expiry: bool,
}

impl<'a> Layout<'a> {
    pub fn heading(&mut self, text: &'a str) -> &mut Self {
        self.heading = text;
        self
    }

    pub fn format(&mut self, format: Format) -> &mut Self {
        self.format = format;
        self
    }

    pub fn show_expiry(&mut self, enabled: bool) -> &mut Self {
        self.show_expiry = enabled;
        self
    }

    pub fn build(&self, notice: &Bulletin<'_>) -> String {
        let mut rows = Vec::new();
        if !self.heading.is_empty() {
            rows.push(self.heading.to_owned());
        }

        match self.format {
            Format::Platform => rows.push(notice.title().to_uppercase()),
            Format::Archive => {
                let stations: Vec<_> = notice.stations().map(|station| station.0).collect();
                rows.push(format!("{} [{}]", notice.title(), stations.join(", ")));
            }
        }

        rows.extend(notice.paragraphs().map(str::to_owned));
        if let (true, Some(end)) = (self.show_expiry, notice.expires_at()) {
            rows.push(format!("Valid until {end}"));
        }
        rows.join("\n")
    }
}
