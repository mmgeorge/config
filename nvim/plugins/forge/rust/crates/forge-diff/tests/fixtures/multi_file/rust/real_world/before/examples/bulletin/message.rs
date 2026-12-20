use std::collections::BTreeSet;
use std::fmt;

use nightline::{Minute, Station};

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum Audience {
    #[default]
    Crew,
    Passengers,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum BuildError {
    EmptyTitle,
    EmptyBody,
    NoStations,
    InvalidWindow { start: Minute, end: Minute },
}

impl fmt::Display for BuildError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::EmptyTitle => f.write_str("missing bulletin title"),
            Self::EmptyBody => f.write_str("missing passenger instructions"),
            Self::NoStations => f.write_str("select at least one station"),
            Self::InvalidWindow { start, end } => write!(f, "invalid interval {start}–{end}"),
        }
    }
}

impl std::error::Error for BuildError {}

#[derive(Debug)]
pub struct Bulletin<'a> {
    title: &'a str,
    paragraphs: Vec<&'a str>,
    audience: Audience,
    stations: BTreeSet<Station>,
    start: Minute,
    end: Option<Minute>,
}

impl<'a> Bulletin<'a> {
    pub fn builder(title: &'a str) -> Builder<'a> {
        Builder {
            draft: Self {
                title: title.trim(),
                paragraphs: Vec::new(),
                stations: BTreeSet::new(),
                audience: Audience::default(),
                start: Minute::MIDNIGHT,
                end: None,
            },
        }
    }

    pub fn title(&self) -> &str {
        self.title
    }

    pub fn paragraphs(&self) -> impl ExactSizeIterator<Item = &str> {
        self.paragraphs.iter().copied()
    }

    pub fn stations(&self) -> impl Iterator<Item = Station> + '_ {
        self.stations.iter().copied()
    }

    pub fn expires_at(&self) -> Option<Minute> {
        self.end
    }
}

/// Collect the complete draft before checking rules that depend on several fields.
#[must_use = "finish the bulletin with build()"]
pub struct Builder<'a> {
    draft: Bulletin<'a>,
}

impl<'a> Builder<'a> {
    pub fn starts_at(mut self, minute: Minute) -> Self {
        self.draft.start = minute;
        self
    }

    pub fn expires_at(mut self, minute: Minute) -> Self {
        self.draft.end = Some(minute);
        self
    }

    pub fn audience(mut self, audience: Audience) -> Self {
        self.draft.audience = audience;
        self
    }

    pub fn stations(mut self, stations: impl IntoIterator<Item = Station>) -> Self {
        self.draft.stations.extend(stations);
        self
    }

    pub fn paragraph(mut self, text: &'a str) -> Self {
        let text = text.trim();
        if !text.is_empty() {
            self.draft.paragraphs.push(text);
        }
        self
    }

    pub fn build(self) -> Result<Bulletin<'a>, BuildError> {
        let draft = self.draft;
        if draft.title.is_empty() {
            return Err(BuildError::EmptyTitle);
        }
        if draft.paragraphs.is_empty() {
            return Err(BuildError::EmptyBody);
        }
        if draft.audience == Audience::Passengers && draft.stations.is_empty() {
            return Err(BuildError::NoStations);
        }
        if let Some(end) = draft.end {
            if end <= draft.start {
                return Err(BuildError::InvalidWindow { start: draft.start, end });
            }
        }
        Ok(draft)
    }
}
