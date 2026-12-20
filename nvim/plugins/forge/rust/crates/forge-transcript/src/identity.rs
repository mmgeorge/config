use std::fmt;

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
/// Identifies one rendered occurrence within its owning presentation lifetime.
pub struct DisplayId(DisplayIdentity);

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
enum DisplayIdentity {
    Live(usize),
    Indexed(i64),
    History { event_id: i64, occurrence: usize },
}

impl serde::Serialize for DisplayId {
    fn serialize<Serializer: serde::Serializer>(
        &self,
        serializer: Serializer,
    ) -> Result<Serializer::Ok, Serializer::Error> {
        serializer.collect_str(self)
    }
}

impl DisplayId {
    /// Get a stable display identity for an indexed opening across history pages.
    pub fn indexed(event_id: i64) -> Self {
        Self(DisplayIdentity::Indexed(event_id))
    }

    /// Parse an exact tool node identifier emitted by the renderer.
    pub fn from_node(node: &str) -> Option<Self> {
        let source = node.strip_prefix("display:")?.strip_suffix(":tool")?;
        if let Some(event_id) = source.strip_prefix("indexed:") {
            return event_id.parse().ok().map(Self::indexed);
        }
        if let Some(scoped) = source.strip_prefix("history:") {
            let (event_id, occurrence) = scoped.split_once(':')?;
            return Some(Self(DisplayIdentity::History {
                event_id: event_id.parse().ok()?,
                occurrence: occurrence.parse().ok()?,
            }));
        }
        source
            .parse()
            .ok()
            .map(|id| Self(DisplayIdentity::Live(id)))
    }

    /// Identify an occurrence assigned by the current presentation.
    pub fn live(occurrence: usize) -> Self {
        Self(DisplayIdentity::Live(occurrence))
    }

    /// Identify a repeated display within one historical event.
    pub fn history(event_id: i64, occurrence: usize) -> Self {
        Self(DisplayIdentity::History {
            event_id,
            occurrence,
        })
    }
}

impl fmt::Display for DisplayId {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0 {
            DisplayIdentity::Live(id) => write!(formatter, "display:{id}"),
            DisplayIdentity::Indexed(id) => write!(formatter, "display:indexed:{id}"),
            DisplayIdentity::History {
                event_id,
                occurrence,
            } => {
                write!(formatter, "display:history:{event_id}:{occurrence}")
            }
        }
    }
}
