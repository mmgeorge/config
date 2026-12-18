use std::fmt;
use std::io;

use nightline::Station;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Route {
    Station(Station),
    Archive,
}

impl fmt::Display for Route {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Station(station) => write!(f, "Platform board · {station}"),
            Self::Archive => f.write_str("Operations log"),
        }
    }
}

pub struct Dispatch {
    route: Route,
    body: String,
    priority: u8,
}

impl Dispatch {
    pub fn builder() -> Builder {
        Builder { route: Missing, body: Missing, priority: 1 }
    }

    pub fn route(&self) -> Route {
        self.route
    }

    pub fn body(&self) -> &str {
        &self.body
    }
}

pub struct Missing;

#[must_use = "set the route and body, then seal the delivery"]
pub struct Builder<R = Missing, B = Missing> {
    route: R,
    body: B,
    priority: u8,
}

impl<R, B> Builder<R, B> {
    pub fn priority(mut self, priority: u8) -> Self {
        self.priority = priority;
        self
    }
}

impl<B> Builder<Missing, B> {
    pub fn route(self, route: Route) -> Builder<Route, B> {
        Builder { route, body: self.body, priority: self.priority }
    }
}

impl<R> Builder<R, Missing> {
    pub fn body(self, body: impl Into<String>) -> Builder<R, String> {
        Builder {
            route: self.route,
            body: body.into(),
            priority: self.priority,
        }
    }
}

impl Builder<Route, String> {
    /// Seal the delivery once the route and message are present.
    pub fn seal(self) -> Dispatch {
        let Self { route, body, priority } = self;
        Dispatch { route, body, priority }
    }
}

#[derive(Default)]
pub struct MemoryQueue(Vec<Dispatch>);

impl MemoryQueue {
    pub fn submit(&mut self, item: Dispatch) -> io::Result<()> {
        if item.body.trim().is_empty() {
            return Err(io::Error::new(io::ErrorKind::InvalidInput, "empty message"));
        }
        let index = self.0.partition_point(|other| other.priority >= item.priority);
        self.0.insert(index, item);
        Ok(())
    }

    pub fn pending(&self) -> &[Dispatch] {
        &self.0
    }
}
