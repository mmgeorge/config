use std::collections::BTreeMap;
use std::fmt;
use std::ops::Index;

use crate::Span;

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub struct Station(pub &'static str);

impl fmt::Display for Station {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.0)
    }
}

#[derive(Clone, Copy, Debug)]
pub struct Stop {
    pub station: Station,
    pub name: &'static str,
    pub transfer: Span,
    pub step_free: bool,
    pub aliases: &'static [&'static str],
}

impl Stop {
    /// Match station codes without folding the case of local names.
    fn matches(&self, name: &str) -> bool {
        self.station.0.eq_ignore_ascii_case(name)
            || self.name == name
            || self.aliases.contains(&name)
    }
}

#[derive(Debug)]
pub struct Network {
    stops: BTreeMap<Station, Stop>,
}

impl Network {
    pub fn regional() -> Self {
        let stops = REGIONAL.iter().map(|stop| (stop.station, *stop)).collect();
        Self { stops }
    }

    pub fn resolve(&self, name: &str) -> Option<Station> {
        let name = name.trim();
        self.stops.values().find_map(|stop| {
            stop.matches(name).then_some(stop.station)
        })
    }

    pub fn accessible(&self) -> impl DoubleEndedIterator<Item = &Stop> {
        self.stops.values().filter(|stop| stop.step_free)
    }
}

impl Index<Station> for Network {
    type Output = Stop;

    fn index(&self, station: Station) -> &Self::Output {
        &self.stops[&station]
    }
}

macro_rules! stations {
    ($($code:ident => ($name:literal, $minutes:literal, $access:literal, [$($alias:literal),*])),+ $(,)?) => {
        $(pub const $code: Station = Station(stringify!($code));)+

        pub static REGIONAL: &[Stop] = &[
            $(Stop {
                station: $code,
                name: $name,
                transfer: Span($minutes),
                step_free: $access,
                aliases: &[$($alias),*],
            }),+
        ];
    };
}

stations! {
    BAY => ("Baie d’Été", 4, true, ["Bay", "Baie"]),
    CTR => ("Central", 8, true, ["Centre", "中央", "中央駅"]),
    GLN => ("Glen Road", 3, false, ["Glen"]),
    HBR => ("Hafenstraße", 6, true, ["Harbour", "Hafen"]),
    ISL => ("Île du Nord", 5, false, ["Island", "Île"]),
    MKT => ("Mercado", 4, true, ["Market"]),
    PRT => ("Porto", 7, true, ["Port"]),
    WST => ("West End", 4, true, []),
}
