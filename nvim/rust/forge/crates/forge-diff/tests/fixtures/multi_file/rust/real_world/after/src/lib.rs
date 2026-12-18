//! Timetables and passenger connections for the Nightline network.
//!
//! A service day begins at midnight. A departure at 25:10 belongs to
//! yesterday's timetable and appears on the board as 01:10 +1.

pub mod board;
pub mod connections;
pub mod feed;
pub mod network;
pub mod policy;
pub mod service;
pub mod time;
pub mod wire;

pub use network::{Network, Station};
pub use service::{Call, Service, ServiceId};
pub use time::{Minute, Span};
