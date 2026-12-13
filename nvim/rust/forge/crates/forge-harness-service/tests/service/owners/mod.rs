//! Owner transitions observed through the service, native adapter and saved history.
use super::{Client, descriptor, service, settled};
use anyhow::{Context, Result};
use forge_harness::buffer::session::PresentationRequest;
use forge_test::provider::EventFixtureProvider;
use serde_json::{Value, json};
use std::time::Duration;

mod approval;
mod dispatch;
mod permission;
mod steering;
mod stop;
