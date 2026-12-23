#![recursion_limit = "256"]

mod cancellation;
mod checks;
mod composer;
mod coordination;
mod history;
mod input;
mod lifecycle;
mod mcp_settings;
mod owners;
mod persistence;
mod plan_review;
mod projection;
mod routing;
mod runtime;
mod session_contracts;
mod settings;
mod startup;
mod tasks;
mod workflows;

use forge_test::client::Client;
use forge_test::{
    descriptor, initialize, provider::MockProvider, service, service_with, settled, with_models,
};
