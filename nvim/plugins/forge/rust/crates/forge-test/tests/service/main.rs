#![recursion_limit = "256"]

mod approvals;
mod cancellation;
mod checks;
mod composer;
mod fixtures;
mod history;
mod input;
mod lifecycle;
mod lsp_rename;
mod mcp_settings;
mod permissions;
mod persistence;
mod plan_review;
mod routing;
mod runtime;
mod session_contracts;
mod settings;
mod startup;
mod tasks;
mod transcript;
mod workflows;

use forge_test::client::Client;
use forge_test::{
    descriptor, initialize, provider::MockProvider, service, service_with, settled, with_models,
};
