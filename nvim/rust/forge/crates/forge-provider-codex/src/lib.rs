//! Codex app-server transport and session lifecycle.

mod native_error;
mod registration;
pub use registration::REGISTRATION;

mod attachments;
mod connection;
mod descendants;
mod operations;
mod provider;
pub use provider::local_app_server;
mod requests;
mod resources;
mod rpc;
mod tool_policy;
mod turn_context;

use connection::{CodexConnection, CodexConnectionError, ReceivedMessage};
mod decode;
mod runtime;
mod security;

mod normalization;
mod retry;

mod approval;

mod catalog;

mod protocol;

mod tool_semantics;
