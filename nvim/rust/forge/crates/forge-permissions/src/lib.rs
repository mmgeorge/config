//! Match reported operations against saved permission rules and resolved paths.

pub mod command;
mod command_adapter;
pub mod directory;
pub mod document;
pub mod matcher;

#[cfg(test)]
mod shell_tests;
