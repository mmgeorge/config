//! Connect stored check evidence to the live exchange summary and snapshot reader.
pub(super) use forge_harness_storage::check::{CheckOwner, record};
mod runtime;

#[cfg(test)]
mod tests;
