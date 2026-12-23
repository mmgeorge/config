//! Connect stored check evidence to the live exchange summary and snapshot reader.
pub(super) use forge_history::check::{CheckOwner, record};
mod runtime;

#[cfg(test)]
mod tests;
