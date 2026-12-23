//! Resolve provider registrations and retain native instance ownership.

mod catalog;
mod lease;
mod source;

pub use catalog::{CatalogError, ProviderCatalog, ProviderResolutionError};
pub use lease::instances::{ProviderInstanceRegistry, SessionRuntimeKey};
pub use lease::{
    InstanceLossReporter, InstanceProcesses, ProviderLease, ProviderSession, RegisteredProvider,
};
pub use source::{ProviderPurpose, ProviderSource};
