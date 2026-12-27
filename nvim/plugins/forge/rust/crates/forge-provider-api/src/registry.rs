//! Resolve provider registrations and retain native instance ownership.

mod catalog;
mod lease;
mod source;

pub use {
  catalog::{CatalogError, ProviderCatalog, ProviderResolutionError},
  lease::{
    InstanceLossReporter, InstanceProcesses, ProviderLease, ProviderSession, RegisteredProvider,
    instances::{ProviderInstanceRegistry, SessionRuntimeKey},
  },
  source::{ProviderPurpose, ProviderSource},
};
