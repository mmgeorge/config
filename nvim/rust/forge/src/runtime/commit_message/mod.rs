mod context;
mod excerpt;
mod service;
mod settings;

pub(crate) use service::AdmittedGeneration;
pub use service::{Comparison, GenerationInput, GenerationRequest, GenerationService};
pub(crate) use settings::dispatch as settings;
