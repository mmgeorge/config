//! Install services during session opening and share them for the session lifetime.

use {
  super::output::SessionOutput,
  crate::error::{HarnessError, Result},
  std::{
    any::{Any, TypeId, type_name},
    collections::HashMap,
    convert::Infallible,
    marker::PhantomData,
    sync::Arc,
  },
};

/// Install a new or shared service after its dependencies are available.
pub(crate) trait Service: Send + Sync + Sized + 'static {
  type Event<'a>: ServiceEvent + Send;
  type Resources<'a>;

  fn install(
    context: &ServiceContext<'_, Self>,
    resources: Self::Resources<'_>,
  ) -> Result<Arc<Self>>;
}

/// Opt into a fresh instance per session with no dependencies or events.
pub(crate) trait DefaultService: Default + Send + Sync + 'static {}

impl<T: DefaultService> Service for T {
  type Event<'a> = Infallible;
  type Resources<'a> = ();

  fn install(_: &ServiceContext<'_, Self>, (): ()) -> Result<Arc<Self>> {
    Ok(Arc::default())
  }
}

/// Install an existing workspace service without changing its lifetime or identity.
macro_rules! shared_service {
  ($service:ty) => {
    impl $crate::session::service::Service for $service {
      type Event<'a> = std::convert::Infallible;
      type Resources<'a> = std::sync::Arc<Self>;

      fn install(
        _: &$crate::session::service::ServiceContext<'_, Self>,
        service: std::sync::Arc<Self>,
      ) -> $crate::error::Result<std::sync::Arc<Self>> {
        Ok(service)
      }
    }
  };
}
pub(crate) use shared_service;

/// Admit a typed change at the session output boundary.
pub(crate) trait ServiceEvent {
  fn publish(self, output: &SessionOutput) -> Result<()>;
}

impl ServiceEvent for Infallible {
  fn publish(self, _: &SessionOutput) -> Result<()> {
    match self {}
  }
}

/// Own the services installed before the session becomes visible.
pub(crate) struct ServiceRegistry {
  output: Arc<SessionOutput>,
  installed: HashMap<TypeId, Box<dyn Any + Send + Sync>>,
}

impl ServiceRegistry {
  pub(crate) fn new(output: Arc<SessionOutput>) -> Self {
    Self { output, installed: HashMap::new() }
  }

  /// Borrow a required service from the completed session registry.
  pub(crate) fn get<T: Service>(&self) -> &Arc<T> {
    self.lookup().unwrap_or_else(|| panic!("Missing session service {}", type_name::<T>()))
  }

  pub(crate) fn events<S: Service>(&self) -> EventEmitter<S> {
    EventEmitter::new(self.output.clone())
  }

  pub(crate) fn install<S: Service>(&mut self, resources: S::Resources<'_>) -> Result<Arc<S>> {
    let id = TypeId::of::<S>();
    if self.installed.contains_key(&id) {
      return Err(duplicate::<S>());
    }
    let context = ServiceContext { registry: self, service: PhantomData };
    let service = S::install(&context, resources)?;
    self.installed.insert(id, Box::new(service.clone()));
    Ok(service)
  }

  fn lookup<T: Service>(&self) -> Option<&Arc<T>> {
    self.installed.get(&TypeId::of::<T>())?.downcast_ref()
  }
}

/// Limit lookup to the lifetime of a single installation.
pub(crate) struct ServiceContext<'a, S> {
  registry: &'a ServiceRegistry,
  service: PhantomData<S>,
}

impl<S: Service> ServiceContext<'_, S> {
  pub(crate) fn get<T: Service>(&self) -> Result<Arc<T>> {
    self.registry.lookup::<T>().cloned().ok_or_else(|| HarnessError::Rejected(format!(
      "Cannot install {} before {}", type_name::<S>(), type_name::<T>()
    )))
  }

  pub(crate) fn events(&self) -> EventEmitter<S> {
    self.registry.events()
  }
}

/// Accept a service event without waiting for the transport or the session loop.
pub(crate) struct EventEmitter<S> {
  output: Arc<SessionOutput>,
  event: PhantomData<fn(S)>,
}

impl<S: Service> EventEmitter<S> {
  pub(super) fn new(output: Arc<SessionOutput>) -> Self {
    Self { output, event: PhantomData }
  }

  /// Accept an event for delivery. Success does not imply client receipt.
  pub(crate) fn emit(&self, event: S::Event<'_>) -> Result<()> {
    event.publish(&self.output)
  }
}

impl<S> Clone for EventEmitter<S> {
  fn clone(&self) -> Self {
    Self { output: self.output.clone(), event: PhantomData }
  }
}

fn duplicate<T>() -> HarnessError {
  HarnessError::Rejected(format!("Already installed {}", type_name::<T>()))
}

#[cfg(test)]
mod tests;
