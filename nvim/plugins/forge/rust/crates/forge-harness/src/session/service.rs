//! Share completed services for the session's lifetime.

use {
  crate::error::{HarnessError, Result},
  std::{
    any::{Any, TypeId, type_name},
    collections::{HashMap, hash_map::Entry},
    sync::Arc,
  },
};

/// Own one completed instance of each registered service type.
#[derive(Default)]
pub(crate) struct ServiceRegistry {
  installed: HashMap<TypeId, Box<dyn Any + Send + Sync>>,
}

impl ServiceRegistry {
  /// Build and store a service only if its type is vacant. A failed construction
  /// leaves the slot vacant.
  pub(super) fn register<T: Send + Sync + 'static>(
    &mut self,
    make: impl FnOnce() -> Result<Arc<T>>,
  ) -> Result<Arc<T>> {
    let Entry::Vacant(slot) = self.installed.entry(TypeId::of::<T>()) else {
      return Err(HarnessError::Rejected(format!("Already installed {}", type_name::<T>())));
    };
    let instance = make()?;
    slot.insert(Box::new(Arc::clone(&instance)));
    Ok(instance)
  }

  /// Borrow a required service. A missing type is a session wiring error.
  pub(super) fn get<T: Send + Sync + 'static>(&self) -> &Arc<T> {
    self.installed.get(&TypeId::of::<T>())
      .and_then(|value| value.downcast_ref::<Arc<T>>())
      .unwrap_or_else(|| panic!("Missing session service {}", type_name::<T>()))
  }
}

#[cfg(test)]
mod tests;
