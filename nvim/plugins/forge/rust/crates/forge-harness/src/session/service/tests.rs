use {
  super::{Service, ServiceContext, ServiceRegistry},
  crate::{
    error::{HarnessError, Result},
    session::output::SessionOutput,
  },
  std::{
    convert::Infallible,
    sync::{
      Arc,
      atomic::{AtomicUsize, Ordering},
    },
  },
};

#[derive(Debug)]
struct SeedStock;

impl Service for SeedStock {
  type Event<'a> = Infallible;
  type Resources<'a> = &'a AtomicUsize;

  fn install(_: &ServiceContext<'_, Self>, installations: &AtomicUsize) -> Result<Arc<Self>> {
    installations.fetch_add(1, Ordering::Relaxed);
    Ok(Arc::new(Self))
  }
}

struct GrowingTray;

super::shared_service!(GrowingTray);

#[derive(Debug)]
struct Nursery {
  stock: Arc<SeedStock>,
}

impl Service for Nursery {
  type Event<'a> = Infallible;
  type Resources<'a> = ();

  fn install(context: &ServiceContext<'_, Self>, (): ()) -> Result<Arc<Self>> {
    let stock = context.get::<SeedStock>()?;
    let _tray = context.get::<GrowingTray>()?;
    Ok(Arc::new(Self { stock }))
  }
}

// Session requests always use the fixed production order. Only the private
// installation boundary can exercise a missing dependency and retry.
#[test]
fn missing_dependency_names_both_types_and_allows_retry() -> Result<()> {
  let mut registry = registry("terrace")?;
  let failure = registry.install::<Nursery>(()).expect_err("missing stock");
  assert!(matches!(
    failure,
    HarnessError::Rejected(message)
      if message.contains("Nursery") && message.contains("SeedStock")
  ));

  let stock = registry.install::<SeedStock>(&AtomicUsize::new(0))?;
  registry.install::<GrowingTray>(Arc::new(GrowingTray))?;
  let nursery = registry.install::<Nursery>(())?;
  assert!(Arc::ptr_eq(&nursery.stock, &stock));
  Ok(())
}

// The runtime exposes no way to install a second service. A duplicate must
// fail before its installer can perform side effects or replace the first.
#[test]
fn duplicate_install_does_not_run_or_replace_installed_service() -> Result<()> {
  let mut registry = registry("orchard")?;
  let installations = AtomicUsize::new(0);
  let stock = registry.install::<SeedStock>(&installations)?;
  assert!(registry.install::<SeedStock>(&installations).is_err());
  assert_eq!(installations.load(Ordering::Relaxed), 1);

  registry.install::<GrowingTray>(Arc::new(GrowingTray))?;
  let nursery = registry.install::<Nursery>(())?;
  assert!(Arc::ptr_eq(&nursery.stock, &stock));
  Ok(())
}

// Sessions share workspace services while retaining their own local state.
#[test]
fn only_shared_services_keep_the_same_identity_across_sessions() -> Result<()> {
  let mut terrace = registry("terrace")?;
  let mut orchard = registry("orchard")?;
  let installations = AtomicUsize::new(0);
  let terrace_stock = terrace.install::<SeedStock>(&installations)?;
  let orchard_stock = orchard.install::<SeedStock>(&installations)?;
  let tray = Arc::new(GrowingTray);
  terrace.install::<GrowingTray>(tray.clone())?;
  orchard.install::<GrowingTray>(tray.clone())?;

  let terrace_nursery = terrace.install::<Nursery>(())?;
  let orchard_nursery = orchard.install::<Nursery>(())?;
  assert!(Arc::ptr_eq(terrace.get::<GrowingTray>(), &tray));
  assert!(Arc::ptr_eq(orchard.get::<GrowingTray>(), &tray));
  assert!(!Arc::ptr_eq(&terrace_stock, &orchard_stock));
  assert!(Arc::ptr_eq(&terrace_nursery.stock, &terrace_stock));
  assert!(Arc::ptr_eq(&orchard_nursery.stock, &orchard_stock));
  Ok(())
}

// Opening never exposes a partially installed session. Inject a failure after
// dependency lookup to check that discarding the registry releases ownership.
#[test]
fn failed_installation_releases_dependencies_when_registry_drops() -> Result<()> {
  let witness;
  {
    let mut registry = registry("rooftop")?;
    witness = Arc::downgrade(&registry.install::<SeedStock>(&AtomicUsize::new(0))?);
    let failure = registry.install::<Nursery>(()).expect_err("missing tray");
    assert!(matches!(
      failure,
      HarnessError::Rejected(message) if message.contains("GrowingTray")
    ));
    registry.install::<GrowingTray>(Arc::new(GrowingTray))?;
    let nursery = registry.install::<Nursery>(())?;
    assert!(Arc::ptr_eq(&nursery.stock, &witness.upgrade().expect("installed stock")));
  }
  assert!(witness.upgrade().is_none());
  Ok(())
}

fn registry(session_id: &str) -> Result<ServiceRegistry> {
  Ok(ServiceRegistry::new(Arc::new(SessionOutput::new(session_id)?)))
}
