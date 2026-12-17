use forge_call_analysis::{CallAnalyzer, Comparison, Sources};
use forge_call_rust::RustAnalyzer;

/// A guard's Deref implementation connects the two local methods. The
/// dependency itself must never appear in the review graph.
#[test]
fn locked_dependency_resolves_guard_calls_without_external_nodes() {
    let mut comparison = Comparison::default();
    comparison.changed.insert("app/src/lib.rs".into());
    comparison.after = Sources::from([
        ("Cargo.lock".into(), include_str!("../../../Cargo.lock").into()),
        ("Cargo.toml".into(), "[workspace.dependencies]\nrt = { package = 'tokio', version = '1' }".into()),
        ("app/Cargo.toml".into(), "[package]\nname='forge-git-status'\n[dependencies]\nrt = { workspace = true, features = ['sync'] }".into()),
        ("app/src/lib.rs".into(), "use rt::sync::{Mutex as AsyncMutex, OnceCell};
            struct Graph;
            impl Graph { fn roots(&self) {} }
            struct State { graph: AsyncMutex<Graph> }
            impl State { async fn expand(&self) {
                let graph = self.graph.lock().await;
                graph.roots();
            } }".into()),
    ]);
    comparison.before = comparison.after.clone();
    comparison.before.remove("Cargo.lock");
    let source = comparison.after["app/src/lib.rs"].replace("roots(&self) {}", "roots(&self) { return; }");
    comparison.before.insert("app/src/lib.rs".into(), source.into());
    let result = RustAnalyzer.analyze(&comparison).unwrap();
    assert_eq!(result.definitions.len(), 2);
    assert_eq!(result.calls.len(), 1);
    assert!(result.calls[0].before.is_none());
    assert!(result.calls[0].after.is_some());
    assert_eq!(result.definitions[result.calls[0].caller].name, "State::expand");
    assert_eq!(result.definitions[result.calls[0].target].name, "Graph::roots");
}

#[test]
fn library_deref_resolves_through_a_shared_receiver() {
    let source = "use std::sync::Arc;
        struct Service;
        impl Service { fn save(&self) {} }
        fn run(handle: Arc<Service>) { handle.save() }";
    let mut comparison = Comparison::default();
    comparison.changed.insert("src/lib.rs".into());
    comparison.after.insert("Cargo.toml".into(), "[package]\nname='app'".into());
    comparison.after.insert("src/lib.rs".into(), source.into());
    let analysis = RustAnalyzer.analyze(&comparison).unwrap();
    assert_eq!(analysis.calls.len(), 1);
    let target = &analysis.definitions[analysis.calls[0].target];
    assert_eq!(target.after.as_ref().unwrap().offset, source.find("save").unwrap());
}

/// Follow a workspace dependency through a field and an inferred return value.
#[test]
fn local_dependency_uses_the_manifest_alias() {
    let sources = Sources::from([
        ("Cargo.toml".into(), "[workspace.dependencies]\napi = { path = 'core', package = 'local-core' }".into()),
        ("core/Cargo.toml".into(), "[package]\nname='local-core'".into()),
        ("core/src/lib.rs".into(), "pub struct Service; impl Service { pub fn save(&self) {} }".into()),
        ("app/Cargo.toml".into(), "[package]\nname='app'\n[dependencies]\napi.workspace=true".into()),
        ("app/src/main.rs".into(), "mod owner; fn main() { owner::load().service.save() }".into()),
        ("app/src/owner.rs".into(), "pub struct Host { pub service: api::Service } pub fn load() -> Host { loop {} }".into()),
    ]);
    let mut comparison = Comparison::default();
    comparison.changed.extend(["core/src/lib.rs".into(), "app/src/main.rs".into()]);
    comparison.after = sources;
    let analysis = RustAnalyzer.analyze(&comparison).unwrap();
    assert_eq!(analysis.calls.len(), 1);
    let call = &analysis.calls[0];
    let caller = analysis.definitions[call.caller].after.as_ref().unwrap();
    let target = analysis.definitions[call.target].after.as_ref().unwrap();
    assert_eq!(caller.path, "app/src/main.rs");
    assert_eq!(target.path, "core/src/lib.rs");
    assert_eq!(target.offset, comparison.after["core/src/lib.rs"].find("save").unwrap());
}
