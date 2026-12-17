use std::sync::Arc;

use forge_syntax::{
    source::{Representation, SourceVersion},
    syntax::{ParseRequest, SourceAnalysis, SyntaxLanguage, call_graph::CallTarget},
    workers::{AnalysisPool, PoolLimits, WorkPriority},
};

fn analysis() -> Arc<SourceAnalysis> {
    SourceAnalysis::new(Arc::new(AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 4,
    })))
}

fn request(text: &str) -> ParseRequest {
    ParseRequest {
        source: SourceVersion::new(text.as_bytes().to_vec(), Representation::GitCanonical).unwrap(),
        language: SyntaxLanguage::Rust,
        priority: WorkPriority::Visible,
        deadline: None,
    }
}

#[tokio::test]
async fn closures_belong_to_the_method_and_test_owners_are_excluded() {
    let text = r#"
impl<T> Store<T> {
    fn save(&self) {
        register(|| self.write());
        register(|| Self::flush());
    }
    fn write(&self) {}
    fn flush() {}
}
fn register<F>(f: F) {}
#[test]
fn ignored() { register(|| ()) }
#[cfg(test)]
mod tests { fn helper() { run() } }
"#;
    let graph = analysis().call_graph(request(text)).await.unwrap();
    assert_eq!(graph.callables.len(), 4);
    let save = &graph.callables[0];
    assert_eq!(save.identity, "Store::save");
    assert_eq!(save.calls.len(), 4);
    for (site, expected) in save.calls.iter().zip(["register", "write", "register", "flush"]) {
        let CallTarget::Local(index) = site.target else { panic!("{site:?}") };
        let definition = &graph.callables[index].definition;
        assert_eq!(&text[definition.bytes.clone()], expected);
    }
}

#[tokio::test]
async fn grouped_aliases_and_typed_receivers_preserve_module_evidence() {
    let syntax = analysis();
    let request = request(
        r#"
use crate::io::{save as store, Writer};
pub use super::build as prepare;
fn start(writer: &Writer) {
    store();
    writer.flush();
    prepare();
    self::helpers::send();
}
"#,
    );
    let modules = syntax.call_modules(request.clone()).await.unwrap();
    assert!(modules.iter().any(|path| path == "crate::io"));
    assert!(modules.iter().any(|path| path == "super"));
    let graph = syntax.call_graph(request).await.unwrap();
    let calls = &graph.callables[0].calls;
    let expected = [
        ("crate::io", "save", None),
        ("crate::io", "Writer", Some("flush")),
        ("super", "build", None),
        ("self::helpers", "send", None),
    ];
    assert_eq!(calls.len(), expected.len());
    for (site, (source, name, member)) in calls.iter().zip(expected) {
        assert_eq!(
            site.target,
            CallTarget::Import {
                source: source.into(),
                name: name.into(),
                member: member.map(str::to_owned),
            }
        );
    }
    assert!(graph.exports.iter().any(|item| item.name == "prepare"));
}

#[tokio::test]
async fn local_shadowing_and_unknown_receivers_do_not_create_false_jumps() {
    let graph = analysis()
        .call_graph(request(
            r#"
fn save() {}
fn start() {
    save();
    let save = || {};
    save();
    get().save();
    std::mem::drop(Vec::new());
    log!("save()");
}
"#,
        ))
        .await
        .unwrap();
    let calls = &graph.callables[1].calls;
    assert_eq!(calls.len(), 4);
    assert_eq!(calls[0].target, CallTarget::Local(0));
    assert_eq!(calls[1].target, CallTarget::Ambiguous);
    assert_eq!(calls[2].target, CallTarget::Ambiguous);
    assert_eq!(calls[2].expression, "get().save");
    assert_eq!(calls[3].target, CallTarget::Unknown);
}
