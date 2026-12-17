use std::sync::Arc;

use forge_syntax::{
    source::{Representation, SourceVersion},
    syntax::{
        ParseRequest, SourceAnalysis, SyntaxError, SyntaxLanguage,
        call_graph::{CallGraph, CallKind, CallTarget, Callable},
    },
    workers::{AnalysisPool, PoolLimits, WorkPriority},
};

fn analysis() -> Arc<SourceAnalysis> {
    SourceAnalysis::new(Arc::new(AnalysisPool::new(PoolLimits {
        workers: 2,
        jobs: 4,
    })))
}

fn request(text: &str, language: SyntaxLanguage) -> ParseRequest {
    ParseRequest {
        source: SourceVersion::new(text.as_bytes().to_vec(), Representation::GitCanonical).unwrap(),
        language,
        priority: WorkPriority::Visible,
        deadline: None,
    }
}

fn callable<'a>(graph: &'a CallGraph, identity: &str) -> &'a Callable {
    graph
        .callables
        .iter()
        .find(|callable| callable.identity == identity)
        .unwrap()
}

#[tokio::test]
async fn discovery_and_call_extraction_share_the_resident_rendering_root() {
    let syntax = analysis();
    let request = request(
        "import { open as read } from './input.js'\nexport { make as build } from './factory'\nexport const View = () => <div>{read()}</div>",
        SyntaxLanguage::Tsx,
    );
    let modules = syntax.call_modules(request.clone()).await.unwrap();
    assert_eq!(&*modules, &["./input.js", "./factory"]);
    assert_eq!(syntax.usage().call_graphs, 0);
    let (graph, same, rendered) = tokio::join!(
        syntax.call_graph(request.clone()),
        syntax.call_graph(request.clone()),
        syntax.analyze(request),
    );
    rendered.unwrap();
    let graph = graph.unwrap();
    assert!(Arc::ptr_eq(&graph, &same.unwrap()));
    assert_eq!(syntax.usage().root_trees, 1);
    assert_eq!(syntax.usage().call_graphs, 1);
    assert_eq!(syntax.usage().highlights, 1);
    let view = callable(&graph, "View");
    assert_eq!(view.calls.len(), 1);
    assert_eq!(
        view.calls[0].target,
        CallTarget::Import {
            source: "./input.js".into(),
            name: "open".into(),
            member: None,
        }
    );
    assert!(graph.exports.iter().any(|export| export.name == "build"
        && matches!(&export.target, CallTarget::Import { source, name, .. }
            if source == "./factory" && name == "make")));
}

#[tokio::test]
async fn nested_owners_and_shadowed_bindings_keep_their_own_sites() {
    let text = r#"import * as api from "./api"
import { load } from "./network"
export function outer() {
  // load()
  const value = api.read
  const title = "load()"
  inner()
  function inner(load: () => void) { load() }
  { const load = value; load() }
  load()
  watch(() => api.read())
}"#;
    let graph = analysis()
        .call_graph(request(text, SyntaxLanguage::Typescript))
        .await
        .unwrap();
    let outer = callable(&graph, "outer");
    assert_eq!(outer.calls.len(), 5);
    let CallTarget::Local(inner) = outer.calls[0].target else {
        panic!("hoisted function was not resolved");
    };
    assert_eq!(graph.callables[inner].identity, "outer.inner");
    assert_eq!(graph.callables[inner].calls[0].target, CallTarget::Ambiguous);
    assert_eq!(outer.calls[1].target, CallTarget::Ambiguous);
    assert!(matches!(outer.calls[2].target, CallTarget::Import { .. }));
    assert_eq!(outer.calls[3].expression, "watch");
    let read = &outer.calls[4];
    assert_eq!(&text[read.span.bytes.clone()], "api.read()");
    assert_eq!(
        read.target,
        CallTarget::Import {
            source: "./api".into(),
            name: "read".into(),
            member: None,
        }
    );
}

#[tokio::test]
async fn constructors_and_receiver_members_target_exact_definition_tokens() {
    let text = r#"export class Service {
  constructor() { this.start() }
  static start() { return new Service() }
  start() { watch(() => this.refresh()); this.proxy.refresh() }
  refresh() {}
}
export function run() { Service.start() }"#;
    let graph = analysis()
        .call_graph(request(text, SyntaxLanguage::Typescript))
        .await
        .unwrap();
    let target = |site: &CallTarget| {
        let CallTarget::Local(id) = site else {
            panic!("expected a local definition")
        };
        &graph.callables[*id]
    };
    let factory = target(&callable(&graph, "run").calls[0].target);
    assert_eq!(factory.identity, "Service.static start");
    assert_eq!(factory.calls[0].kind, CallKind::Construct);
    let constructor = target(&factory.calls[0].target);
    let token = &constructor.definition;
    assert_eq!(&text[token.bytes.clone()], "constructor");
    assert_eq!((token.line, token.column), (2, 2));
    let start = target(&constructor.calls[0].target);
    assert_eq!(start.identity, "Service.start");
    assert_eq!(target(&start.calls[1].target).identity, "Service.refresh");
    assert_eq!(start.calls[2].target, CallTarget::Ambiguous);
}

#[tokio::test]
async fn callbacks_and_property_arrows_keep_the_named_owner_and_lexical_scope() {
    let text = r#"function price() {}
const charges = { fee: () => unused() }
export const settle = (items: number[]) => {
  items.map(price => price())
  items.map(item => [item].filter(() => price())).sort().filter(Boolean)
  return { fee: () => finish() }
}"#;
    let graph = analysis()
        .call_graph(request(text, SyntaxLanguage::Typescript))
        .await
        .unwrap();
    assert_eq!(graph.callables.len(), 2);
    let calls = &callable(&graph, "settle").calls;
    assert_eq!(calls.len(), 3, "{calls:?}");
    assert_eq!(calls[0].target, CallTarget::Ambiguous);
    assert_eq!(calls[1].target, CallTarget::Local(0));
    assert_eq!(calls[2].expression, "finish");
}

#[tokio::test]
async fn javascript_omits_known_builtins_and_keeps_shadowed_and_unknown_methods() {
    let text = r#"import { lookup as load } from './store.js'
class Store {
  save = (service, Error) => {
    const rows = []
    const ids = new Map()
    ids.set(1, rows.push(load()))
    Number.isSafeInteger(ids.get(1))
    service.map(function () { new Error() })
  }
}"#;
    let syntax = analysis();
    let request = request(text, SyntaxLanguage::Javascript);
    assert_eq!(&*syntax.call_modules(request.clone()).await.unwrap(), &["./store.js"]);
    let graph = syntax.call_graph(request).await.unwrap();
    let calls = &callable(&graph, "Store.save").calls;
    assert_eq!(calls.len(), 3, "{calls:?}");
    assert!(matches!(&calls[0].target, CallTarget::Import { name, .. } if name == "lookup"));
    assert_eq!(calls[1].expression, "service.map");
    assert_eq!(calls[2].expression, "Error");
}

#[tokio::test]
async fn incomplete_or_unsupported_sources_cannot_look_like_empty_call_graphs() {
    let syntax = analysis();
    let unsupported = request("def main(): pass", SyntaxLanguage::Python);
    assert!(matches!(
        syntax.call_graph(unsupported).await,
        Err(SyntaxError::Language(_))
    ));
    let broken = request("function run() {", SyntaxLanguage::Typescript);
    assert!(matches!(
        syntax.call_graph(broken).await,
        Err(SyntaxError::Query(_))
    ));
    assert_eq!(syntax.usage().call_graphs, 0);
}
