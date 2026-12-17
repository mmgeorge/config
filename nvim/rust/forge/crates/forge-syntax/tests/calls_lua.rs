use std::sync::Arc;

use forge_syntax::{
    source::{Representation, SourceVersion},
    syntax::{
        ParseRequest, SourceAnalysis, SyntaxLanguage,
        call_graph::{CallGraph, CallTarget},
    },
    workers::{AnalysisPool, PoolLimits, WorkPriority},
};

fn input(text: &str) -> (Arc<SourceAnalysis>, ParseRequest) {
    let syntax = SourceAnalysis::new(Arc::new(AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 2,
    })));
    let request = ParseRequest {
        source: SourceVersion::new(text.as_bytes().to_vec(), Representation::GitCanonical).unwrap(),
        language: SyntaxLanguage::Lua,
        priority: WorkPriority::Visible,
        deadline: None,
    };
    (syntax, request)
}

async fn graph(text: &str) -> Arc<CallGraph> {
    let (syntax, request) = input(text);
    syntax.call_graph(request).await.unwrap()
}

#[tokio::test]
async fn methods_own_callback_calls_and_resolve_siblings_through_self() {
    let text = r#"
local M = {}
function M:run(stream)
  stream:listen(function(item) self:send(item) end)
end
function M:send(item) print(tostring(item)) end
return M
"#;
    let graph = graph(text).await;
    assert_eq!(graph.callables.len(), 2);
    let run = &graph.callables[0];
    assert_eq!(run.identity, "M:run");
    assert_eq!(&text[run.definition.bytes.clone()], "run");
    assert_eq!(run.calls.len(), 2);
    assert_eq!(run.calls[0].expression, "stream:listen");
    assert_eq!(run.calls[1].target, CallTarget::Local(1));
    assert!(graph.callables[1].calls.is_empty());
    assert!(graph.exports.iter().any(|item| item.name == "send" && item.target == CallTarget::Local(1)));
}

#[tokio::test]
async fn module_aliases_and_lazy_requires_share_literal_import_evidence() {
    let (syntax, request) = input(r#"
local api = require("forge.status")
local open = api.open
local M = {}
M.run = function()
  open()
  require("forge.status").close()
end
return M
"#);
    let modules = syntax.call_modules(request.clone()).await.unwrap();
    assert!(modules.iter().any(|source| source == "forge.status"));
    let graph = syntax.call_graph(request).await.unwrap();
    let run = &graph.callables[0];
    assert_eq!(run.identity, "M.run");
    assert_eq!(run.calls.len(), 2);
    for (call, name) in run.calls.iter().zip(["open", "close"]) {
        assert_eq!(call.target, CallTarget::Import {
            source: "forge.status".into(), name: name.into(), member: None,
        });
    }
}

#[tokio::test]
async fn local_functions_shadow_builtins_and_callback_parameters_shadow_bindings() {
    let graph = graph(r#"
local function print() end
local function work()
  print()
  table.insert({}, 1)
  schedule(function(print) print() end)
end
return { start = work }
"#).await;
    let work = &graph.callables[1];
    assert_eq!(work.calls.len(), 3);
    assert_eq!(work.calls[0].target, CallTarget::Local(0));
    assert_eq!(work.calls[2].target, CallTarget::Ambiguous);
    assert_eq!(graph.exports[0].name, "start");
    assert_eq!(graph.exports[0].target, CallTarget::Local(1));
}
