use std::collections::HashMap;
use std::sync::Arc;

use forge_call_analysis::{CallAnalyzer, Change, Comparison, Location, Sources};
use forge_call_lua::LuaAnalyzer;
use forge_syntax::{
    source::{Representation, SourceVersion},
    syntax::{ParseRequest, SourceAnalysis, SyntaxLanguage, call_graph::CallGraph},
    workers::{AnalysisPool, PoolLimits, WorkPriority},
};

async fn graphs(sources: &Sources) -> HashMap<String, Arc<CallGraph>> {
    let syntax = SourceAnalysis::new(Arc::new(AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 2,
    })));
    let mut graphs = HashMap::new();
    for (path, text) in sources {
        let request = ParseRequest {
            source: SourceVersion::new(text.as_bytes().to_vec(), Representation::GitCanonical)
                .unwrap(),
            language: SyntaxLanguage::Lua,
            priority: WorkPriority::Visible,
            deadline: None,
        };
        graphs.insert(path.clone(), syntax.call_graph(request).await.unwrap());
    }
    graphs
}

#[tokio::test(flavor = "current_thread")]
async fn moved_modules_resolve_independently_at_utf8_byte_offsets() {
    let caller = "-- café\nlocal api = require('app.io')\nfunction run() api.save() end";
    let target = "local M = {}\nfunction M.save() end\nreturn M";
    let entry = "plugin/lua/main.lua";
    let old = "plugin/lua/app/io.lua";
    let new = "plugin/lua/app/io/init.lua";
    let mut comparison = Comparison::default();
    comparison.before.insert(entry.into(), caller.into());
    comparison.before.insert(old.into(), target.into());
    comparison
        .after
        .insert(entry.into(), format!("\n{caller}").into());
    comparison
        .after
        .insert(new.into(), target.replace("() end", "() return true end").into());
    comparison.renames.insert(old.into(), new.into());
    comparison.changed.extend([entry, old, new].map(String::from));
    let analyzer = LuaAnalyzer {
        before: graphs(&comparison.before).await,
        after: graphs(&comparison.after).await,
    };
    let result = analyzer.analyze(&comparison).unwrap();
    let [call] = result.calls.as_slice() else {
        panic!("expected a paired edge to the modified function")
    };
    let run = &result.definitions[call.caller];
    let save = &result.definitions[call.target];
    assert_eq!(run.change, Change::Unchanged);
    assert_eq!(run.before_position, Some((3, 9)));
    assert_eq!(run.after_position, Some((4, 9)));
    assert_eq!(run.before.as_ref().unwrap().offset, caller.find("run").unwrap());
    let site = caller.find("api.save").unwrap();
    assert_eq!((call.before, call.after), (Some(site), Some(site + 1)));
    assert_eq!(save.name, "save");
    assert_eq!(save.change, Change::Modified);
    let offset = target.find("save").unwrap();
    assert_eq!(save.before, Some(Location { path: old.into(), offset }));
    assert_eq!(save.after, Some(Location { path: new.into(), offset }));
}

#[tokio::test(flavor = "current_thread")]
async fn removed_definition_keeps_only_calls_leading_to_the_removal() {
    let path = "main.lua";
    let before = "function old() end\nfunction keep() end\nfunction run() keep() old() end";
    let after = "function keep() end\nfunction run() keep() end";
    let mut comparison = Comparison::default();
    comparison.changed.insert(path.into());
    comparison.before.insert(path.into(), before.into());
    comparison.after.insert(path.into(), after.into());
    let analyzer = LuaAnalyzer {
        before: graphs(&comparison.before).await,
        after: graphs(&comparison.after).await,
    };
    let result = analyzer.analyze(&comparison).unwrap();
    let [call] = result.calls.as_slice() else {
        panic!("expected only the call to old()")
    };
    assert_eq!(result.definitions[call.caller].name, "run");
    assert_eq!(result.definitions[call.target].change, Change::Removed);
    assert_eq!(call.before, before.rfind("old()"));
    assert_eq!(call.after, None);
}

#[tokio::test(flavor = "current_thread")]
async fn cyclic_exports_and_shadowed_modules_leave_only_the_local_call() {
    let caller = "local function work() end\nfunction run() work() require('a').save() require('b').save() end";
    let mut comparison = Comparison::default();
    for (path, source) in [
        ("plugin/lua/main.lua", caller),
        ("a.lua", "return { save = require('a').save }"),
        ("b.lua", "local function save() end\nreturn { save = save }"),
    ] {
        comparison.changed.insert(path.into());
        comparison.after.insert(path.into(), source.into());
    }
    comparison
        .after
        .insert("plugin/lua/b.lua".into(), "return {}".into());
    let analyzer = LuaAnalyzer {
        before: HashMap::new(),
        after: graphs(&comparison.after).await,
    };
    let result = analyzer.analyze(&comparison).unwrap();
    let [call] = result.calls.as_slice() else {
        panic!("expected only work()")
    };
    let work = &result.definitions[call.target];
    assert_eq!(work.change, Change::Added);
    assert_eq!(work.after.as_ref().unwrap().offset, caller.find("work").unwrap());
}
