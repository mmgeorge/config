use std::{fs, path::Path, sync::Arc};

use forge_buffer::identity::DocumentId;
use forge_diff::engine::DiffEngine;
use forge_diff_view::source_filter::SourceFilters;
use forge_git::{
    RepositoryPath, revision::comparison::ComparisonRequest, store::RepositoryStore,
    test_support::{head_commit, stage, stage_and_commit}, writer::GitWriteService,
};
use forge_git_status::{
    StatusService, StatusSnapshot,
    call_diff::{CallPage, Change},
    protocol::CountTarget,
};
use forge_syntax::syntax::SourceAnalysis;

use super::{fixture, input};

async fn open(
    service: &StatusService,
    root: &Path,
    id: &str,
    path: Option<&str>,
) -> StatusSnapshot {
    service
        .open_comparison(
            DocumentId(id.into()),
            root.to_owned(),
            ComparisonRequest {
                reference: head_commit(root).to_string(),
                worktree: true,
                head: None,
                path: path.map(|name| RepositoryPath::new(name.as_bytes().to_vec()).unwrap()),
            },
            Default::default(),
        )
        .await
        .unwrap()
}

async fn page(service: &StatusService, view: &StatusSnapshot, parent: Option<&str>) -> CallPage {
    service
        .call_diff(&view.document, view.revision, parent.map(str::to_owned), 0)
        .await
        .unwrap()
}

#[tokio::test]
async fn rust_entry_points_hide_nested_constructors_and_unchanged_calls() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    fs::write(root.join("graph.rs"), "fn stable() {}\n").unwrap();
    stage_and_commit(root, &["graph.rs"], "before");
    fs::write(root.join("graph.rs"), r#"
pub struct Graph {}
impl Graph {
    pub fn new() -> Self { stable(); Self {} }
    pub fn roots(&self) { self.paired_path().to_owned(); self.paired_path(); }
    fn paired_path(&self) -> &str { "path" }
}
fn stable() {}
"#).unwrap();
    fs::write(root.join("lib.rs"), r#"
mod graph;
use graph::Graph;
struct Comparison;
impl Comparison {
    fn analysis(&self) { Graph::new(); Graph::new(); }
}
"#).unwrap();
    stage(root, &["lib.rs", "graph.rs"]);
    let view = open(&service, root, "graph", None).await;
    let roots = page(&service, &view, None).await;
    assert_eq!(labels(&roots), ["Graph::roots", "Comparison::analysis"]);
    for (caller, expected) in roots.rows.iter().zip(["Graph::paired_path", "Graph::new"]) {
        let children = page(&service, &view, Some(&caller.id)).await;
        assert_eq!(labels(&children), [expected]);
        assert!(!children.rows[0].expandable);
        assert_eq!(children.rows[0].path.as_deref(), Some("graph.rs"));
    }
    let single = open(&service, root, "file", Some("graph.rs")).await;
    assert_eq!(labels(&page(&service, &single, None).await), ["Graph::new", "Graph::roots"]);
}

fn labels(page: &CallPage) -> Vec<&str> {
    page.rows.iter().map(|row| row.label.as_str()).collect()
}

#[tokio::test]
async fn dynamic_methods_are_reached_through_the_trait_call() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    fs::write(root.join("lib.rs"), "trait Job { fn run(&self); }
struct One; struct Two;
impl Job for One { fn run(&self) { work() } }
impl Job for Two { fn run(&self) {} }
fn work() {}
fn dispatch(job: &dyn Job) { job.run(); job.run(); }
fn concrete() { One.run() }").unwrap();
    stage(root, &["lib.rs"]);
    let view = open(&service, root, "dispatch", None).await;
    let roots = page(&service, &view, None).await;
    assert_eq!(labels(&roots), ["dispatch", "concrete"]);
    let dynamic = page(&service, &view, Some(&roots.rows[0].id)).await;
    assert_eq!(labels(&dynamic), ["Job::run"]);
    let methods = page(&service, &view, Some(&dynamic.rows[0].id)).await;
    assert_eq!(labels(&methods), ["? One::run", "? Two::run"]);
    assert_eq!(methods.rows.iter().map(|row| row.line).collect::<Vec<_>>(), [Some(3), Some(4)]);
    let direct = page(&service, &view, Some(&roots.rows[1].id)).await;
    assert_eq!(labels(&direct), ["One::run"]);
    assert_eq!(direct.rows[0].line, Some(3));
}

#[tokio::test]
async fn implicit_destructors_do_not_become_entry_points() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    fs::write(root.join("lib.rs"), "struct Job;
impl Drop for Job { fn drop(&mut self) {} }
fn drop() {}
fn dispatch() { drop() }").unwrap();
    stage(root, &["lib.rs"]);
    let view = open(&service, root, "drop", None).await;
    let roots = page(&service, &view, None).await;
    assert_eq!(labels(&roots), ["dispatch"]);
    let direct = page(&service, &view, Some(&roots.rows[0].id)).await;
    assert_eq!(direct.rows[0].line, Some(3));
}

#[tokio::test]
async fn protected_lua_calls_keep_the_named_caller() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    fs::write(root.join("app.lua"), "local function delivery() end
local function finish() end
local function load() pcall(delivery) xpcall(finish, delivery) end
local function shadow(pcall) pcall(delivery) end").unwrap();
    stage(root, &["app.lua"]);
    let view = open(&service, root, "protected", None).await;
    let roots = page(&service, &view, None).await;
    assert_eq!(labels(&roots), ["load", "shadow"]);
    assert!(!roots.rows[1].expandable);
    let calls = page(&service, &view, Some(&roots.rows[0].id)).await;
    assert_eq!(labels(&calls), ["delivery", "finish"]);
}

#[tokio::test]
async fn timing_is_request_local_and_cached_pages_do_not_repeat_analysis() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    fs::write(root.join("lib.rs"), "fn start() { edit() } fn edit() {}").unwrap();
    stage(root, &["lib.rs"]);
    let view = open(&service, root, "timing", None).await;
    let request = || service.call_diff(&view.document, view.revision, None, 0);
    let (send, mut phases) = tokio::sync::mpsc::unbounded_channel();
    let observe: forge_git_status::call_diff::Progress = Arc::new(move |phase, _, _| {
        send.send(phase).unwrap();
    });
    let first = CallPage::measure(Some(observe.clone()), request()).await.unwrap().timing.unwrap();
    forge_test_support::protocol::assert_matches_recording("status-call-timing.json", &first);
    assert_eq!(phases.try_recv().unwrap(), "snapshot");
    assert_eq!((first.changed_definitions, first.root_count), (2, 1));
    assert!(!first.snapshot_cached && !first.page_cached);
    assert_eq!(first.adapters[0].language, "rust");
    assert_eq!(first.adapters[0].sides[0].retained_calls, 1);
    let cached = CallPage::measure(Some(observe), request()).await.unwrap().timing.unwrap();
    assert!(cached.snapshot_cached && cached.page_cached);
    assert!(cached.adapters.is_empty());
    assert!(CallPage::measure(None, request()).await.unwrap().timing.is_none());
}

#[tokio::test]
async fn inferred_calls_follow_the_changed_receiver_on_each_side() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    let source = "struct Host { service: Local }
struct Local;
struct Remote;
impl Local { fn save(&self) { let id = 1; } }
impl Remote { fn save(&self) { let id = 1; } }
fn route(host: Host) { let receiver = host.service; receiver.save() }
fn start(host: Host) { route(host) }";
    fs::write(root.join("lib.rs"), source).unwrap();
    stage_and_commit(root, &["lib.rs"], "local");
    let updated = source.replace("service: Local", "service: Remote")
        .replace("id = 1", "id = 2").replace("route(host)", "return route(host)");
    fs::write(root.join("lib.rs"), updated).unwrap();
    stage(root, &["lib.rs"]);
    let view = open(&service, root, "inferred", None).await;
    let roots = page(&service, &view, None).await;
    assert_eq!(labels(&roots), ["start"]);
    let bridge = page(&service, &view, Some(&roots.rows[0].id)).await;
    assert_eq!(labels(&bridge), ["route"]);
    assert_eq!(bridge.rows[0].change, Change::Unchanged);
    let calls = page(&service, &view, Some(&bridge.rows[0].id)).await;
    assert_eq!(labels(&calls), ["Local::save", "Remote::save"]);
    assert_eq!((calls.rows[0].change, calls.rows[0].line), (Change::Removed, Some(4)));
    assert_eq!((calls.rows[1].change, calls.rows[1].line), (Change::Added, Some(5)));
}

#[tokio::test]
async fn unchanged_callers_connect_edits_only_inside_changed_files() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    let entry = "local b = require('middle')\nlocal function idle() end\nlocal function a() b(); idle() end\nlocal function start() a() end\nreturn start\n";
    let middle = "local function c() return 1 end\nlocal function b() c() end\nreturn b\n";
    fs::write(root.join("entry.lua"), entry).unwrap();
    fs::write(root.join("middle.lua"), middle).unwrap();
    fs::write(root.join("outside.lua"), "local start = require('entry')\nfunction outside() start() end").unwrap();
    stage_and_commit(root, &["entry.lua", "middle.lua", "outside.lua"], "before");
    fs::write(root.join("entry.lua"), entry.replace("b();", "b(); b();")).unwrap();
    fs::write(root.join("middle.lua"), middle.replace("1", "2")).unwrap();
    stage(root, &["entry.lua", "middle.lua"]);
    let view = open(&service, root, "flow", None).await;
    let mut level = page(&service, &view, None).await;
    for (name, change) in [("a", Change::Context), ("b", Change::Unchanged)] {
        assert_eq!(labels(&level), [name]);
        assert_eq!(level.rows[0].change, change);
        level = page(&service, &view, Some(&level.rows[0].id)).await;
    }
    assert_eq!(labels(&level), ["c"]);
    assert!(!level.rows[0].expandable);
    let single = open(&service, root, "middle", Some("middle.lua")).await;
    assert_eq!(labels(&page(&service, &single, None).await), ["c"]);
}

#[tokio::test]
async fn unchanged_shared_callers_and_cycle_members_cannot_own_roots() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    let source = "fn shared() { left(); right(); }
fn helper() { left() }
fn left() { helper() }
fn right() {}";
    fs::write(root.join("lib.rs"), source).unwrap();
    stage_and_commit(root, &["lib.rs"], "before");
    let updated = source.replace("{ helper() }", "{ helper(); }").replace("right() {}", "right() { return; }");
    fs::write(root.join("lib.rs"), updated).unwrap();
    stage(root, &["lib.rs"]);
    let view = open(&service, root, "shared", None).await;
    let roots = page(&service, &view, None).await;
    assert_eq!(labels(&roots), ["left", "right"]);
    assert!(roots.rows.iter().all(|row| row.change == Change::Context));
    let children = page(&service, &view, Some(&roots.rows[0].id)).await;
    assert_eq!(labels(&children), ["helper"]);
    let cycle = page(&service, &view, Some(&children.rows[0].id)).await;
    assert_eq!(labels(&cycle), ["left"]);
    assert!(!cycle.rows[0].expandable);
}

#[tokio::test]
async fn recursive_components_keep_one_entry_and_respect_external_callers() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    fs::write(root.join("cycles.lua"), r#"
local M = {}
function M.a() M.b() end
function M.b() M.a() end
function M.c() M.d() end
function M.d() M.c() end
function M.entry() M.d() end
function M.self() M.self() end
"#).unwrap();
    stage(root, &["cycles.lua"]);
    let view = open(&service, root, "recursive", None).await;
    let roots = page(&service, &view, None).await;
    assert_eq!(labels(&roots), ["a", "entry", "self"]);
    let children = page(&service, &view, Some(&roots.rows[0].id)).await;
    assert_eq!(labels(&children), ["b"]);
    let cycle = page(&service, &view, Some(&children.rows[0].id)).await;
    assert_eq!(labels(&cycle), ["a"]);
    assert!(!cycle.rows[0].expandable);
}

#[tokio::test]
async fn named_callers_resolve_across_modules_and_skip_non_code_sources() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    let sources = [
        ("lib.rs", "mod api; use crate::api::save; fn run() { save(); }"),
        ("api.rs", "pub fn save() {}"),
        ("task.lua", "local api = require('api')\nlocal function task() api.save() end"),
        ("api.lua", "local M = {}\nfunction M.save() end\nreturn M"),
        ("entry.js", "import { save } from './api.js'; function start() { save() }"),
        ("api.js", "export function save() {}"),
        ("main.ts", "function main() { run() }"),
        ("main.tsx", "function render() { return <View/> }"),
        ("README.md", "Documentation"),
        ("settings.json", "{}"),
    ];
    for (path, text) in sources {
        fs::write(root.join(path), text).unwrap();
    }
    stage(root, &sources.map(|(path, _)| path));
    let view = open(&service, root, "mixed", None).await;
    let roots = page(&service, &view, None).await;
    assert!(roots.diagnostics.is_empty(), "{roots:?}");
    assert_eq!(roots.rows.len(), 2, "{roots:?}");
    for (owner, path) in [("run", "api.rs"), ("task", "api.lua")] {
        let caller = roots.rows.iter().find(|row| row.label == owner).unwrap();
        let calls = page(&service, &view, Some(&caller.id)).await;
        assert_eq!(calls.rows.len(), 1, "{calls:?}");
        assert_eq!(calls.rows[0].path.as_deref(), Some(path), "{calls:?}");
    }
    for path in ["README.md", "main.ts", "main.tsx", "entry.js"] {
        let single = open(&service, root, path, Some(path)).await;
        assert_eq!(single.file.len(), 1);
        let roots = page(&service, &single, None).await;
        assert!(roots.rows.is_empty() && roots.diagnostics.is_empty(), "{roots:?}");
    }
}

#[tokio::test]
async fn repeated_callbacks_compare_their_named_owners_calls() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    let source = "local function before(x) end\nfunction ship() map(function(x) keep(x) end); map(function(x) before(x) end) end";
    fs::write(root.join("owner.lua"), source).unwrap();
    stage_and_commit(root, &["owner.lua"], "before");
    fs::write(root.join("owner.lua"), source.replace("before", "after")).unwrap();
    stage(root, &["owner.lua"]);
    let view = open(&service, root, "callbacks", None).await;
    let roots = page(&service, &view, None).await;
    assert!(roots.diagnostics.is_empty(), "{roots:?}");
    assert_eq!(roots.rows.len(), 1, "{roots:?}");
    assert_eq!(roots.rows[0].label, "ship");
    let calls = page(&service, &view, Some(&roots.rows[0].id)).await;
    assert_eq!(calls.rows.len(), 2, "{calls:?}");
    assert_eq!(calls.rows[0].label, "before");
    assert_eq!(calls.rows[1].label, "after");
}

#[tokio::test]
async fn status_requires_refresh_if_head_changes_before_first_expansion() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    let view = service
        .open(DocumentId("status".into()), root.to_owned())
        .await
        .unwrap();
    fs::write(root.join("new.lua"), "function start() work() end\n").unwrap();
    stage_and_commit(root, &["new.lua"], "new head");
    let failure = service
        .call_diff(&view.document, view.revision, None, 0)
        .await
        .unwrap_err();
    assert!(failure.to_string().contains("HEAD changed"), "{failure}");
    service.refresh(&view.document).await.unwrap();
    let current = service.snapshot(&view.document).await.unwrap();
    assert!(page(&service, &current, None).await.rows.is_empty());
}

#[tokio::test]
async fn status_compares_head_to_combined_working_changes_and_refreshes_definitions() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    let app = root.join("app.lua");
    fs::write(&app, "function original() end\nfunction start() original() end\n").unwrap();
    stage_and_commit(root, &["app.lua"], "original");
    fs::write(&app, "function start() staged() end\n").unwrap();
    fs::write(root.join("added.lua"), "function added() stagedOnly() end\n").unwrap();
    stage(root, &["app.lua", "added.lua"]);
    fs::write(&app, "local work = require('new')\nfunction start() work() end\n").unwrap();
    let dependency = root.join("new.lua");
    fs::write(&dependency, "local function work() end\nreturn work\n").unwrap();
    let view = service.open(DocumentId("status".into()), root.to_owned()).await.unwrap();
    let roots = page(&service, &view, None).await;
    let caller = roots.rows.iter().find(|row| row.label == "start").unwrap();
    assert!(roots.rows.iter().any(|row| row.label == "added"));
    let children = page(&service, &view, Some(&caller.id)).await;
    assert_eq!(children.rows.len(), 2, "{children:?}");
    assert!(children.rows.iter().any(|row| row.label == "original" && row.change == Change::Removed));
    let added = children.rows.iter().find(|row| row.change == Change::Added).unwrap();
    let target = service.call_definition(&view.document, view.revision, added.id.clone()).await.unwrap();
    assert_eq!(target.path, "new.lua");
    assert_eq!(target.source, "local function work() end\nreturn work\n");
    fs::write(&dependency, "local function work() updated() end\nreturn work\n").unwrap();
    service.refresh(&view.document).await.unwrap();
    let next = service.snapshot(&view.document).await.unwrap();
    assert!(service.call_definition(&view.document, view.revision, added.id.clone()).await.is_err());
    let refreshed = page(&service, &next, None).await;
    assert!(!labels(&refreshed).contains(&"work"));
    let caller = refreshed.rows.iter().find(|row| row.label == "start").unwrap();
    let calls = page(&service, &next, Some(&caller.id)).await;
    let work = calls.rows.iter().find(|row| row.label == "work").unwrap();
    let target = service.call_definition(&next.document, next.revision, work.id.clone()).await.unwrap();
    assert!(target.source.contains("updated()"));
}

#[tokio::test]
async fn routes_cross_files_and_open_captured_definitions() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    let factory = "local providers = require('providers')\nlocal function createFileProvider() return providers.Local() end\nreturn createFileProvider\n";
    let providers = "local M = {}\n\nM.Remote = function() M.connect() end\n\nfunction M.connect() end\nreturn M\n";
    fs::write(root.join("factory.lua"), factory).unwrap();
    let previous_providers = "local M = {} function M.Local() end\n\nM.Remote = function() M.connect(1) end\n\nfunction M.connect(n) end\nreturn M\n";
    fs::write(root.join("providers.lua"), previous_providers).unwrap();
    fs::write(
        root.join("layer.lua"),
        "local build = require('factory')\nlocal function getLayer() return build() end\n",
    )
    .unwrap();
    stage_and_commit(root, &["factory.lua", "providers.lua", "layer.lua"], "factory");
    fs::remove_file(root.join("factory.lua")).unwrap();
    fs::write(
        root.join("layer.lua"),
        "local providers = require('providers')\nlocal function getLayer() return providers.Remote() end\n",
    )
    .unwrap();
    fs::write(root.join("providers.lua"), providers).unwrap();
    fs::write(root.join("Cargo.lock"), "version = 4\n").unwrap();
    stage(root, &["layer.lua", "factory.lua", "providers.lua", "Cargo.lock"]);
    fs::write(root.join("providers.lua"), "error('unstaged')").unwrap();
    let view = open(&service, root, "call-review", Some("layer.lua")).await;
    let roots = page(&service, &view, None).await;
    assert_eq!(roots.rows.len(), 1, "{roots:?}");
    assert_eq!(roots.rows[0].label, "getLayer");
    let children = page(&service, &view, Some(&roots.rows[0].id)).await;
    assert_eq!(children.rows.len(), 2, "{children:?}");
    let old = children.rows.iter().find(|r| r.change == Change::Removed).unwrap();
    let new = children.rows.iter().find(|r| r.change == Change::Added).unwrap();
    assert_eq!(new.label, "Remote");
    assert_eq!(new.line, Some(3));
    let removed = page(&service, &view, Some(&old.id)).await;
    assert_eq!(removed.rows[0].label, "Local");
    assert_eq!(removed.rows[0].change, Change::Removed);
    let context = page(&service, &view, Some(&new.id)).await;
    assert_eq!(context.rows[0].label, "connect");
    assert_eq!(context.rows[0].change, Change::Context);
    let previous = service
        .call_definition(&view.document, view.revision, old.id.clone())
        .await
        .unwrap();
    assert_eq!(previous.source, factory);
    assert_eq!((previous.line, previous.column), (2, 15));
    let current = service
        .call_definition(&view.document, view.revision, new.id.clone())
        .await
        .unwrap();
    assert_eq!(current.source, providers);
    assert_eq!((current.line, current.column), (3, 2));
    forge_test_support::protocol::assert_matches_recording(
        "status-call-diff.json",
        &(&roots, &children, &removed, &context, &previous, &current),
    );
    service.review(input(&view, "layer.lua", 1, "viewed"), None).await.unwrap();
    let marked = service.snapshot(&view.document).await.unwrap();
    assert_eq!(page(&service, &marked, None).await.rows[0].id, roots.rows[0].id);
    assert!(service.call_diff(&view.document, view.revision, None, 0).await.is_err());
    stage(root, &["providers.lua"]);
    assert!(service.call_definition(&marked.document, marked.revision, new.id.clone()).await.is_err());
    service.refresh(&marked.document).await.unwrap();
    let refreshed = service.snapshot(&marked.document).await.unwrap();
    assert_ne!(refreshed.revision, marked.revision);
    assert!(service.call_definition(&marked.document, refreshed.revision, new.id.clone()).await.is_err());
}

#[tokio::test]
async fn unchanged_importers_are_excluded_even_when_a_barrel_changes() {
    let (dir, _, store, writer) = fixture().await;
    let diff = DiffEngine::with_cache(Arc::clone(&store.analysis), 4);
    let syntax = SourceAnalysis::new(diff.analysis_pool());
    let service = StatusService::new(store, diff, Arc::clone(&syntax), writer);
    let root = dir.path();
    for name in ["old.lua", "new.lua"] {
        fs::write(root.join(name), "local function run() end\nreturn { run = run }\n").unwrap();
    }
    fs::write(root.join("entry.lua"), "local api = require('api')\nfunction render() api.exec() end\n").unwrap();
    fs::write(root.join("api.lua"), "return { exec = require('old').run }\n").unwrap();
    stage_and_commit(root, &["old.lua", "new.lua", "entry.lua", "api.lua"], "old export");
    fs::write(root.join("api.lua"), "return { exec = require('new').run }\n").unwrap();
    stage(root, &["api.lua"]);
    for (id, path) in [("branch", None), ("single", Some("entry.lua"))] {
        let view = open(&service, root, id, path).await;
        if path.is_some() {
            assert!(view.file.is_empty());
        }
        let roots = page(&service, &view, None).await;
        assert!(roots.rows.is_empty() && roots.diagnostics.is_empty(), "{roots:?}");
        // Only the two barrel versions require parsing. Neither the unchanged
        // importer nor the possible destinations should enter the syntax cache.
        assert_eq!(syntax.usage().root_trees, 2);
        assert_eq!(syntax.usage().call_graphs, 2);
        assert_eq!(syntax.usage().call_modules, 0);
    }
}

#[tokio::test]
async fn independent_folds_stop_recursion_and_exclude_test_roots() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    fs::write(root.join("sample.txt"), "old\n").unwrap();
    let before = "function shared() shared() end\nfunction first() end\nfunction second() end\n";
    fs::write(root.join("app.lua"), before).unwrap();
    stage_and_commit(root, &["app.lua"], "before");
    let after = "function shared() shared(); shared() end\nfunction first() shared() end\nfunction second() shared() end\n";
    fs::write(root.join("app.lua"), after).unwrap();
    fs::write(root.join("app.spec.lua"), "function test() check() end\n").unwrap();
    fs::write(root.join("app.test.lua"), "function other() fail() end\n").unwrap();
    stage(root, &["app.lua", "app.spec.lua", "app.test.lua"]);
    let view = open(&service, root, "recursive", None).await;
    assert_eq!(view.file.len(), 3);
    let roots = page(&service, &view, None).await;
    assert_eq!(roots.rows.len(), 2, "{roots:?}");
    let first = page(&service, &view, Some(&roots.rows[0].id)).await;
    let second = page(&service, &view, Some(&roots.rows[1].id)).await;
    assert_ne!(first.rows[0].id, second.rows[0].id);
    let cycle = page(&service, &view, Some(&first.rows[0].id)).await;
    assert!(!cycle.rows[0].expandable);
    assert!(service.call_diff(&view.document, view.revision, Some(cycle.rows[0].id.clone()), 0).await.is_err());
    let tests = open(&service, root, "test-file", Some("app.spec.lua")).await;
    assert!(page(&service, &tests, None).await.rows.is_empty());
    assert!(service.call_definition(&tests.document, tests.revision, first.rows[0].id.clone()).await.is_err());
}

#[tokio::test]
async fn filters_and_call_diff_share_parses_in_both_orders() {
    let (dir, _, _, _) = fixture().await;
    let root = dir.path();
    fs::write(root.join("app.lua"), "function a() end\nfunction b() end\nfunction main() a() end\n").unwrap();
    stage_and_commit(root, &["app.lua"], "before");
    fs::write(root.join("app.lua"), "function a() end\nfunction b() end\nfunction main() b() end\n").unwrap();
    stage(root, &["app.lua"]);
    for order in ["filter", "calls", "concurrent"] {
        let store = Arc::new(RepositoryStore::default());
        let diff = DiffEngine::with_cache(Arc::clone(&store.analysis), 4);
        let syntax = SourceAnalysis::new(diff.analysis_pool());
        let writer = Arc::new(GitWriteService::new(Arc::clone(&store)));
        let service = StatusService::new(store, diff, Arc::clone(&syntax), writer);
        let view = open(&service, root, "cache", None).await;
        let file = &view.file[0];
        let target = CountTarget { id: file.id, generation: file.generation };
        service.line_counts(&view.document, vec![target]).await.unwrap();
        assert_eq!(syntax.usage().root_trees, 0);
        let filter = SourceFilters { comments: true, ..Default::default() };
        let filtering = service.filter_files(&view.document, view.revision, vec![target], filter);
        if order == "concurrent" {
            let (result, roots) = tokio::join!(filtering, page(&service, &view, None));
            result.unwrap();
            assert_eq!(roots.rows.len(), 1);
        } else if order == "calls" {
            let (left, right) = tokio::join!(page(&service, &view, None), page(&service, &view, None));
            assert_eq!(left.rows[0].id, right.rows[0].id);
            assert_eq!(syntax.usage().root_trees, 2);
            filtering.await.unwrap();
        } else {
            filtering.await.unwrap();
            assert_eq!(syntax.usage().call_graphs, 0);
            assert_eq!(syntax.usage().root_trees, 2);
            page(&service, &view, None).await;
        }
        service.demand(input(&view, "app.lua", 1, "demand")).await.unwrap();
        assert_eq!(syntax.usage().root_trees, 2);
        assert_eq!(syntax.usage().call_graphs, 2);
    }
}

#[tokio::test]
async fn unavailable_dependency_does_not_invent_a_removed_call() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    fs::write(root.join("api.lua"), "local function run() end\nreturn { run = run }\n").unwrap();
    fs::write(
        root.join("caller.lua"),
        "local api = require('api')\nfunction caller() api.run() end\n",
    )
    .unwrap();
    stage_and_commit(root, &["api.lua", "caller.lua"], "before");
    fs::write(root.join("api.lua"), "local function run(").unwrap();
    fs::write(root.join("caller.lua"), "local api = require('api')\nfunction caller() api.run(1) end\n").unwrap();
    stage(root, &["api.lua", "caller.lua"]);
    let view = open(&service, root, "partial", Some("caller.lua")).await;
    let roots = page(&service, &view, None).await;
    assert_eq!(labels(&roots), ["caller"]);
    assert!(!roots.rows[0].expandable);
    assert!(roots.diagnostics.iter().any(|message| message.contains("api.lua")));
}

#[tokio::test]
async fn unresolved_receivers_do_not_create_edges_and_partial_reads_keep_valid_siblings() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    fs::write(
        root.join("stream.lua"),
        "function Worker:closeQueryStream() end\nfunction Reader:stop() self._proxy:closeQueryStream() end\n",
    )
    .unwrap();
    fs::write(root.join("broken.lua"), "function unfinished(").unwrap();
    fs::write(root.join("unsupported.py"), "launch()\n").unwrap();
    stage(root, &["stream.lua", "broken.lua", "unsupported.py"]);
    let view = open(&service, root, "partial", None).await;
    let roots = page(&service, &view, None).await;
    assert_eq!(roots.diagnostics.len(), 1);
    assert!(roots.diagnostics[0].contains("broken.lua"));
    assert_eq!(labels(&roots), ["closeQueryStream", "stop"]);
    assert!(roots.rows.iter().all(|row| row.path.is_some() && !row.expandable));
}

#[tokio::test]
async fn test_only_branch_keeps_source_hunks_without_call_roots() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    fs::create_dir(root.join("__tests__")).unwrap();
    fs::write(root.join("__tests__/entry.lua"), "function test_entry() run() end\n").unwrap();
    stage(root, &["__tests__/entry.lua"]);
    let view = open(&service, root, "tests", None).await;
    let roots = page(&service, &view, None).await;
    assert!(roots.rows.is_empty() && roots.diagnostics.is_empty());
    let body = service
        .demand(input(&view, "__tests__/entry.lua", 1, "demand"))
        .await
        .unwrap();
    assert!(body.snapshot.is_some());
}

#[tokio::test]
async fn pages_are_stable_and_changed_definitions_keep_shared_edges() {
    let (dir, service, _, _) = fixture().await;
    let root = dir.path();
    let before = "function run(n) end\nfunction same() run(1); run(2) end\n";
    fs::write(root.join("index.lua"), before).unwrap();
    stage_and_commit(root, &["index.lua"], "before");
    let mut after = String::from("function run(n, extra) end\nfunction same() run(3) end\n");
    for i in 0..101 {
        after.push_str(&format!("function use{i}() run({i}) end\n"));
    }
    fs::write(root.join("index.lua"), after).unwrap();
    fs::write(root.join("broken.lua"), "function unfinished(").unwrap();
    stage(root, &["index.lua", "broken.lua"]);
    let view = open(&service, root, "pages", None).await;
    let first = page(&service, &view, None).await;
    let second = service
        .call_diff(&view.document, view.revision, None, first.next.unwrap())
        .await
        .unwrap();
    assert!(first.diagnostics.is_empty());
    assert_eq!(second.diagnostics.len(), 1);
    assert!(second.diagnostics[0].contains("broken.lua"));
    assert_eq!(first.rows.len() + second.rows.len(), 102);
    assert!(second.next.is_none());
    assert_eq!(first.rows[0].label, "same");
    let children = page(&service, &view, Some(&first.rows[0].id)).await;
    assert_eq!(labels(&children), ["run"]);
    assert_eq!(children.rows[0].change, Change::Context);
    assert!(first.rows.iter().skip(1).chain(&second.rows).all(|row| row.label.starts_with("use")));
    assert!(service.call_diff(&view.document, view.revision, None, 1).await.is_err());
}
