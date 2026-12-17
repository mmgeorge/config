use forge_call_analysis::{CallAnalyzer, Change, Comparison};
use forge_call_rust::RustAnalyzer;

#[test]
fn method_labels_omit_module_paths_and_generics_and_leave_local_functions_bare() {
    let mut comparison = Comparison::default();
    comparison.changed.insert("lib.rs".into());
    comparison.after.insert("lib.rs".into(), "mod model { pub struct Store<T>(pub T); }
        impl<T> model::Store<T> {
            fn save(&self) { fn nested() {} nested() }
        }".into());
    let analysis = RustAnalyzer.analyze(&comparison).unwrap();
    let mut labels: Vec<_> = analysis.definitions.iter().map(|item| item.name.as_str()).collect();
    labels.sort_unstable();
    assert_eq!(labels, ["Store::save", "nested"]);
}

#[test]
fn inherited_trait_calls_cross_an_unchanged_contract_and_exclude_other_traits() {
    let mut comparison = Comparison::default();
    comparison.changed.insert("lib.rs".into());
    comparison.after.insert("contract.rs".into(), "pub trait Job { fn run(&self); }".into());
    let source = "mod contract;
        use contract::Job;
        struct Worker;
        impl Job for Worker { fn run(&self) {} }
        trait Other { fn run(&self); }
        impl Other for Worker { fn run(&self) {} }
        fn dispatch<T: Job>(job: &T) { job.run() }";
    comparison.after.insert("lib.rs".into(), source.into());
    comparison.before = comparison.after.clone();
    comparison.before.insert("lib.rs".into(), source.replace("(&self) {}", "(&self) { return; }").into());
    let analysis = RustAnalyzer.analyze(&comparison).unwrap();
    assert_eq!(analysis.calls.len(), 1);
    let call = &analysis.calls[0];
    assert!(call.possible && call.before.is_some() && call.after.is_some());
    assert_eq!(analysis.definitions[call.caller].name, "dispatch");
    assert_eq!(analysis.definitions[call.target].after_position.unwrap().0, 4);
}

#[test]
fn superseded_comparison_stops_before_the_second_revision() {
    use std::sync::{Arc, Mutex};
    let request = Arc::new(forge_call_analysis::AnalysisRequest::default());
    let mut comparison = Comparison::default();
    comparison.request = Some(Arc::downgrade(&request));
    let owner = Mutex::new(Some(request));
    comparison.progress = Some(Arc::new(move |phase, _, _| {
        assert_ne!(phase, "after.workspace");
        if phase == "before.resolve" {
            owner.lock().unwrap().take();
        }
    }));
    comparison.changed.insert("lib.rs".into());
    comparison.before.insert("lib.rs".into(), "fn edit() {} fn caller() { edit() }".into());
    comparison.after.insert("lib.rs".into(), "fn edit() { 1; } fn caller() { edit() }".into());
    assert!(RustAnalyzer.analyze(&comparison).unwrap_err().contains("cancel"));
}

#[test]
fn incoming_paths_exclude_unrelated_bodies_and_keep_shared_ancestors() {
    let text = "fn edit() {} fn middle() { edit() } fn first() { middle() }
        fn second() { middle() } fn unrelated() { other() } fn other() {}";
    let mut comparison = Comparison::default();
    comparison.timing = true;
    comparison.changed.insert("lib.rs".into());
    comparison.after.insert("lib.rs".into(), text.into());
    comparison.before.insert("lib.rs".into(), text.replace("edit() {}", "edit() { 1; }").into());
    let analysis = RustAnalyzer.analyze(&comparison).unwrap();
    let stats = &analysis.timing[0];
    assert_eq!((stats.candidate_sites, stats.matched_references, stats.resolved_sites), (4, 3, 3));
    assert_eq!((stats.visited_definitions, stats.retained_calls), (4, 3));
    let mut callers: Vec<_> = analysis.calls.iter().map(|call| {
        analysis.definitions[call.caller].after.as_ref().unwrap().offset
    }).collect();
    callers.sort_unstable();
    assert_eq!(callers, ["middle()", "first()", "second()"].map(|name| {
        text.find(&format!("fn {name}")).unwrap() + 3
    }));
}

/// Resolve a destructured binding to the right method in each revision.
#[test]
fn inferred_receivers_use_their_own_snapshot() {
    let before = "struct A; struct B; impl A { fn save(&self) {} } impl B { fn save(&self) {} }
        fn run() { let (owner, _) = (A, B); owner.save() }";
    let after = before.replace("(A, B)", "(B, A)").replace("(&self) {}", "(&self) { 1; }");
    let mut comparison = Comparison::default();
    comparison.changed.insert("loose.rs".into());
    comparison.timing = true;
    comparison.before.insert("loose.rs".into(), before.into());
    comparison.after.insert("loose.rs".into(), after.clone().into());
    let analysis = RustAnalyzer.analyze(&comparison).unwrap();
    assert!(!analysis.timing[0].cached);
    assert!(analysis.timing[1].cached);
    assert_eq!(analysis.calls.len(), 2);
    let old = analysis.calls.iter().find(|call| call.before.is_some()).unwrap();
    let new = analysis.calls.iter().find(|call| call.after.is_some()).unwrap();
    assert_eq!(analysis.definitions[old.target].before.as_ref().unwrap().offset, before.find("save").unwrap());
    assert_eq!(analysis.definitions[new.target].after.as_ref().unwrap().offset, after.rfind("save(&self)").unwrap());
    assert_eq!(new.after, after.find("save()"));
}

#[test]
fn aliases_link_calls_but_not_function_values() {
    let source = "mod api { pub fn save() {} } use api::save as commit;
        fn invoke() { commit() } fn reference() { let callback = commit; }";
    let mut comparison = Comparison::default();
    comparison.changed.insert("lib.rs".into());
    comparison.after.insert("lib.rs".into(), source.into());
    let analysis = RustAnalyzer.analyze(&comparison).unwrap();
    assert_eq!(analysis.calls.len(), 1);
    let call = &analysis.calls[0];
    assert_eq!(analysis.definitions[call.caller].name, "invoke");
    assert_eq!(analysis.definitions[call.target].name, "save");
}

#[test]
fn renamed_modules_pair_nested_functions_and_ignore_trivia() {
    let source = "mod a { fn run() { fn inner() {} } } mod b { fn run() {} }";
    let mut comparison = Comparison::default();
    comparison.changed.extend(["old.rs".into(), "new.rs".into()]);
    comparison.renames.insert("old.rs".into(), "new.rs".into());
    comparison.before.insert("old.rs".into(), source.into());
    comparison.after.insert("new.rs".into(), source.replace("fn ", "/*é*/ fn  ").into());
    let analysis = RustAnalyzer.analyze(&comparison).unwrap();
    assert_eq!(analysis.definitions.len(), 3);
    assert!(analysis.definitions.iter().all(|item| item.change == Change::Unchanged));
}

#[test]
fn replacement_modules_keep_separate_edges_in_a_shared_host() {
    let mut comparison = Comparison::default();
    comparison.changed.extend(["lib.rs".into(), "a.rs".into(), "b.rs".into()]);
    comparison.timing = true;
    comparison.before.insert("lib.rs".into(), "mod a; fn run() { a::save() }".into());
    comparison.after.insert("lib.rs".into(), "mod b; fn run() { b::save() }".into());
    comparison.before.insert("a.rs".into(), "pub fn save() {}".into());
    comparison.after.insert("b.rs".into(), "pub fn save() {}".into());
    let analysis = RustAnalyzer.analyze(&comparison).unwrap();
    assert!(analysis.timing[1].cached);
    assert_eq!(analysis.calls.len(), 2);
    for call in analysis.calls {
        let target = &analysis.definitions[call.target];
        assert_eq!(call.before.is_some(), target.change == Change::Removed);
        assert_eq!(call.after.is_some(), target.change == Change::Added);
    }
}

/// Keep callback calls with their enclosing function while ignoring tests.
#[test]
fn nested_calls_belong_to_their_named_owner() {
    let source = "fn save() {} fn run() { let cb = || save(); } #[test] fn test_run() { run() }";
    let mut comparison = Comparison::default();
    comparison.changed.insert("lib.rs".into());
    comparison.after.insert("lib.rs".into(), source.into());
    let analysis = RustAnalyzer.analyze(&comparison).unwrap();
    assert_eq!(analysis.calls.len(), 1);
    let call = &analysis.calls[0];
    assert_eq!(analysis.definitions[call.caller].after.as_ref().unwrap().offset, source.find("run").unwrap());
    assert_eq!(analysis.definitions[call.target].after.as_ref().unwrap().offset, source.find("save").unwrap());
}
