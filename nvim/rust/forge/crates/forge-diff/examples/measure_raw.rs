use std::hint::black_box;
use std::time::Instant;

use forge_diff::declaration_change::DeclarationPartition;
use forge_diff::engine::DiffEngine;
use forge_diff::raw::{compute_hunks, compute_partitioned_hunks};
use forge_syntax::source::{Representation, SourcePair, SourceVersion};
use forge_syntax::syntax::{ParseRequest, SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::{WorkBudget, WorkPriority};

#[tokio::main(flavor = "current_thread")]
async fn main() {
    let partitioned = std::env::args().skip(1).any(|arg| arg == "--partitioned");
    let mode = if partitioned { "declarations" } else { "lines" };
    let diff = DiffEngine::new(Default::default(), 2);
    let syntax = SourceAnalysis::new(diff.analysis_pool());
    let budget = WorkBudget::new(0, None);
    let ordinary = (0..5000)
        .map(|line| format!("fn value_{line}() -> usize {{\n    {line}\n}}\n"))
        .collect::<String>();
    let edited = ordinary.replace("    2500\n", "    7\n");
    let repeated = "same line\n".repeat(5000);
    let repeated_edit = format!(
        "{}changed\n{}",
        "same line\n".repeat(2500),
        "same line\n".repeat(2499)
    );
    for (name, old, new) in [
        ("unique_single_change", ordinary, edited),
        ("repeated_single_change", repeated, repeated_edit),
        (
            "all_lines_changed",
            "old line\n".repeat(5000),
            "new line\n".repeat(5000),
        ),
    ] {
        let source = SourcePair {
            old: SourceVersion::new(old.into_bytes(), Representation::GitCanonical).unwrap(),
            new: SourceVersion::new(new.into_bytes(), Representation::GitCanonical).unwrap(),
        };
        let syntax_pair = if partitioned {
            let request = |source| ParseRequest {
                source,
                language: SyntaxLanguage::Rust,
                priority: WorkPriority::Foreground,
                deadline: None,
            };
            let (old, new) = tokio::join!(
                syntax.analyze(request(source.old.clone())),
                syntax.analyze(request(source.new.clone())),
            );
            Some((old.unwrap(), new.unwrap()))
        } else {
            None
        };
        let mut sample = Vec::with_capacity(25);
        let mut hunk_count = 0;
        for _ in 0..25 {
            let start = Instant::now();
            let input = black_box(source.clone());
            let partition = syntax_pair
                .as_ref()
                .and_then(|(old, new)| DeclarationPartition::between(old, new, &budget).unwrap());
            let result = black_box(match partition {
                Some(partition) => compute_partitioned_hunks(input, &partition, &budget).unwrap(),
                None => compute_hunks(input),
            });
            sample.push(start.elapsed().as_micros());
            hunk_count = result.hunks().len();
        }
        sample.sort_unstable();
        println!(
            "{{\"fixture\":\"{name}\",\"matcher\":\"{mode}\",\"samples\":25,\"old_bytes\":{},\"new_bytes\":{},\"hunks\":{hunk_count},\"p50_us\":{},\"p95_us\":{},\"max_us\":{}}}",
            source.old.bytes().len(),
            source.new.bytes().len(),
            sample[12],
            sample[23],
            sample[24]
        );
    }
}
