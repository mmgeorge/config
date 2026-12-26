//! Check lexical rename evidence independently of the diff renderer.
use forge_syntax::source::{Representation, SourceSide, SourceVersion};
use forge_syntax::syntax::{ParseRequest, RenameReferences, SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::{AnalysisPool, PoolLimits, WorkBudget, WorkPriority};
use std::sync::Arc;

#[tokio::test]
async fn rust_receiver_follows_implemented_type_and_rejects_unrelated_field() {
    let before = "struct Pier { depth: i32 }
struct Gauge { depth: i32 }
impl Pier {
    fn delta(&self, gauge: Gauge) -> i32 {
        self.depth - gauge.depth
    }
}";
    let after = before
        .replace("Pier { depth", "Pier { draft")
        .replace("self.depth", "self.draft");
    let references = compare(SyntaxLanguage::Rust, before, &after).await;
    for side in [SourceSide::Old, SourceSide::New] {
        let uses = references.line(side, 4);
        assert_eq!(uses.len(), 1);
        assert_eq!(uses[0].columns, 13..18);
        assert_eq!(uses[0].declaration, before.find("depth").unwrap());
    }
}

#[tokio::test]
async fn typescript_receiver_crosses_arrow_but_stops_at_nested_function() {
    let before = "class Desk {
    count = 0
    callbacks() {
        const read = () => this.count
        function detached() { return this.count }
        return [read, detached]
    }
}";
    let after = before.replace("count", "total");
    for language in [SyntaxLanguage::Typescript, SyntaxLanguage::Tsx] {
        let references = compare(language, before, &after).await;
        for side in [SourceSide::Old, SourceSide::New] {
            let uses = references.line(side, 3);
            assert_eq!(uses.len(), 1);
            assert_eq!(uses[0].columns, 32..37);
            assert_eq!(uses[0].declaration, before.find("count").unwrap());
            assert!(references.line(side, 4).is_empty());
        }
    }
    // Sharing the same grammar nodes does not opt JavaScript into lexical pairing.
    let unsupported = compare(SyntaxLanguage::Javascript, before, &after).await;
    for side in [SourceSide::Old, SourceSide::New] {
        assert!(unsupported.line(side, 3).is_empty());
        assert!(unsupported.line(side, 4).is_empty());
    }
}

async fn compare(language: SyntaxLanguage, before: &str, after: &str) -> RenameReferences {
    let pool = AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 4,
    });
    let service = SourceAnalysis::new(Arc::new(pool));
    let request = |text: &str| ParseRequest {
        source: SourceVersion::new(text.as_bytes().to_vec(), Representation::Raw).unwrap(),
        language,
        priority: WorkPriority::Foreground,
        deadline: None,
    };
    let left = service.parse(request(before)).await.unwrap();
    let right = service.parse(request(after)).await.unwrap();
    RenameReferences::between(&left, &right, &[], &WorkBudget::new(None)).unwrap()
}
