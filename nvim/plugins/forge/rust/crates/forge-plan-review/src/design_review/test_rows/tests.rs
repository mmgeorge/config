use forge_plan::PlanTestChange;
use forge_plan::test_selection::PlanTestCase;

use super::{FileChange, test_file_change};

fn case(change: PlanTestChange) -> PlanTestCase {
    PlanTestCase {
        name: "refund_rejects_unknown_products".into(),
        target: None,
        change,
        description: "Rejects a product absent from the order.".into(),
    }
}

/// A test file that exists nowhere yet is new, whether or not the plan proposes its source.
#[test]
fn test_file_without_baseline_is_added() {
    assert!(matches!(
        test_file_change(false, false, &[case(PlanTestChange::New)]),
        FileChange::Added
    ));
    assert!(matches!(
        test_file_change(false, true, &[case(PlanTestChange::New)]),
        FileChange::Added
    ));
    assert!(matches!(
        test_file_change(true, true, &[case(PlanTestChange::New)]),
        FileChange::Modified
    ));
    assert!(matches!(
        test_file_change(true, true, &[case(PlanTestChange::Reused)]),
        FileChange::Unchanged
    ));
}
