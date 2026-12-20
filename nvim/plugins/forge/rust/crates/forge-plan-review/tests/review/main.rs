mod revision;

use forge_plan::PlanReviewTarget;
use forge_plan_review::render_plan;
mod render {

    use super::*;
    use forge_plan::test_fixture;

    #[test]
    fn anchors_every_nonblank_line_to_a_json_path() {
        let overview = "Overview\n\n```rust\nfn example() {}\n```\nUnicode: 日本語\n";
        let rendered = render_plan(&test_fixture("plan", overview)).unwrap();
        let nonblank_line_count = rendered
            .markdown
            .lines()
            .filter(|line| !line.is_empty())
            .count();

        assert_eq!(rendered.navigation.anchor.len(), nonblank_line_count);
        assert!(
            rendered
                .navigation
                .anchor
                .iter()
                .all(|anchor| anchor.json_path.starts_with('/'))
        );
        assert!(rendered.markdown.contains(overview));
        let source_row: Vec<_> = rendered.markdown.split('\n').collect();
        let anchored_row: Vec<_> = rendered
            .navigation
            .anchor
            .iter()
            .map(|anchor| anchor.line as usize)
            .collect();
        let nonblank_row: Vec<_> = source_row
            .iter()
            .enumerate()
            .filter_map(|(index, row)| (!row.is_empty()).then_some(index + 1))
            .collect();
        assert_eq!(anchored_row, nonblank_row);
        for anchor in &rendered.navigation.anchor {
            if matches!(anchor.target, PlanReviewTarget::Task { .. }) {
                assert!(source_row[anchor.line as usize - 1].starts_with("   └─ 1a. "));
            }
        }
    }
}
