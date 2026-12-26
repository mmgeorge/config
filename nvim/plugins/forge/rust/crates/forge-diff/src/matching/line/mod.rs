use crate::comparison::{
    ComparisonError,
    state::{ComparisonContext, ComparisonState},
};
use crate::intraline::{
    FallbackReason, IntralinePolicy, IntralineResult, Replacement, hunk_lines, source_pairs,
};
use crate::line_matching::LinePair;

pub(crate) mod passes;
pub(crate) mod rules;

pub(crate) fn run(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    let profile = context.budget.profile();
    let policy = IntralinePolicy::default();
    let mut gaps = state.unresolved.iter_mut().peekable();
    for (index, item) in state.decisions.hunks.iter_mut().enumerate() {
        context.check()?;
        // A split view needs the source-only alignment even when reflow consumes every row.
        let pairs = hunk_lines(&state.raw, index, policy).and_then(|(old, new)| {
            while gaps.peek().is_some_and(|gap| gap.hunk == index) {
                let gap = gaps.next().expect("checked gap index");
                let a = &old[gap.old.clone()];
                let b = &new[gap.new.clone()];
                gap.pairs = passes::resolve(a, b, &profile);
                gap.pairs.retain(|pair| a[pair.old] != b[pair.new]);
            }
            source_pairs(
                policy,
                &state.raw,
                index,
                &old,
                &new,
                context.roots(),
                &profile,
            )
        });
        let (pairs, reason) = match pairs {
            Ok(pairs) => (pairs, FallbackReason::UnpairedLines),
            Err(reason) => (Vec::new(), reason),
        };
        item.replacement = Some(Replacement {
            pairs,
            removal: Vec::new(),
            emphasis: IntralineResult::LineStyle(reason),
        });
    }
    Ok(())
}

pub(crate) fn align(
    before: &[&str],
    after: &[&str],
    policy: IntralinePolicy,
) -> Result<Vec<LinePair>, FallbackReason> {
    crate::line_matching::match_lines(policy, before, after)
}
