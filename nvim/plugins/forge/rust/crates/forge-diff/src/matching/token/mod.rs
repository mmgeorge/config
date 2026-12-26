use crate::comparison::{
    ComparisonError,
    state::{ComparisonContext, ComparisonState},
};

pub(crate) mod literal;
mod operands;
mod reflow;
pub(super) use reflow::quoted_phrase;
pub(crate) mod passes;
pub(crate) mod rules;

pub(crate) fn run(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    passes::tokenize(context, state)?;
    passes::align(context, state)?;
    passes::refine(context, state)?;
    operands::retain(context, state)
}
