//! Resolves narrative code references against the complete proposed declaration set.

use super::{DeclarationDesign, PlanNavigationAnchor, PlanReviewTarget};
use forge_buffer::block::{BufferBlock, Decoration, TargetRange, TextPosition, TextRange};
use forge_buffer::identity::TargetId;
use forge_markdown::markdown::MarkdownRenderer;
pub(super) use forge_plan::symbols::NarrativeSymbols;
use std::collections::HashMap;

pub(super) fn spans(
    design: &DeclarationDesign,
) -> HashMap<String, Vec<(std::ops::Range<usize>, String)>> {
    let mut spans = HashMap::new();
    for section in design.document.sections() {
        for (range, name) in MarkdownRenderer::inline_code(&section.text) {
            if !identifier(&name) || section.text[range.clone()].contains('\n') {
                continue;
            }
            let prefix = &section.text[..range.start];
            let row = prefix.bytes().filter(|byte| *byte == b'\n').count();
            let offset = prefix.rfind('\n').map_or(0, |position| position + 1);
            spans
                .entry(format!("plan:metadata:{}:{row}", section.path))
                .or_insert_with(Vec::new)
                .push((range.start - offset..range.end - offset, name));
        }
    }
    spans
}

fn identifier(name: &str) -> bool {
    !name.is_empty()
        && name.replace("::", ".").split('.').all(|part| {
            let mut characters = part.chars();
            characters
                .next()
                .is_some_and(|character| character == '_' || character.is_alphabetic())
                && characters.all(|character| character == '_' || character.is_alphanumeric())
        })
}

pub(super) fn decorate(
    block: &mut BufferBlock,
    anchor: &PlanNavigationAnchor,
    spans: &HashMap<String, Vec<(std::ops::Range<usize>, String)>>,
    symbols: &NarrativeSymbols,
    target: &mut HashMap<TargetId, PlanNavigationAnchor>,
) {
    for (range, name) in spans.get(&block.id.0).into_iter().flatten() {
        let range = TextRange {
            start: TextPosition {
                row: 0,
                column: range.start,
            },
            end: TextPosition {
                row: 0,
                column: range.end,
            },
        };
        let id = TargetId(format!("plan:symbol:{}:{}", block.id.0, range.start.column));
        block.metadata.target.insert(
            0,
            TargetRange {
                id: id.clone(),
                range: range.clone(),
            },
        );
        target.insert(
            id,
            PlanNavigationAnchor {
                line: anchor.line,
                columns: anchor.columns,
                target: PlanReviewTarget::InlineSymbol { name: name.clone() },
                json_path: anchor.json_path.clone(),
                path: anchor.path.clone(),
                label: name.clone(),
            },
        );
        if let [symbol] = symbols.matching(name).as_slice() {
            block.metadata.decoration.push(Decoration {
                range,
                capture: symbol.capture.into(),
                priority: 130,
            });
        }
    }
}
