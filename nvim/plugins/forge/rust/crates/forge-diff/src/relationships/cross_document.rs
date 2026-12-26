//! Resolve remaining declaration identities within an explicitly requested snapshot.
use crate::comparison::{ComparisonError, Diff, Location, Relationship, state::stop};
use crate::source::PairId;
use forge_syntax::{
    profile::Outcome,
    source::SourceSide::{New, Old},
    workers::WorkBudget,
};
use std::{collections::BTreeMap, ops::Range};

struct Declaration<'a> {
    pair: PairId,
    location: Location,
    name: Range<usize>,
    spelling: &'a str,
    complete: bool,
}

pub(crate) fn cross_document(diff: &mut Diff, budget: &WorkBudget) -> Result<(), ComparisonError> {
    let phase = budget.profile().measure("relationships.cross_document");
    let mut index = BTreeMap::<_, [Vec<Declaration<'_>>; 2]>::new();
    let mut calls = BTreeMap::<_, Vec<(PairId, Location, Location)>>::new();
    for (&id, decisions) in diff.rows.iter() {
        let raw = &diff.files[&id];
        let pair = &diff.membership[&id];
        if let crate::source::DocumentPair::Both(before, after) = *pair {
            for edit in raw.hunks() {
                budget.check().map_err(stop)?;
                let text = raw.source().new_side().text()[edit.new_bytes.clone()].trim();
                let Some((callee, args)) = text.trim_end_matches(';').split_once('(') else {
                    continue;
                };
                if !args.ends_with(')')
                    || callee.is_empty()
                    || !callee.chars().all(|c| c == '_' || c.is_alphanumeric())
                {
                    continue;
                }
                let operations = raw.source().old().text()[edit.old_bytes.clone()].trim();
                if operations.is_empty() || !operations.contains('(') {
                    continue;
                }
                calls.entry((callee, operations)).or_default().push((
                    id,
                    Location {
                        side: Old,
                        document: before,
                        bytes: edit.old_bytes.clone(),
                    },
                    Location {
                        side: New,
                        document: after,
                        bytes: edit.new_bytes.clone(),
                    },
                ));
            }
        }
        let mut fallback = Vec::new();
        let declarations: &[(forge_syntax::source::SourceSide, Range<usize>, Range<usize>)] =
            if decisions.declarations.is_empty()
                && (raw.source().old().bytes().is_empty()
                    || raw.source().new_side().bytes().is_empty())
            {
                let roots = raw.roots();
                for (side, i) in [(Old, 0), (New, 1)] {
                    let Some(root) = roots[i].upgrade() else {
                        continue;
                    };
                    let Ok(Some(view)) =
                        forge_syntax::syntax::normalized::SyntaxView::new(&root, None, budget)
                    else {
                        budget.check().map_err(stop)?;
                        continue;
                    };
                    collect_declarations(view.root(), side, budget, &mut fallback)?;
                }
                &fallback
            } else {
                &decisions.declarations
            };
        for (side, bytes, name) in declarations {
            budget.check().map_err(stop)?;
            let source = raw
                .source()
                .side(*side)
                .ok_or(ComparisonError::InvalidRange)?
                .text();
            // A retained enclosing declaration cannot be claimed by another file.
            let edit = raw.hunks().partition_point(|h| match side {
                Old => h.old_bytes.end <= bytes.start,
                New => h.new_bytes.end <= bytes.start,
            });
            let Some(hunk) = raw.hunks().get(edit) else {
                continue;
            };
            let range = if *side == Old {
                &hunk.old_bytes
            } else {
                &hunk.new_bytes
            };
            if range.start > bytes.start || range.end < name.end {
                continue;
            }
            let complete = range.end >= bytes.end;
            let document = *pair.side(*side).ok_or(ComparisonError::InvalidRange)?;
            let location = Location {
                side: *side,
                document,
                bytes: bytes.clone(),
            };
            let key = (
                source[bytes.start..name.start].trim(),
                source[name.end..bytes.end].trim(),
            );
            index.entry(key).or_default()[usize::from(*side == New)].push(Declaration {
                pair: id,
                location,
                name: name.clone(),
                spelling: &source[name.clone()],
                complete,
            });
        }
    }
    let mut links = Vec::new();
    let mut by_name = BTreeMap::<_, [Vec<Declaration<'_>>; 2]>::new();
    for ((prefix, suffix), [left, right]) in index {
        budget.check().map_err(stop)?;
        if let ([], [helper]) = (&left[..], &right[..])
            && helper.complete
            && let Some((_, body)) = suffix.split_once('{')
            && let Some(body) = body.strip_suffix('}')
            && let Some(candidates) = calls.get(&(helper.spelling, body.trim()))
            && let [(source, original, call)] = candidates.as_slice()
            && *source != helper.pair
            && diff.rows[source].languages[0] == diff.rows[&helper.pair].languages[1]
        {
            links.push(Relationship::Extraction(
                original.clone(),
                helper.location.clone(),
                call.clone(),
            ));
            continue;
        }
        let ([a], [b]) = (&left[..], &right[..]) else {
            // A stable signature can identify a moved declaration with an edited body.
            if let Some((signature, _)) = suffix.split_once('{') {
                for (side, entries) in [left, right].into_iter().enumerate() {
                    for entry in entries {
                        // Partial candidates still compete for the same
                        // signature, even when they cannot win on it alone.
                        by_name
                            .entry((prefix, entry.spelling, signature))
                            .or_default()[side]
                            .push(entry);
                    }
                }
            }
            continue;
        };
        if a.pair == b.pair || diff.rows[&a.pair].languages[0] != diff.rows[&b.pair].languages[1] {
            continue;
        }
        // A raw edit can stop inside a declaration when its final lines
        // align with a neighbor. Require the complete original text and
        // reject a surviving local declaration on either side.
        if !a.complete || !b.complete {
            let original = &diff.files[&a.pair].source().old().text()[a.location.bytes.clone()];
            let revised = &diff.files[&b.pair].source().new_side().text()[b.location.bytes.clone()];
            if original != revised || a.spelling != b.spelling {
                continue;
            }
            let retained = |entry: &Declaration<'_>, opposite| {
                let Some(other) = diff.files[&entry.pair].source().side(opposite) else {
                    return false;
                };
                other.text().contains(original)
                    || diff.rows[&entry.pair]
                        .declarations
                        .iter()
                        .any(|(owner, _, token)| {
                            *owner == opposite && &other.text()[token.clone()] == entry.spelling
                        })
            };
            if retained(a, New) || retained(b, Old) {
                continue;
            }
        }
        links.push(Relationship::Move(a.location.clone(), b.location.clone()));
        if a.spelling != b.spelling {
            links.push(Relationship::Rename(
                Location {
                    bytes: a.name.clone(),
                    ..a.location.clone()
                },
                Location {
                    bytes: b.name.clone(),
                    ..b.location.clone()
                },
            ));
        }
    }
    for [left, right] in by_name.into_values() {
        budget.check().map_err(stop)?;
        let ([a], [b]) = (&left[..], &right[..]) else {
            continue;
        };
        if !a.complete || !b.complete {
            continue;
        }
        if a.pair != b.pair && diff.rows[&a.pair].languages[0] == diff.rows[&b.pair].languages[1] {
            links.push(Relationship::Move(a.location.clone(), b.location.clone()));
        }
    }
    let count = links.len();
    if count > 0 {
        let mut combined = diff.relationships.to_vec();
        combined.extend(links);
        diff.relationships = combined.into();
    }
    phase.finish(Outcome::Completed, count, 0);
    Ok(())
}

fn collect_declarations(
    node: forge_syntax::syntax::normalized::SyntaxNode<'_>,
    side: forge_syntax::source::SourceSide,
    budget: &WorkBudget,
    out: &mut Vec<(forge_syntax::source::SourceSide, Range<usize>, Range<usize>)>,
) -> Result<(), ComparisonError> {
    let mut error = None;
    node.visit_semantic_children(
        &mut |child: forge_syntax::syntax::normalized::SyntaxNode<'_>| {
            if error.is_some() {
                return;
            }
            if let Err(err) = budget.check().map_err(stop) {
                error = Some(err);
                return;
            }
            if matches!(
                child.kind(),
                forge_syntax::syntax::normalized::Kind::Function
                    | forge_syntax::syntax::normalized::Kind::Type
            ) {
                let bytes = child.bytes();
                if let Some(name) = child.subject()
                    && bytes.start <= name.start
                    && bytes.end >= name.end
                {
                    out.push((side, bytes, name));
                }
            }
            if let Err(err) = collect_declarations(child, side, budget, out) {
                error = Some(err);
            }
        },
    );
    match error {
        Some(err) => Err(err),
        None => Ok(()),
    }
}
