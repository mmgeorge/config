use forge_buffer::block::BufferBlock;
use forge_syntax::syntax::HighlightedSource;

#[derive(Clone, Copy, PartialEq)]
enum Kind {
    Import,
    Blank,
    Comment,
    EmptyComment,
    Rule,
    Other,
}

/// Compact only source rows in the semantic outline. Full view retains every original line.
pub(crate) fn compact(
    blocks: Vec<BufferBlock>,
    old: Option<&HighlightedSource>,
    new: Option<&HighlightedSource>,
) -> Vec<BufferBlock> {
    let classify = |block: &BufferBlock| {
        let anchor = block.metadata.source_anchor.as_ref()?;
        if !block.metadata.section.is_empty() || block.text.row_count() != 1 {
            return None;
        }
        let (source, row) = if let Some(after) = &anchor.after {
            (new?, after.start)
        } else {
            (old?, anchor.before.as_ref()?.start)
        };
        let text = block.text.row(0)?.trim();
        let outline = source.outline();
        let index = outline.import.partition_point(|range| range.end <= row);
        if outline
            .import
            .get(index)
            .is_some_and(|range| range.contains(&row))
        {
            return Some(Kind::Import);
        }
        if text.is_empty() {
            return Some(Kind::Blank);
        }
        if text.starts_with("//")
            && source
                .captures_intersecting_rows(row, row + 1)
                .any(|capture| {
                    capture.name.starts_with("comment") && capture.range.start.row == row
                })
        {
            let body = text[2..].trim();
            return Some(
                if body.starts_with("---") && body.bytes().all(|b| b == b'-') {
                    Kind::Rule
                } else if body.is_empty() {
                    Kind::EmptyComment
                } else {
                    Kind::Comment
                },
            );
        }
        None
    };
    let kinds = blocks
        .iter()
        .map(|block| classify(block).unwrap_or(Kind::Other))
        .collect::<Vec<_>>();
    let mut output = Vec::with_capacity(blocks.len());
    let mut iter = blocks.into_iter().enumerate().peekable();
    while let Some(&(i, _)) = iter.peek() {
        // A matched pair of comment rules encloses a section label. Never drop an
        // ordinary explanation, a lone rule, or a declaration's attached docs.
        if kinds[i] == Kind::Rule {
            let inner = kinds[i + 1..]
                .iter()
                .take_while(|&&kind| matches!(kind, Kind::Comment | Kind::EmptyComment))
                .count();
            let end = i + inner + 1;
            if inner > 0
                && kinds.get(end) == Some(&Kind::Rule)
                && kinds[i + 1..end]
                    .iter()
                    .filter(|&&kind| kind == Kind::Comment)
                    .count()
                    == 1
            {
                for _ in i..=end {
                    iter.next();
                }
                continue;
            }
        }
        if matches!(kinds[i], Kind::Comment | Kind::Import | Kind::Blank) {
            let run = kinds[i..]
                .iter()
                .take_while(|&&k| matches!(k, Kind::Import | Kind::Blank | Kind::Comment))
                .count();
            if let Some(last) = kinds[i..i + run].iter().rposition(|&k| k == Kind::Import) {
                for (_, mut row) in iter.by_ref().take(last + 1) {
                    row.metadata.import_row = true;
                    output.push(row);
                }
                continue;
            }
            output.extend(iter.by_ref().take(run).map(|(_, b)| b));
            continue;
        }
        output.push(iter.next().unwrap().1);
    }
    output
}
