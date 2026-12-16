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

fn classify(source: &HighlightedSource, row: usize) -> Kind {
    let Some(text) = source.source_row(row).map(str::trim) else {
        return Kind::Other;
    };
    if crate::source_filter::is_import_row(source, row) {
        return Kind::Import;
    }
    if text.is_empty() {
        return Kind::Blank;
    }
    if text.starts_with("//")
        && source
            .captures_intersecting_rows(row, row + 1)
            .any(|capture| capture.name.starts_with("comment") && capture.range.start.row == row)
    {
        let body = text[2..].trim();
        return if body.starts_with("---") && body.bytes().all(|b| b == b'-') {
            Kind::Rule
        } else if body.is_empty() {
            Kind::EmptyComment
        } else {
            Kind::Comment
        };
    }
    Kind::Other
}

/// Classify one contiguous run of import and comment rows at a time.
#[derive(Default)]
pub(crate) struct OutlineRun {
    start: usize,
    kinds: Vec<Kind>,
}

impl OutlineRun {
    /// Get import visibility and decorative-banner suppression for a source row.
    pub(crate) fn flags(&mut self, source: &HighlightedSource, row: usize) -> (bool, bool) {
        if let Some(kind) = row.checked_sub(self.start).and_then(|i| self.kinds.get(i)) {
            return (*kind == Kind::Import, *kind == Kind::Rule);
        }
        if classify(source, row) == Kind::Other {
            return (false, false);
        }
        let mut start = row;
        while start > 0 && classify(source, start - 1) != Kind::Other {
            start -= 1
        }
        self.start = start;
        let kinds = &mut self.kinds;
        kinds.clear();
        kinds.extend(
            (start..)
                .map(|i| classify(source, i))
                .take_while(|&k| k != Kind::Other),
        );
        let mut i = 0;
        while i < kinds.len() {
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
                    kinds[i..=end].fill(Kind::Rule);
                    i = end + 1;
                    continue;
                }
                kinds[i] = Kind::Other;
            }
            if matches!(kinds[i], Kind::Comment | Kind::Import | Kind::Blank) {
                let run = kinds[i..]
                    .iter()
                    .take_while(|&&k| matches!(k, Kind::Import | Kind::Blank | Kind::Comment))
                    .count();
                if let Some(last) = kinds[i..i + run].iter().rposition(|&k| k == Kind::Import) {
                    kinds[i..=i + last].fill(Kind::Import);
                }
                i += run;
                continue;
            }
            i += 1;
        }
        let kind = kinds[row - start];
        (kind == Kind::Import, kind == Kind::Rule)
    }
}

/// Compact only source rows in the semantic outline. Full view retains every original line.
pub(crate) fn compact(
    mut blocks: Vec<BufferBlock>,
    old: Option<&HighlightedSource>,
    new: Option<&HighlightedSource>,
) -> Vec<BufferBlock> {
    let (mut before, mut after) = (OutlineRun::default(), OutlineRun::default());
    blocks.retain_mut(|block| {
        let Some(anchor) = &block.metadata.source_anchor else {
            return true;
        };
        if !block.metadata.section.is_empty() || block.text.row_count() != 1 {
            return true;
        }
        let flags = if let Some(range) = &anchor.after {
            new.map(|s| after.flags(s, range.start))
        } else {
            anchor
                .before
                .as_ref()
                .and_then(|range| old.map(|s| before.flags(s, range.start)))
        };
        let (import, banner) = flags.unwrap_or_default();
        block.metadata.import_row = import;
        !banner
    });
    blocks
}
