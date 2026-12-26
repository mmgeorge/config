use crate::error::{Context, Result, ensure};

/// Replace selected tokens at one-based lines and zero-based byte columns.
/// Reject changed text, invalid UTF-8 boundaries, and overlapping edits.
pub(crate) fn replace_tokens(
    source: &str,
    positions: impl IntoIterator<Item = (u32, u32)>,
    expected: &str,
    replacement: &str,
) -> Result<String> {
    let mut lines = vec![0];
    lines.extend(
        source
            .bytes()
            .enumerate()
            .filter_map(|(offset, byte)| (byte == b'\n').then_some(offset + 1)),
    );
    let mut ranges = positions
        .into_iter()
        .map(|(line, column)| {
            let line = line
                .checked_sub(1)
                .context("source line must be positive")?;
            let start = lines
                .get(line as usize)
                .context("source line is unavailable")?
                .checked_add(column as usize)
                .context("source column is outside the snapshot")?;
            let end = start
                .checked_add(expected.len())
                .context("source range is outside the snapshot")?;
            Ok(start..end)
        })
        .collect::<Result<Vec<_>>>()?;
    ranges.sort_unstable_by_key(|range| range.start);

    let mut output = String::with_capacity(source.len());
    let mut cursor = 0;
    for range in ranges {
        ensure!(range.start >= cursor, "source edits overlap");
        let selected = source
            .get(range.clone())
            .context("source range is not valid UTF-8")?;
        ensure!(selected == expected, "source token changed");
        output.push_str(&source[cursor..range.start]);
        output.push_str(replacement);
        cursor = range.end;
    }
    output.push_str(&source[cursor..]);
    Ok(output)
}
