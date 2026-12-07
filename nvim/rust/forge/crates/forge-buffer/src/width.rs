use serde::{Deserialize, Serialize};
use unicode_segmentation::UnicodeSegmentation;
use unicode_width::UnicodeWidthStr;

use crate::ContractError;
use crate::text::BufferText;

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum AmbiguousWidth {
    #[default]
    Single,
    Double,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct CellWidthRange {
    pub first: u32,
    pub last: u32,
    pub cells: usize,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct WidthProfile {
    pub columns: usize,
    pub tabstop: usize,
    #[serde(default)]
    pub variable_tabstop: Vec<usize>,
    #[serde(default)]
    pub ambiguous: AmbiguousWidth,
    #[serde(default)]
    pub cell_width: Vec<CellWidthRange>,
}

/// Borrow display rules for one effective layout width.
#[derive(Clone, Copy)]
pub struct LayoutWidth<'profile> {
    profile: &'profile WidthProfile,
    columns: usize,
}

/// The visible prefix of a physical row under a fixed display width.
pub struct WrappedRowPreview {
    /// End byte of the preview, including any excluded leading source columns.
    pub end: usize,
    /// Display rows consumed by the preview.
    pub rows: usize,
    /// Whether the physical row has bytes beyond the retained prefix.
    pub more: bool,
    /// Whether the boundary survives further appends to the same physical row.
    pub stable: bool,
}

impl Default for WidthProfile {
    fn default() -> Self {
        Self {
            columns: 80,
            tabstop: 8,
            variable_tabstop: Vec::new(),
            ambiguous: AmbiguousWidth::Single,
            cell_width: Vec::new(),
        }
    }
}

impl WidthProfile {
    /// Measure the visible text using the viewport's columns and display rules.
    pub fn clip_plain(&self, text: &str, ellipsis: &str) -> Result<String, ContractError> {
        LayoutWidth::from(self).clip_plain(text, ellipsis)
    }

    /// Measure the retained bytes and display rows of a word-wrapped preview.
    pub fn wrapped_prefix(
        &self,
        text: &str,
        rows: usize,
        continuation_indent: usize,
    ) -> Result<(usize, usize), ContractError> {
        let (bytes, display_rows, _) =
            LayoutWidth::from(self).measure_wrapped_prefix(text, rows, continuation_indent)?;
        Ok((bytes, display_rows))
    }

    /// Measure a row preview from its source fragments with enough lookahead to fix the boundary.
    pub fn wrapped_row_preview(
        &self,
        text: &BufferText,
        row: usize,
        skip: usize,
        rows: usize,
    ) -> Result<WrappedRowPreview, ContractError> {
        LayoutWidth::from(self).wrapped_row_preview(text, row, skip, rows)
    }

    /// Wrap literal text with the viewport's columns and display rules.
    pub fn wrap_plain(
        &self,
        text: &str,
        continuation_indent_cells: usize,
    ) -> Result<Vec<String>, ContractError> {
        LayoutWidth::from(self).wrap_plain(text, continuation_indent_cells)
    }
}

impl<'profile> From<&'profile WidthProfile> for LayoutWidth<'profile> {
    fn from(profile: &'profile WidthProfile) -> Self {
        Self {
            profile,
            columns: profile.columns,
        }
    }
}

impl LayoutWidth<'_> {
    /// Get the columns available to this layout.
    pub fn columns(self) -> usize {
        self.columns
    }

    /// Subtract an enclosing margin while leaving at least one column for the content.
    pub fn inset(mut self, columns: usize) -> Self {
        self.columns = self.columns.saturating_sub(columns).max(1);
        self
    }

    /// Validate the effective columns and their shared display rules.
    pub fn validate(self) -> Result<(), ContractError> {
        self.profile.validate_columns(self.columns)
    }

    /// Measure display cells using the same tab stops and character widths as the layout.
    pub fn cells(self, text: &str, start_column: usize) -> Result<usize, ContractError> {
        self.validate()?;
        self.profile.measure_cells(text, start_column)
    }

    /// Fits a literal line to the viewport, marking omitted text with the supplied ellipsis.
    /// Grapheme clusters and tab widths follow this profile. The caller retains the full source.
    pub fn clip_plain(&self, text: &str, ellipsis: &str) -> Result<String, ContractError> {
        self.validate()?;
        if text.contains(['\r', '\n', '\0']) || ellipsis.contains(['\r', '\n', '\0']) {
            return Err(ContractError("clipped preview requires one text row"));
        }
        let mut suffix_end = 0;
        let mut suffix_cells = 0;
        for (offset, cluster) in ellipsis.grapheme_indices(true) {
            let cells = self.cells(cluster, suffix_cells)?;
            if suffix_cells + cells > self.columns {
                break;
            }
            suffix_cells += cells;
            suffix_end = offset + cluster.len();
        }
        let suffix = &ellipsis[..suffix_end];
        let mut column = 0;
        let mut suffix_offset = 0;
        for (offset, cluster) in text.grapheme_indices(true) {
            let cells = self.cells(cluster, column)?;
            if column + cells > self.columns {
                return Ok(if suffix_cells <= self.columns {
                    format!("{}{suffix}", text[..suffix_offset].trim_end())
                } else {
                    String::new()
                });
            }
            column += cells;
            if suffix_cells <= self.columns.saturating_sub(column) {
                suffix_offset = offset + cluster.len();
            }
        }
        Ok(text.to_owned())
    }

    /// Fit a slash-delimited path, preserving its longest whole-component suffix.
    ///
    /// If the filename alone is too wide, keep its final graphemes instead.
    /// Reject tabs, line breaks, and NUL, which must be escaped by the caller.
    pub fn clip_path_tail(&self, path: &str) -> Result<String, ContractError> {
        self.validate()?;
        if path.contains(['\t', '\r', '\n', '\0']) {
            return Err(ContractError(
                "clipped path requires escaped control characters",
            ));
        }
        let cells = |text| self.profile.measure_cells(text, 0);
        let path_cells = cells(path)?;
        if path_cells <= self.columns {
            return Ok(path.to_owned());
        }
        let marker_cells = cells("…")?;
        if marker_cells > self.columns {
            return Ok(String::new());
        }
        let mut removed_cells = 0;
        let mut filename = path;
        let prefix_cells = cells("…/")?;
        for component in path.split_inclusive('/') {
            if !component.ends_with('/') {
                break;
            }
            filename = &filename[component.len()..];
            removed_cells += cells(component)?;
            if prefix_cells + path_cells.saturating_sub(removed_cells) <= self.columns {
                return Ok(format!("…/{filename}"));
            }
        }
        if cells(filename)? <= self.columns {
            return Ok(filename.to_owned());
        }
        let mut width = marker_cells;
        let mut start = filename.len();
        for (index, grapheme) in filename.grapheme_indices(true).rev() {
            width += cells(grapheme)?;
            if width > self.columns {
                break;
            }
            start = index;
        }
        Ok(format!("…{}", &filename[start..]))
    }

    /// Measure a row preview from its source fragments with enough lookahead to fix the boundary.
    pub fn wrapped_row_preview(
        &self,
        text: &BufferText,
        row: usize,
        skip: usize,
        rows: usize,
    ) -> Result<WrappedRowPreview, ContractError> {
        let length = text
            .row_byte_count(row)
            .ok_or(ContractError("preview row is outside text"))?;
        if text.row_boundary(row, skip) != Some(true) {
            return Err(ContractError(
                "preview starts outside the row or splits UTF-8",
            ));
        }
        let remaining = length - skip;
        // Grow the sample until the measurement proves that the unseen suffix cannot
        // alter it. An unfinished premeasured word may require the complete row.
        let mut sample = self.columns.saturating_mul(rows).max(1).min(remaining);
        loop {
            let mut end = skip + sample;
            while text.row_boundary(row, end) != Some(true) {
                end -= 1;
            }
            let prefix = text
                .row_prefix(row, end)
                .expect("validated sample boundary");
            let prefix = &prefix[skip..];
            let indentation_end = prefix.len() - prefix.trim_start().len();
            let indentation = self.cells(&prefix[..indentation_end], 0)?;
            let (retained, used, sealed) = self.measure_wrapped_prefix(
                prefix,
                rows,
                indentation.min(self.columns.saturating_sub(20)),
            )?;
            let stable = sealed && indentation_end < prefix.len();
            if end == length || stable {
                let end = skip + retained;
                return Ok(WrappedRowPreview {
                    end,
                    rows: used,
                    more: end < length,
                    stable,
                });
            }
            sample = sample.saturating_mul(2).min(remaining);
        }
    }

    fn measure_wrapped_prefix(
        &self,
        text: &str,
        rows: usize,
        continuation_indent: usize,
    ) -> Result<(usize, usize, bool), ContractError> {
        self.validate()?;
        if text.contains(['\n', '\0']) {
            return Err(ContractError("wrapped preview requires one text row"));
        }
        if rows == 0 {
            return Ok((0, 0, true));
        }
        let indent = continuation_indent.min(self.columns.saturating_sub(1));
        let mut display_rows = 1;
        let mut column = 0;
        let mut offset = 0;
        for part in text.split_inclusive(char::is_whitespace) {
            let base = if display_rows == 1 { 0 } else { indent };
            let premeasure = column > base;
            let complete = part.ends_with(char::is_whitespace);
            if premeasure && column + self.cells(part, column)? > self.columns {
                if display_rows == rows {
                    return Ok((offset, display_rows, complete));
                }
                display_rows += 1;
                column = indent;
            }
            for (index, cluster) in part.grapheme_indices(true) {
                let cells = self.cells(cluster, column)?;
                let base = if display_rows == 1 { 0 } else { indent };
                if column > base && column + cells > self.columns {
                    if display_rows == rows {
                        // Future bytes can change an unfinished word's width or its
                        // final grapheme. A known following character seals this grapheme.
                        let stable =
                            complete || (!premeasure && index + cluster.len() < part.len());
                        return Ok((offset, display_rows, stable));
                    }
                    display_rows += 1;
                    column = indent;
                }
                column += self.cells(cluster, column)?;
                offset += cluster.len();
            }
        }
        Ok((offset, display_rows, false))
    }

    /// Wraps literal presentation text without interpreting Markdown punctuation.
    pub fn wrap_plain(
        &self,
        text: &str,
        continuation_indent_cells: usize,
    ) -> Result<Vec<String>, ContractError> {
        self.validate()?;
        if continuation_indent_cells >= self.columns || text.contains('\0') {
            return Err(ContractError("invalid plain text indentation or NUL"));
        }
        let indentation = " ".repeat(continuation_indent_cells);
        let mut rows = vec![String::new()];
        for (line, physical) in text.split('\n').enumerate() {
            if line > 0 {
                rows.push(indentation.clone());
            }
            for part in physical.split_inclusive(char::is_whitespace) {
                let current = rows.last().unwrap();
                let prefix = if rows.len() == 1 {
                    0
                } else {
                    indentation.len()
                };
                if current.len() > prefix
                    && self.cells(&format!("{current}{part}"), 0)? > self.columns
                {
                    rows.push(indentation.clone());
                }
                if self.cells(&format!("{}{part}", rows.last().unwrap()), 0)? <= self.columns {
                    rows.last_mut().unwrap().push_str(part);
                    continue;
                }
                for cluster in part.graphemes(true) {
                    let current = rows.last().unwrap();
                    let prefix = if rows.len() == 1 {
                        0
                    } else {
                        indentation.len()
                    };
                    if current.len() > prefix
                        && self.cells(&format!("{current}{cluster}"), 0)? > self.columns
                    {
                        rows.push(indentation.clone());
                    }
                    rows.last_mut().unwrap().push_str(cluster);
                }
            }
        }
        Ok(rows)
    }
}

impl WidthProfile {
    pub fn validate(&self) -> Result<(), ContractError> {
        self.validate_columns(self.columns)
    }

    fn validate_columns(&self, columns: usize) -> Result<(), ContractError> {
        if columns == 0 || self.tabstop == 0 || self.variable_tabstop.contains(&0) {
            return Err(ContractError("columns and tab stops must be positive"));
        }
        let mut previous = None;
        for range in &self.cell_width {
            if range.first > range.last
                || range.last > 0x10ffff
                || !(1..=2).contains(&range.cells)
                || previous.is_some_and(|last| range.first <= last)
            {
                return Err(ContractError(
                    "cell width ranges must be ordered and disjoint",
                ));
            }
            previous = Some(range.last);
        }
        Ok(())
    }

    pub fn cells(&self, text: &str, start_column: usize) -> Result<usize, ContractError> {
        self.validate()?;
        self.measure_cells(text, start_column)
    }

    fn measure_cells(&self, text: &str, start_column: usize) -> Result<usize, ContractError> {
        if text.contains('\n') {
            return Err(ContractError("display width requires one physical row"));
        }
        let mut column = start_column;
        let mut segment_start = 0;
        let plain = |value: &str, leading: bool| {
            let width = match self.ambiguous {
                AmbiguousWidth::Single => value.width(),
                AmbiguousWidth::Double => value.width_cjk(),
            };
            if !value.is_empty() && leading {
                width.max(1)
            } else {
                width
            }
        };
        for (offset, character) in text.char_indices() {
            let codepoint = u32::from(character);
            let index = self
                .cell_width
                .partition_point(|range| range.last < codepoint);
            let custom = self
                .cell_width
                .get(index)
                .filter(|range| range.first <= codepoint);
            if character == '\t' || character.is_control() || custom.is_some() {
                column = column
                    .checked_add(plain(&text[segment_start..offset], segment_start == 0))
                    .ok_or(ContractError("display width overflow"))?;
                let width = if character == '\t' {
                    self.tab_cells(column)
                } else if let Some(range) = custom {
                    range.cells
                } else if character as u32 <= 0x7f {
                    2
                } else {
                    4
                };
                column = column
                    .checked_add(width)
                    .ok_or(ContractError("display width overflow"))?;
                segment_start = offset + character.len_utf8();
            }
        }
        column = column
            .checked_add(plain(&text[segment_start..], segment_start == 0))
            .ok_or(ContractError("display width overflow"))?;
        Ok(column - start_column)
    }

    fn tab_cells(&self, column: usize) -> usize {
        let mut remaining = column;
        for width in &self.variable_tabstop {
            if *width > remaining {
                return *width - remaining;
            }
            remaining -= width;
        }
        let width = self
            .variable_tabstop
            .last()
            .copied()
            .unwrap_or(self.tabstop);
        width - remaining % width
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn clip_path_tail_keeps_nearest_directories() -> Result<(), ContractError> {
        let path = "packages/core/src/layers/ParquetLayer.spec.ts";
        for (columns, input, expected) in [
            (60, path, path),
            (34, path, "…/src/layers/ParquetLayer.spec.ts"),
            (15, path, "…tLayer.spec.ts"),
            (8, "src/👩‍💻界.spec", "…界.spec"),
        ] {
            let profile = WidthProfile {
                columns,
                ..WidthProfile::default()
            };
            let width = LayoutWidth::from(&profile);
            assert_eq!(width.clip_path_tail(input)?, expected);
            assert!(width.cells(expected, 0)? <= columns);
        }
        Ok(())
    }

    #[test]
    fn layout_margin_keeps_custom_widths_and_tab_stops() -> Result<(), ContractError> {
        let profile = WidthProfile {
            columns: 8,
            variable_tabstop: vec![3, 5],
            ambiguous: AmbiguousWidth::Double,
            cell_width: vec![CellWidthRange {
                first: u32::from('x'),
                last: u32::from('x'),
                cells: 2,
            }],
            ..WidthProfile::default()
        };
        let layout = LayoutWidth::from(&profile).inset(3);
        assert_eq!(layout.columns(), 5);
        assert_eq!(layout.cells("\tx·", 0)?, 7);
        let narrowed = WidthProfile {
            columns: 5,
            ..profile.clone()
        };
        assert_eq!(
            layout.wrap_plain("\tx· example", 2)?,
            narrowed.wrap_plain("\tx· example", 2)?,
        );
        assert_eq!(layout.inset(usize::MAX).columns(), 1);
        assert_eq!(profile.columns, 8);
        Ok(())
    }

    #[test]
    fn wrapped_preview_seals_only_after_its_word_or_grapheme_is_complete()
    -> Result<(), ContractError> {
        let profile = WidthProfile {
            columns: 4,
            ..WidthProfile::default()
        };
        for (initial, deltas, stable) in [
            (
                "ab 👩",
                &["\u{200d}", "💻", " "][..],
                &[false, false, false, true][..],
            ),
            ("aaa❤", &["\u{fe0f}", "b"][..], &[false, false, true][..]),
        ] {
            let mut source = initial.to_owned();
            let mut text = BufferText::from_rows([initial])?;
            for (index, sealed) in stable.iter().copied().enumerate() {
                let preview = profile.wrapped_row_preview(&text, 0, 0, 1)?;
                assert_eq!(
                    (preview.end, preview.rows),
                    profile.wrapped_prefix(&source, 1, 0)?
                );
                assert_eq!(preview.stable, sealed, "{source:?}");
                if let Some(&delta) = deltas.get(index) {
                    text = text.append_to_last_row(BufferText::from_rows([delta])?)?;
                    source.push_str(delta);
                }
            }
        }
        Ok(())
    }
}
