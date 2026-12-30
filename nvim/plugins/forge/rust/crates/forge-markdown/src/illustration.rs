//! Place shared diff rows in Markdown without inventing context or repository
//! actions.
use {
  crate::markdown::{MarkdownCode, MarkdownCodeRow, RenderedMarkdown},
  forge_buffer::{
    ContractError,
    block::{BlockMetadata, Decoration, TextPosition, TextRange},
    text::BufferText,
  },
  forge_diff::{
    ChunkLimits, DisplayState, RowKind,
    comparison::{DiffOptions, Input},
    engine::DiffEngine,
    source::{Document, DocumentPair, PairId},
  },
  forge_diff_view::{
    cursor::DisplayCursor,
    fragment::{decorate_change, line_numbers},
    presentation::RowChange,
  },
  forge_syntax::{syntax::SyntaxLanguage, workers::WorkBudget},
  std::collections::{BTreeMap, BTreeSet},
};

#[derive(Default)]
struct Placement {
  hidden: BTreeSet<usize>,
  modified: BTreeMap<usize, usize>,
}

impl Placement {
  fn finish(self, rendered: &mut RenderedMarkdown) -> Result<(), ContractError> {
    if self.hidden.is_empty() && self.modified.is_empty() {
      return Ok(());
    }
    let mut offset = Vec::with_capacity(rendered.block.text.row_count() + 1);
    let mut rows = Vec::new();
    for (index, text) in rendered.block.text.rows().enumerate() {
      offset.push(rows.len());
      if self.hidden.contains(&index) {
        continue;
      }
      let mut text = text.to_owned();
      if let Some(&column) = self.modified.get(&index) {
        text.replace_range(column..column + 1, "~");
      }
      rows.push(text);
    }
    offset.push(rows.len());
    let text = BufferText::from_rows(rows)?;
    crate::suggestion::remap_rows(
      rendered,
      text,
      |row| self.hidden.contains(&row),
      |row| {
        offset
          .get(row)
          .copied()
          .unwrap_or(row.saturating_sub(self.hidden.len()))
      },
    );
    Ok(())
  }
}

/// Render populated fences, leaving empty repository links for the resolver.
pub fn render_fences(rendered: &mut RenderedMarkdown) -> Result<(), ContractError> {
  let mut placement = Placement::default();
  let mut syntax = Vec::new();
  for code in &mut rendered.code {
    if code.language == "diff" || code.language.starts_with("diff:") {
      render_fence(&mut rendered.block.metadata, code, &mut syntax, &mut placement)?;
    }
  }
  rendered.code.extend(syntax);
  placement.finish(rendered)
}

/// Embed a newly resolved link without processing earlier fences twice.
pub fn embed(rendered: &mut RenderedMarkdown, mut code: MarkdownCode) -> Result<(), ContractError> {
  let mut placement = Placement::default();
  render_fence(&mut rendered.block.metadata, &mut code, &mut rendered.code, &mut placement)?;
  rendered.code.push(code);
  placement.finish(rendered)
}

fn render_fence(
  metadata: &mut BlockMetadata,
  code: &mut MarkdownCode,
  syntax: &mut Vec<MarkdownCode>,
  placement: &mut Placement,
) -> Result<(), ContractError> {
  let language = code
    .language
    .strip_prefix("diff:")
    .and_then(SyntaxLanguage::from_name);
  let mut sides = [Vec::new(), Vec::new()];
  let mut in_hunk = false;
  let mut start = 0;
  let mut numbers = vec![[None, None]; code.row.len()];
  for index in 0..=code.row.len() {
    let line = code.row.get(index).map_or("", |row| row.text.as_str());
    let text = if in_hunk { line } else { line.trim_start() };
    let header = text.starts_with("@@ ")
      || (!in_hunk && (text.starts_with("--- ") || text.starts_with("+++ ")));
    if !header && text.starts_with(['-', '+']) {
      continue;
    }
    if start < index {
      render_run(
        metadata,
        &mut code.row[start..index],
        &mut numbers[start..index],
        language,
        placement,
        &mut sides,
      )?;
    }
    start = index + 1;
    let Some(row) = code.row.get(index)
    else {
      break;
    };
    if header {
      in_hunk = row.text.starts_with("@@ ");
      if in_hunk {
        let body = &code.row[index..];
        let patch = body
          .iter()
          .take(1)
          .chain(
            body
              .iter()
              .skip(1)
              .take_while(|line| !line.text.starts_with("@@ ")),
          )
          .map(|line| line.text.as_str())
          .collect::<Vec<_>>()
          .join("\n");
        if let Ok(hunk) = forge_diff::patch::PatchHunk::parse_at_header(&patch) {
          let mut at = index + 1;
          for line in hunk.row {
            numbers[at] = [line.old_line(), line.new_line()].map(|n| n.map(|n| n + 1));
            at += 1 + usize::from(line.no_newline);
          }
        }
      }
      mark(&mut metadata.decoration, row.position, row.text.len(), "ForgeHunkBoundary", 100);
    }
    else if row.text != "\\ No newline at end of file" {
      let mut context = row.clone();
      if in_hunk && context.text.starts_with(' ') {
        context.position.column += 1;
        context.text.remove(0);
      }
      for side in &mut sides {
        side.push(context.clone());
      }
    }
  }
  for (row, lines) in code.row.iter().zip(numbers) {
    if lines == [None, None] || placement.hidden.contains(&row.position.row) {
      continue;
    }
    let change = match row.text.as_bytes().first() {
      Some(b'~') => RowChange::Modified,
      Some(b'-') => RowChange::Removed,
      Some(b'+') => RowChange::Added,
      _ => RowChange::Context,
    };
    metadata.gutter.push(line_numbers(row.position, change, lines));
  }
  if let Some(language) = language {
    for row in sides {
      if !row.is_empty() {
        syntax.push(MarkdownCode {
          language: language.name().into(),
          row,
        });
      }
    }
  }
  Ok(())
}

fn render_run(
  metadata: &mut BlockMetadata,
  rows: &mut [MarkdownCodeRow],
  numbers: &mut [[Option<usize>; 2]],
  language: Option<SyntaxLanguage>,
  placement: &mut Placement,
  sides: &mut [Vec<MarkdownCodeRow>; 2],
) -> Result<(), ContractError> {
  let mut source = [String::new(), String::new()];
  let mut indices = [Vec::new(), Vec::new()];
  for (index, row) in rows.iter().enumerate() {
    let signed = row.text.trim_start();
    let side = usize::from(signed.starts_with('+'));
    indices[side].push(index);
    let text = &signed[1..];
    source[side].push_str(text);
    source[side].push('\n');
    if language.is_some() {
      let mut position = row.position;
      position.column += row.text.len() - text.len();
      sides[side].push(MarkdownCodeRow {
        position,
        text: text.to_owned(),
      });
    }
  }
  let budget = WorkBudget::new(None);
  let [old, new] = source.map(|text| {
    Document::from_text(text, language).map_err(|_| ContractError("invalid Markdown diff fragment"))
  });
  let (old, new) = (old?, new?);
  let input = Input::Documents(DocumentPair::Both(&old, &new), DiffOptions::default());
  let analysis = DiffEngine::analyze_inline(input, &budget)
    .map_err(|_| ContractError("Markdown diff analysis failed"))?
    .handle(PairId(0))
    .ok_or(ContractError("missing Markdown diff analysis"))?;
  let mut cursor = DisplayCursor::new(analysis, 0);
  cursor.enable_inline_replacements();
  loop {
    let chunk = cursor.next_rows(ChunkLimits::MAX);
    for display in chunk.rows {
      let index = match display.kind() {
        RowKind::Added => indices[1][display.new_coordinate().unwrap().line],
        RowKind::Removed => indices[0][display.old_coordinate().unwrap().line],
        RowKind::Context => continue,
      };
      let row = &rows[index];
      let sign = row.text.len() - row.text.trim_start().len();
      let mut position = row.position;
      position.column += sign;
      let change = if let Some(old) = display.old_coordinate()
        && display.new_coordinate().is_some()
      {
        let removed = indices[0][old.line];
        placement.hidden.insert(rows[removed].position.row);
        placement.modified.insert(position.row, position.column);
        numbers[index][0] = numbers[removed][0];
        rows[index].text.replace_range(sign..sign + 1, "~");
        RowChange::Modified
      }
      else {
        display.kind().into()
      };
      let group = cursor
        .group(display.group_index)
        .ok_or(ContractError("missing fragment group"))?;
      let mut end = rows[index].position;
      end.column += rows[index].text.len();
      decorate_change(
        metadata,
        &display,
        group,
        TextRange { start: rows[index].position, end },
        position,
        change,
      )?;
    }
    if chunk.state == DisplayState::Complete {
      break;
    }
  }
  Ok(())
}

fn mark(
  output: &mut Vec<Decoration>,
  start: TextPosition,
  len: usize,
  capture: &str,
  priority: u16,
) {
  let mut end = start;
  end.column += len;
  output.push(Decoration {
    range: TextRange { start, end },
    capture: capture.into(),
    priority,
  });
}
