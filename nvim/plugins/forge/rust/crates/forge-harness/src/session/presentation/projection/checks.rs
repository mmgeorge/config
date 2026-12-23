use super::*;
use forge_transcript::checks::{
    CheckAction, CheckRows, rows,
    summary::{CheckLeaf, LeafResult},
};

impl CheckRows for TimelineRenderer<'_> {
    type Group = Section;

    fn display_cells(&self, text: &str) -> usize {
        self.content_width()
            .cells(text, 0)
            .unwrap_or_else(|_| text.chars().count())
    }

    /// Renders one execution with compact status and lazily expanded diagnostics.
    fn check_leaf(
        &mut self,
        leaf: &CheckLeaf<'_>,
        label: &str,
    ) -> forge_transcript::error::Result<()> {
        let check = leaf.check;
        let call_id = match leaf.result {
            LeafResult::Case(case) => self.display.test_case(&check.id, &case.id),
            LeafResult::NotFound(id) => self.display.test_case(&check.id, id),
            LeafResult::Command => self.display.check(&check.id),
        };
        let expanded = self.expansion.get(&format!("{call_id}:tool")).copied() == Some(true);
        let limit = self
            .tool_limit
            .get(&format!("{call_id}:tool"))
            .copied()
            .unwrap_or(super::super::tool::INITIAL_INLINE_BYTES);
        let width = self.content_width();
        let renderer = TranscriptRenderer::new(width)?;
        let start = self.block.len();
        let (heading, output) =
            renderer.check_output(leaf, label, call_id, self.now_ms, expanded)?;
        self.push(heading)?;
        self.action.insert(
            TargetId(format!("{call_id}:tool")),
            TranscriptAction::Tool { call_id },
        );
        if expanded {
            for chunk in 0..output.inline_prefix_chunks(limit)? {
                let block = renderer.tool_body(&call_id, &output, true, chunk)?;
                for target in &block.metadata.target {
                    self.action
                        .insert(target.id.clone(), TranscriptAction::Tool { call_id });
                }
                self.push(block)?;
            }
            self.push(renderer.tool_hidden(&call_id, &output, true)?)?;
        } else {
            for suffix in ["preview", "hidden"] {
                self.push(BufferBlock {
                    id: BlockId(format!("{call_id}:{suffix}")),
                    text: Default::default(),
                    metadata: Default::default(),
                })?;
            }
        }
        rows::details(self, call_id, leaf)?;
        self.fold(start, &format!("{call_id}:tool"), true, NodeKind::Tool);
        if let Some(node) = &mut self.block[start].metadata.node {
            node.more = expanded && output.inline_prefix_chunks(limit)? < output.inline_chunks()?;
        }
        self.tool.insert(call_id, output);
        Ok(())
    }

    fn item_key(check: &str, item: &str) -> serde_json::Result<String> {
        forge_plan::digest_serialized(&(check, item))
    }

    fn source_key(source: &[u8]) -> String {
        crate::session::planning::digest(source)
    }

    fn check_run_heading(
        &mut self,
        id: &str,
        heading: forge_transcript::heading::HeadingText,
    ) -> forge_transcript::error::Result<()> {
        let width = self.content_width();
        self.check_row(id, &heading.text, None)?;
        heading.decorate(
            self.block.last_mut().expect("check row has a heading"),
            width,
        );
        Ok(())
    }

    fn check_row(
        &mut self,
        id: &str,
        text: &str,
        action: Option<CheckAction>,
    ) -> forge_transcript::error::Result<()> {
        let action = action.map(|action| match action {
            CheckAction::File {
                mut path,
                line,
                column,
            } => {
                if let Some(root) = &self.check_source_root
                    && std::path::Path::new(&path).is_relative()
                {
                    path = root.join(path).to_string_lossy().into_owned();
                }
                TranscriptAction::File { path, line, column }
            }
        });
        self.literal(id, text, action)?;
        if id.contains(":run:")
            && (!id.contains(":diagnostics:")
                || matches!(
                    id.rsplit(':').next(),
                    Some("Error" | "Warning" | "Info" | "Hint")
                ))
        {
            let block = self.block.last_mut().expect("literal created a block");
            let mut markers = Vec::new();
            for (row, line) in block.text.wire_rows().into_iter().enumerate() {
                for (column, marker) in line.char_indices() {
                    let capture = match marker {
                        '' => "ForgeDiagnosticError",
                        '' => "ForgeDiagnosticWarning",
                        '' => "ForgeDiagnosticInfo",
                        '󰌵' => "ForgeDiagnosticHint",
                        _ => continue,
                    };
                    let after = column + marker.len_utf8();
                    let count = line[after..]
                        .trim_start_matches(' ')
                        .split_whitespace()
                        .next()
                        .unwrap_or_default();
                    let end = if count.starts_with(|ch: char| ch.is_ascii_digit()) {
                        line[after..].find(count).unwrap_or_default() + after + count.len()
                    } else {
                        after
                    };
                    markers.push(Decoration {
                        range: TextRange {
                            start: TextPosition { row, column },
                            end: TextPosition { row, column: end },
                        },
                        capture: capture.into(),
                        priority: 120,
                    });
                }
            }
            block.metadata.decoration.extend(markers);
        }
        Ok(())
    }

    fn begin_group(&mut self, indent: usize) -> Self::Group {
        self.begin_section(indent)
    }

    fn finish_group(&mut self, group: Self::Group, id: &str, closed: bool) {
        self.finish_section(group, id, closed);
    }
}

impl TimelineRenderer<'_> {
    pub(super) fn checks(
        &mut self,
        run: &crate::session::checks::CheckRun,
        separate: bool,
        summary: Option<&str>,
    ) -> Result<()> {
        crate::error::ensure!(
            run.state != crate::session::checks::CheckState::Running,
            "active checks belong to session status"
        );
        if separate && self.leading_separator {
            self.literal(&format!("{}:separator", run.id), "", None)?;
        }
        let heading = summary.map_or_else(|| rows::heading(run), str::to_owned);
        self.literal(&format!("{}:checks", run.id), &heading, None)?;
        let checks = self.begin_section(2);
        if summary.is_none()
            && run
                .context
                .as_ref()
                .is_none_or(|context| context.trigger == "Plan execution")
        {
            self.literal(
                &format!("{}:declarations", run.id),
                &format!(
                    "Declarations · {}",
                    if run.progress.conforms() {
                        "match"
                    } else {
                        "differ"
                    }
                ),
                None,
            )?;
            let declarations = self.begin_section(2);
            for (index, finding) in run.progress.findings().iter().enumerate() {
                self.literal(&format!("{}:finding:{index}", run.id), finding, None)?;
            }
            for (index, change) in run.progress.declaration_changes.iter().enumerate() {
                self.diff(
                    &format!("{}:declaration:{index}", run.id),
                    &change.name,
                    &change.diff,
                    "",
                    Some((&change.path, &change.name)),
                    None,
                )?;
            }
            self.finish_section(declarations, &format!("{}:declarations", run.id), true);
        }
        let now_ms = self.now_ms;
        let root = std::path::Path::new(&run.workspace);
        self.check_source_root = root.is_absolute().then(|| root.to_owned());
        let categories = rows::categories(self, run, now_ms);
        self.check_source_root = None;
        categories?;
        self.finish_section(checks, &format!("{}:checks", run.id), true);
        Ok(())
    }
}
