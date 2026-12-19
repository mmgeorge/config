(section (atx_heading heading_content: (_) @unit.name)) @unit.object
(list) @unit.sequence
(list_item) @unit.field
(fenced_code_block
  (fenced_code_block_delimiter)
  (code_fence_content) @text.code
  (fenced_code_block_delimiter)) @unit.expression
(paragraph) @text.prose
(atx_heading) @text.heading
(pipe_table) @unit.sequence
(pipe_table_header) @text.header
(pipe_table_row) @text.row
(pipe_table_cell) @text.cell
