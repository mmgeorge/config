-- Unit tests for `forge.decorations` (decorations.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer_support = dofile("nvim/lua/forge/tests/support/buffer.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["markdown_heading_background_stays_at_block_width"] = function()
  local buffer = require("forge.buffer")
  local source = "見出し"
  local heading = {
    range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #source } },
    capture = "RenderMarkdownH2Bg", priority = 90,
  }
  local session = buffer.open("markdown-heading")
  MiniTest.finally(function() pcall(buffer.close, session) end)
  local block = { id = "heading", text = { source }, metadata = {
    decoration = { heading }, target = {}, editable_region = {},
  } }
  eq(buffer.apply_snapshot(session, { document = session.document, revision = 0, block = { block } }).kind, "Applied")
  local marks = vim.api.nvim_buf_get_extmarks(session.buffer, session.namespace, 0, -1,
    { details = true, hl_name = true })
  local mark = assert(vim.iter(marks):find(function(candidate) return candidate[4].hl_group == heading.capture end))
  local options = mark[4]
  eq({ options.hl_group, options.end_col, options.hl_eol or false }, { heading.capture, #source, false })
  local padding_mark = assert(vim.iter(marks):find(function(candidate) return candidate[4].virt_text end))
  local padding_options = padding_mark[4]
  eq({ padding_mark[3], padding_options.virt_text_pos, padding_options.virt_text },
    { #source, "overlay", { { " ", heading.capture } } })

  local project = require("forge.decorations").project_row
  local projected, padding_projection = project(heading, 0, 10, #source, 2)
  assert(projected and padding_projection)
  eq({ projected.column, projected.options.end_col, padding_projection.column, padding_projection.options.virt_text },
    { 2, #source + 2, #source + 2, padding_options.virt_text })
  local _, no_padding = project(heading, 0, 10)
  eq(no_padding, nil)
  eq(buffer_support.lines(session.buffer), { source })

  local previous = vim.api.nvim_get_hl(0, { name = heading.capture })
  MiniTest.finally(function() pcall(vim.api.nvim_set_hl, 0, heading.capture, previous) end)
  vim.api.nvim_set_hl(0, heading.capture, { bg = "#003366" })
  vim.api.nvim_win_set_buf(0, session.buffer)
  vim.cmd.redraw()
  local position = vim.fn.screenpos(0, 1, 1)
  local padding = position.col + vim.fn.strdisplaywidth(source)
  local background = vim.fn.screenattr(position.row, position.col)
  eq(vim.fn.screenattr(position.row, padding), background)
  MiniTest.expect.no_equality(vim.fn.screenattr(position.row, padding + 1), background)
end

T["source_overlay"] = function()
  local original_provider = vim.api.nvim_set_decoration_provider
  local provider
  vim.api.nvim_set_decoration_provider = function(_, callbacks) provider = callbacks end
  local buffer = require("forge.buffer")
  vim.api.nvim_set_decoration_provider = original_provider
  local session = buffer.open("source-overlay")
  local source = { "- First", "+ 日本語", "1. Ordered" }
  local metadata = { target = {}, decoration = {}, editable_region = {}, source_overlay = {} }
  for row = 0, 1 do
    metadata.source_overlay[#metadata.source_overlay + 1] = {
      range = { start = { row = row, column = 0 }, ["end"] = { row = row, column = 1 } },
      text = "●", capture = "String", priority = 120,
    }
  end
  metadata.source_highlight = { {
    range = { start = { row = 1, column = 2 }, ["end"] = { row = 1, column = #source[2] } },
    capture = "RenderMarkdownCodeInline", priority = 4096,
  }, {
    range = { start = { row = 2, column = 0 }, ["end"] = { row = 3, column = 0 } },
    capture = "RenderMarkdownCode", priority = 4096,
  } }
  metadata.source_overlay[3] = {
    range = { start = { row = 2, column = #source[3] }, ["end"] = { row = 2, column = #source[3] } },
    text = " ", capture = "Title", priority = 4096,
  }
  metadata.source_overlay[4] = {
    range = { start = { row = 2, column = 0 }, ["end"] = { row = 2, column = 1 } },
    text = "json", capture = "RenderMarkdownCodeInfo:json", priority = 4097,
  }
  local snapshot = { document = session.document, revision = 0,
    block = { { id = "source", text = source, metadata = metadata } } }
  assert(buffer.apply_snapshot(session, snapshot).kind == "Applied")
  vim.api.nvim_set_current_buf(session.buffer)
  vim.wo.conceallevel, vim.wo.concealcursor = 3, ""
  local original_extmark = vim.api.nvim_buf_set_extmark
  local emitted = {}
  vim.api.nvim_buf_set_extmark = function(_, _, row, column, options)
    emitted[#emitted + 1] = { row = row, column = column, options = options }
  end
  local window = vim.api.nvim_get_current_win()
  provider.on_line(nil, window, session.buffer, 0)
  assert(#emitted == 0, "cursor row hid literal source")
  provider.on_line(nil, window, session.buffer, 1)
  assert(#emitted == 2 and emitted[2].row == 1 and emitted[2].column == 0)
  assert(emitted[1].options.hl_group == "RenderMarkdownCodeInline" and emitted[1].options.priority == 4096)
  assert(emitted[2].options.virt_text[1][1] == "●" and emitted[2].options.ephemeral)
  vim.wo.concealcursor = "n"
  provider.on_line(nil, window, session.buffer, 0)
  assert(#emitted == 3, "concealcursor policy was ignored")
  vim.wo.conceallevel = 0
  provider.on_line(nil, window, session.buffer, 1)
  assert(#emitted == 3, "disabled source formatting emitted decorations")
  vim.wo.conceallevel, vim.wo.concealcursor = 3, ""
  vim.cmd("normal! Vj")
  provider.on_line(nil, window, session.buffer, 0)
  provider.on_line(nil, window, session.buffer, 1)
  assert(#emitted == 3, "visual selection hid literal source")
  vim.cmd("normal! \27")
  provider.on_line(nil, window, session.buffer, 2)
  assert(#emitted == 6 and emitted[4].options.hl_eol == true, "code background did not reach the window edge")
  assert(emitted[5].column == #source[3], "end-of-line source padding was lost")
  assert(emitted[6].options.virt_text[1][1] == " " and emitted[6].options.virt_text[2][1] == "json",
    "code information did not resolve into icon and language chunks")
  eq(buffer_support.lines(session.buffer), source)
  vim.api.nvim_buf_set_extmark = original_extmark
  local invalid = vim.deepcopy(snapshot)
  invalid.revision = 1
  invalid.block[1].metadata.source_overlay[2].range.start.column = 3
  invalid.block[1].metadata.source_overlay[2].range["end"].column = 4
  assert(buffer.apply_snapshot(session, invalid).kind == "Desynchronized", "overlay accepted split UTF-8")
  eq(buffer_support.lines(session.buffer), source)
  buffer.close(session)
end

return T
