-- Unit tests for `forge.description_markdown` (description_markdown.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

local SOURCE = { "## Heading", "- item", "plain" }

local function range(row, first, last)
  return { start = { row = row, column = first }, ["end"] = { row = row, column = last } }
end

-- A style reply for `rows`: a heading band and hidden marker on row 0 and a bullet overlay on row 1.
local function reply(generation, rows)
  return {
    generation = generation,
    block = { id = "description:test", text = rows, metadata = {
      source_highlight = { { range = range(0, 0, #rows[1]), capture = "RenderMarkdownH2Bg", priority = 4096 } },
      conceal = { { range = range(0, 0, 2), replacement = "", line = false, priority = 100 } },
      source_overlay = { { range = range(1, 0, 1), text = "●", capture = "RenderMarkdownBullet", priority = 120 } },
    } },
  }
end

-- Show a "Description:" header row followed by the body rows in the current window, with the
-- cursor on the header, and attach the renderer to the body rows.
local function attach(rows, reveal_cursor)
  local markdown = require("forge.description_markdown")
  local buffer = vim.api.nvim_create_buf(false, true)
  local lines = vim.list_extend({ "Description:" }, rows)
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, lines)
  vim.api.nvim_win_set_buf(0, buffer)
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
  local anchor = { start = { row = 1, column = 0 }, finish = { row = #rows, column = #rows[#rows] } }
  local editable = { native = { anchor = { body = anchor } } }
  local handle = markdown.attach({ buffer = buffer, editable = editable, region = "body",
    id = "description:test", reveal_cursor = reveal_cursor ~= false })
  MiniTest.finally(function() pcall(markdown.detach, handle) end)
  return handle, buffer
end

local function answer(request, generation, rows)
  request.callback(reply(generation, rows))
end

local function kinds(marks)
  local found = {}
  for _, mark in ipairs(marks) do
    if mark.options.conceal then found[#found + 1] = "conceal"
    elseif mark.options.virt_text and mark.options.virt_text_pos == "overlay" and mark.options.virt_text[1][1] == "●" then
      found[#found + 1] = "bullet"
    elseif mark.options.hl_group == "RenderMarkdownH2Bg" then found[#found + 1] = "band" end
  end
  table.sort(found)
  return found
end

T["styled rows draw their rendered marks"] = function()
  local markdown = require("forge.description_markdown")
  local requests = mock_client.record()
  local handle = attach(SOURCE)
  eq(#requests, 1)
  eq(requests[1].spec.method, "markdown.source_style")
  eq(requests[1].spec.params, { id = "description:test", generation = 1, source = table.concat(SOURCE, "\n") })
  answer(requests[1], 1, SOURCE)
  wait_until(function() return handle.style ~= nil end, "style was not adopted")
  local window = vim.api.nvim_get_current_win()
  eq(kinds(markdown.marks(handle, window, 1)), { "band", "conceal" })
  eq(kinds(markdown.marks(handle, window, 2)), { "bullet" })
  eq(markdown.marks(handle, window, 3), {})
  eq(markdown.marks(handle, window, 0), {})
end

T["reveal_cursor shows source only on the cursor row"] = function()
  local markdown = require("forge.description_markdown")
  local requests = mock_client.record()
  local handle, buffer = attach(SOURCE)
  answer(requests[1], 1, SOURCE)
  wait_until(function() return handle.style ~= nil end, "style was not adopted")
  local first = vim.api.nvim_get_current_win()
  vim.cmd("split")
  local second = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(second, buffer)
  vim.api.nvim_win_set_cursor(first, { 2, 0 })
  vim.api.nvim_win_set_cursor(second, { 1, 0 })
  eq(markdown.marks(handle, first, 1), {})
  eq(kinds(markdown.marks(handle, second, 1)), { "band", "conceal" })

  markdown.detach(handle)
  local shown = attach(SOURCE, false)
  answer(requests[2], 1, SOURCE)
  wait_until(function() return shown.style ~= nil end, "unrevealed style was not adopted")
  vim.api.nvim_win_set_cursor(0, { 2, 0 })
  eq(kinds(markdown.marks(shown, vim.api.nvim_get_current_win(), 1)), { "band", "conceal" })
end

T["an edited row shows source until its restyle arrives"] = function()
  local markdown = require("forge.description_markdown")
  local requests = mock_client.record()
  local handle, buffer = attach(SOURCE)
  answer(requests[1], 1, SOURCE)
  wait_until(function() return handle.style ~= nil end, "style was not adopted")
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_buf_set_lines(buffer, 2, 3, false, { "- edited" })
  eq(markdown.marks(handle, window, 2), {})
  eq(kinds(markdown.marks(handle, window, 1)), { "band", "conceal" })

  markdown.refresh(handle)
  local edited = { "## Heading", "- edited", "plain" }
  local request = requests[#requests]
  eq(request.spec.params.generation, 2)
  eq(request.spec.params.source, table.concat(edited, "\n"))
  answer(request, 2, edited)
  wait_until(function() return #markdown.marks(handle, window, 2) > 0 end, "edited row was not restyled")
  eq(kinds(markdown.marks(handle, window, 2)), { "bullet" })
end

T["a newer request supersedes an older reply"] = function()
  local markdown = require("forge.description_markdown")
  local requests = mock_client.record()
  local handle, buffer = attach(SOURCE)
  vim.api.nvim_buf_set_lines(buffer, 3, 4, false, { "plain!" })
  handle.options.editable.native.anchor.body.finish.column = #"plain!"
  markdown.refresh(handle)
  eq({ requests[1].spec.params.generation, requests[2].spec.params.generation }, { 1, 2 })
  local current = { "## Heading", "- item", "plain!" }
  answer(requests[2], 2, current)
  wait_until(function() return handle.style ~= nil end, "newest style was not adopted")
  answer(requests[1], 1, SOURCE)
  vim.wait(20)
  eq(handle.style.rows, current)
end

T["a failed request keeps source and retries"] = function()
  local markdown = require("forge.description_markdown")
  local errors = notify.capture({ notifications = true })
  local requests = mock_client.record()
  local handle = attach(SOURCE)
  requests[1].callback(nil, "analysis failed")
  wait_until(function() return #errors > 0 end, "failure was not reported")
  eq(errors:messages(), { "analysis failed" })
  eq(handle.style, nil)
  eq(markdown.marks(handle, vim.api.nvim_get_current_win(), 1), {})
  markdown.refresh(handle)
  eq(#requests, 2)
  eq(requests[2].spec.params.source, requests[1].spec.params.source)
end

T["unchanged or mismatched source is not adopted"] = function()
  local markdown = require("forge.description_markdown")
  local requests = mock_client.record()
  local handle = attach(SOURCE)
  markdown.refresh(handle)
  eq(#requests, 1)
  answer(requests[1], 1, { "## Other", "- item", "plain" })
  vim.wait(20)
  eq(handle.style, nil)
  eq(markdown.adopt(reply(1, SOURCE), table.concat(SOURCE, "\n")) ~= nil, true)
  eq(markdown.adopt(reply(1, SOURCE), "different"), nil)
end

T["detach stops requests and drawing"] = function()
  local markdown = require("forge.description_markdown")
  local requests = mock_client.record()
  local handle, buffer = attach(SOURCE)
  markdown.detach(handle)
  answer(requests[1], 1, SOURCE)
  vim.wait(20)
  eq(handle.style, nil)
  vim.api.nvim_buf_set_lines(buffer, 3, 4, false, { "changed" })
  markdown.refresh(handle)
  eq(#requests, 1)
  eq(markdown.marks(handle, vim.api.nvim_get_current_win(), 1), {})
end

return T
