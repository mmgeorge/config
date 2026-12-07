-- Unit tests for `forge.views.harness.session_preview` (session_preview.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks({
  post_case = function() require("forge.views.harness.session_preview").close() end,
}) })

local function snapshot(lines, decoration)
  return { document = "session-preview", revision = 0, block = #lines == 0 and {} or {
    { id = "preview", text = lines, metadata = { decoration = decoration or {}, target = {}, editable_region = {} } },
  } }
end

---@param count integer
---@return string[]
local function numbered_lines(count)
  local lines = {}
  for index = 1, count do lines[index] = "preview line " .. index end
  return lines
end

T["render_shows_the_tail_above_the_picker"] = function()
  local preview = require("forge.views.harness.session_preview")
  local window = vim.api.nvim_get_current_win()
  local transcript = buffer.scratch({ "session transcript" })
  vim.api.nvim_win_set_buf(window, transcript)
  vim.wo[window].winbar = ""
  local window_height = vim.api.nvim_win_get_height(window)
  assert(window_height > 12, "the fixture window is too short to be partly covered")
  local state = preview.open(window)
  ---@return integer topline the first preview line the float displays
  local function topline() return vim.fn.line("w0", state.window) end

  -- The picker floats over the lower rows of the transcript window, so a preview longer than the
  -- eight rows it leaves uncovered ends on the seventh row, before the gap.
  preview.render(snapshot(numbered_lines(60)), 8)
  eq(vim.api.nvim_win_get_buf(window), transcript, { fail_reason = "the preview replaced the transcript in its window" })
  eq(buffer.line(state.buffer, 60), "preview line 60")
  eq(vim.api.nvim_win_get_height(state.window), 7)
  eq(topline(), 54, { fail_reason = "the latest exchange must leave one blank row above the picker" })

  -- The scroll boundary would otherwise pull the tail back down behind the picker.
  vim.api.nvim_exec_autocmds("WinScrolled", { buffer = state.buffer })
  eq(topline(), 54, { fail_reason = "the scroll boundary moved the tail behind the picker" })

  -- Without a picker over the window, the tail rests on the window's last row.
  preview.render(snapshot(numbered_lines(60)))
  eq(topline(), 60 - window_height + 1)
end

T["render_starts_at_the_top_when_the_preview_fits"] = function()
  local preview = require("forge.views.harness.session_preview")
  local window = vim.api.nvim_get_current_win()
  local state = preview.open(window)
  preview.render(snapshot(numbered_lines(60)), 8)

  for _, count in ipairs({ 5, 7 }) do
    preview.render(snapshot(numbered_lines(count)), 8)
    vim.cmd.redraw()
    local first_row = vim.fn.win_screenpos(state.window)[1]
    eq(vim.fn.screenpos(state.window, 1, 1).row, first_row)
    eq(vim.fn.screenpos(state.window, count, 1).row, first_row + count - 1)
  end
end

T["render_shows_the_tail_when_wrapping_makes_the_preview_overflow"] = function()
  local preview = require("forge.views.harness.session_preview")
  local window = vim.api.nvim_get_current_win()
  local state = preview.open(window)
  local lines = numbered_lines(7)
  lines[1] = string.rep("x", 2 * vim.api.nvim_win_get_width(window))
  preview.render(snapshot(lines), 8)
  vim.cmd.redraw()
  eq(vim.fn.line("w0", state.window), 2)
  eq(vim.fn.line("w$", state.window), #lines)
end

-- A session without exchanges previewed as a blank float, which read as the transcript area
-- emptying. The preview names what it shows instead.
T["an_empty_session_previews_as_a_message"] = function()
  local preview = require("forge.views.harness.session_preview")
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, buffer.scratch({ "session transcript" }))
  local state = preview.open(window)
  for _, lines in ipairs({ {}, { "", "  " } }) do
    preview.render(snapshot(lines), 8)
    eq(buffer.lines(state.buffer), { "", "  This session has no exchanges yet." })
  end
end

T["preview_replaces_timeline_highlights_along_with_the_hovered_rows"] = function()
  local preview = require("forge.views.harness.session_preview")
  local window = vim.api.nvim_get_current_win()
  local state = preview.open(window)
  preview.render(snapshot({ "● question", "answer" }, { {
    range = { start = { row = 0, column = 4 }, ["end"] = { row = 0, column = 12 } },
    capture = "ForgeHarnessPrompt", priority = 100,
  } }), 8)

  local function highlights()
    return vim.api.nvim_buf_get_extmarks(state.buffer, state.replica.namespace, 0, -1,
      { details = true, type = "highlight" })
  end
  local marks = highlights()
  eq(#marks, 1)
  eq({ marks[1][2], marks[1][3], marks[1][4].end_col, marks[1][4].hl_group },
    { 0, 4, 12, "ForgeHarnessPrompt" })
  preview.render(snapshot({ "a different session" }), 8)
  eq(buffer.lines(state.buffer), { "a different session" })
  eq(highlights(), {})
end

T["a_new_hover_supersedes_a_snapshot_still_being_prepared"] = function()
  local preview = require("forge.views.harness.session_preview")
  local replica = require("forge.buffer")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local apply_async = replica.apply_async
  local completions = {}
  stub(replica, "apply_async", function(document, update, alive, done)
    completions[#completions + 1] = function()
      if alive() then apply_async(document, update, alive, done)
      else done({ kind = "Cancelled" }) end
    end
  end)
  local state = preview.open(vim.api.nvim_get_current_win())
  preview.render(snapshot({ "first session" }), 8)
  preview.render(snapshot({ "latest session" }), 10)
  eq(#completions, 1)
  completions[1]()
  eq(state.window, nil)
  eq(#completions, 2)
  completions[2]()
  eq(buffer.lines(state.buffer), { "latest session" })
  eq(vim.api.nvim_win_get_height(state.window), 9)
end

T["the preview covers the transcript from its first text row"] = function()
  local preview = require("forge.views.harness.session_preview")
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, buffer.scratch({ "session transcript" }))
  vim.wo[window].winbar = "transcript winbar"
  local text_row = vim.api.nvim_win_get_position(window)[1] + 1
  local text_height = vim.api.nvim_win_get_height(window)
  local state = preview.open(window)
  preview.render(snapshot(numbered_lines(60)))
  local config = vim.api.nvim_win_get_config(state.window)
  eq({ config.row, config.height }, { text_row, text_height })
  preview.render(snapshot(numbered_lines(60)), 8)
  eq({ vim.api.nvim_win_get_config(state.window).row, vim.api.nvim_win_get_height(state.window) }, { text_row, 7 })
end

T["hide_and_close_leave_the_transcript_window_alone"] = function()
  local preview = require("forge.views.harness.session_preview")
  local window = vim.api.nvim_get_current_win()
  local rows = numbered_lines(80)
  local transcript = buffer.scratch(rows)
  vim.api.nvim_win_set_buf(window, transcript)
  vim.wo[window].winbar = "transcript winbar"
  vim.api.nvim_win_call(window, function() vim.fn.winrestview({ topline = 20, lnum = 25, col = 3 }) end)
  local view = vim.api.nvim_win_call(window, vim.fn.winsaveview)
  local state = preview.open(window)
  preview.render(snapshot(numbered_lines(3)), 10)
  preview.hide()
  eq(state.window, nil)
  preview.render(snapshot(numbered_lines(3)), 10)
  assert(state.window and vim.api.nvim_win_is_valid(state.window), "a hidden preview did not show again")
  preview.close()
  eq(vim.api.nvim_win_get_buf(window), transcript)
  eq(vim.api.nvim_win_call(window, vim.fn.winsaveview), view)
  eq(vim.wo[window].winbar, "transcript winbar")
end

return T
