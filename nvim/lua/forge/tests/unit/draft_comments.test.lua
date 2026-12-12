-- Unit tests for `forge.draft_comments` (draft_comments.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer_support = dofile("nvim/lua/forge/tests/support/buffer.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["late_markdown_preview_preserves_newer_draft"] = function()
  local comments = require("forge.draft_comments")
  local requests = mock_client.record()
  local buf = buffer_support.scratch()
  local win = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(win, buf)
  local width = 50
  stub(require("forge.render.comment_editor"), "display_width", function() return width end)
  local original = "**Old**"
  comments.attach(buf, win, { "Source" }, {
    { id = "draft", source_line = 1, end_source_line = 1, body = original },
  }, { markdown = true, popup_input = true })
  local function reply(index, line)
    local request = requests[index]
    request.callback({ generation = request.spec.params.generation, block = {
      id = request.spec.params.id, text = { line }, metadata = {},
    } })
  end
  MiniTest.expect.equality(requests[1].spec.params.source, original)
  assert(comments.focus(buf, "draft"))
  local row = vim.api.nvim_win_get_cursor(win)[1] - 1
  local newer = "**New** [target](https://example.com)"
  vim.api.nvim_buf_set_lines(buf, row, row + 1, false, { newer })
  vim.api.nvim_win_set_cursor(win, { 1, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = buf })
  local previous_width = requests[2].spec.params.width.columns
  width = 36
  vim.api.nvim_exec_autocmds("VimResized", {})
  MiniTest.expect.equality(requests[3].spec.params.source, newer)
  MiniTest.expect.equality(requests[3].spec.params.width.columns < previous_width, true)
  reply(3, "New target")
  reply(2, "Obsolete width")
  reply(1, "Obsolete draft")
  wait_until(function() return buffer_support.find_row(buf, "New target") end, "current preview was discarded")
  MiniTest.expect.equality(buffer_support.find_row(buf, "Obsolete"), nil)
  MiniTest.expect.equality(comments.capture(buf)[1].source.body, newer)
  width = 40
  vim.api.nvim_exec_autocmds("VimResized", {})
  comments.detach(buf)
  reply(4, "Detached preview")
  MiniTest.expect.equality(buffer_support.lines(buf), { "Source" })
end

T["resizing a completion popup leaves the draft cursor alone"] = function()
  local comments = require("forge.draft_comments")
  local buffer = buffer_support.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, buffer)
  local popup = vim.api.nvim_open_win(buffer_support.scratch(), false,
    { relative = "editor", row = 1, col = 1, width = 12, height = 2 })
  local renders = 0
  comments.attach(buffer, window, { "A PR description #tele" }, {}, {
    before_render = function() renders = renders + 1 end,
  })

  local position = { 1, 12 }
  vim.api.nvim_win_set_cursor(window, position)
  local event = { windows = { popup } }
  stub(vim, "v", setmetatable({ event = event }, { __index = vim.v }))
  vim.api.nvim_exec_autocmds("WinResized", {})
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(window), position)
  MiniTest.expect.equality(renders, 1)

  event.windows = { window, popup }
  vim.api.nvim_exec_autocmds("WinResized", {})
  MiniTest.expect.equality(renders, 2)
end

T["a replaced source row restores the tracked cursor before painting"] = function()
  local comments = require("forge.draft_comments")
  local buffer = buffer_support.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, buffer)
  local source = {
    { id = "lead", text = "Introduction", source_line = 1 },
    { id = "body", text = "Original body", source_line = 2 },
    { id = "end", text = "After the edit", source_line = 3 },
  }
  local cursor_at_paint
  comments.attach(buffer, window, {}, {}, {
    source_provider = function() return source end,
    after_render = function() cursor_at_paint = vim.api.nvim_win_get_cursor(window) end,
  })
  vim.api.nvim_win_set_cursor(window, { 2, 5 })
  local namespace = vim.api.nvim_create_namespace("")
  local anchor = vim.api.nvim_buf_set_extmark(buffer, namespace, 1, 5, { right_gravity = false })
  source[2].text = "Replacement body"
  comments.update(buffer, {})
  local tracked = vim.api.nvim_buf_get_extmark_by_id(buffer, namespace, anchor, {})
  MiniTest.expect.equality(cursor_at_paint, { tracked[1] + 1, tracked[2] })
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(window), cursor_at_paint)
end

T["a card and its composer use ninety percent of the narrowest split's text width"] = function()
  local comments = require("forge.draft_comments")
  local buf = buffer_support.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, buf)
  vim.cmd("vsplit")
  local narrow = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_width(narrow, 30)
  vim.wo[narrow].signcolumn = "yes:1"
  local function expected()
    local usable = math.huge
    for _, split in ipairs(vim.fn.win_findbuf(buf)) do
      usable = math.min(usable, vim.api.nvim_win_get_width(split) - vim.fn.getwininfo(split)[1].textoff)
    end
    return math.floor(usable * 9 / 10)
  end
  comments.attach(buf, window, { "Source" }, {
    { id = "draft", heading = "Feedback", source_line = 1, end_source_line = 1, body = "Comment body" },
  })
  local function check_width()
    local footer = assert(buffer_support.find_row(buf, "╰"))
    local line = vim.api.nvim_buf_get_lines(buf, footer - 1, footer, false)[1]
    MiniTest.expect.equality(vim.fn.strdisplaywidth(vim.trim(line)), expected())
    vim.api.nvim_set_current_win(window)
    vim.api.nvim_win_set_cursor(window, { 1, 0 })
    local composer = assert(comments.input_target(buf))
    local _, _, width = composer.placement()
    MiniTest.expect.equality(width + 2, expected())
  end
  check_width()
  vim.api.nvim_win_set_width(narrow, 24)
  vim.api.nvim_exec_autocmds("VimResized", {})
  check_width()
  vim.api.nvim_win_close(narrow, false)
  vim.api.nvim_exec_autocmds("VimResized", {})
  check_width()
end

T["a deferred file keeps its comment at its canonical line"] = function()
  local comments = require("forge.draft_comments")
  local buffer = buffer_support.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, buffer)
  local source = { { id = "heading", text = "File", source_line = 5 } }
  comments.attach(buffer, window, { "File" }, { { id = "draft", source_line = 42, end_source_line = 44, body = "Check both lines" } },
    { source_provider = function() return source end })
  MiniTest.expect.equality(comments.capture(buffer)[1].source, { start_line = 42, end_line = 44, body = "Check both lines" })
  MiniTest.expect.equality(buffer_support.find_row(buffer, "Check both lines"), nil)
  source[#source + 1] = { id = "declaration", text = "Declaration", source_line = 44 }
  comments.update(buffer, {})
  MiniTest.expect.equality(buffer_support.find_row(buffer, "Check both lines") ~= nil, true)
end

T["a transient card renders without becoming a saved comment"] = function()
  local comments = require("forge.draft_comments")
  -- A scratch buffer never reports itself modified, so this case needs an ordinary one.
  local buffer = vim.api.nvim_create_buf(false, false)
  MiniTest.finally(function() pcall(vim.api.nvim_buf_delete, buffer, { force = true }) end)
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, buffer)
  local annotation = {
    { id = "draft", source_line = 1, end_source_line = 1, body = "Mine" },
    { id = "card", source_line = 2, end_source_line = 2, body = "Authored note", readonly = true, transient = true },
  }
  local state = comments.attach(buffer, window, { "first", "second" }, annotation)
  MiniTest.expect.equality(buffer_support.find_row(buffer, "Authored note") ~= nil, true)
  MiniTest.expect.equality(comments.capture(buffer),
    { { id = "draft", source = { start_line = 1, end_line = 1, body = "Mine" } } })
  MiniTest.expect.equality(vim.bo[buffer].modified, false)

  -- The view replaces its transient cards between renders, which leaves the buffer unmodified.
  table.remove(state.annotation_list, 2)
  comments.update(buffer, {})
  MiniTest.expect.equality(buffer_support.find_row(buffer, "Authored note"), nil)
  MiniTest.expect.equality(vim.bo[buffer].modified, false)
  table.remove(state.annotation_list, 1)
  comments.update(buffer, {})
  MiniTest.expect.equality(vim.bo[buffer].modified, true)
end

T["draft_comment_threads"] = function()
  local comments = require("forge.draft_comments")
  local buffer = buffer_support.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, buffer)
  local question = { id = 1, source_line = 1, end_source_line = 1, kind = "question", heading = "Custom question", body = "Why this boundary?" }
  local ordinary = { id = 2, source_line = 1, end_source_line = 1, body = "Keep this API." }
  local state = comments.attach(buffer, window, { "pub struct Boundary;", "Next source row" }, { question, ordinary }, { guard_source = true })
  comments.update(buffer, { { id = "1", replies_body = question.body, replies = {
    { heading = "First answer", body_lines = { "The owner isolates state." } },
    { heading = "Second answer", body_lines = { "Callers use the public interface." } },
  } } })
  assert(buffer_support.text(buffer):find("Custom question", 1, true) and buffer_support.text(buffer):find("Plan comment", 1, true), "per-comment headings did not share the renderer")
  assert(buffer_support.text(buffer):find("First answer", 1, true) and buffer_support.text(buffer):find("Second answer", 1, true), "multiple attached replies were lost")
  local function move_to(label)
    local row = buffer_support.find_row(buffer, label)
    if not row then error("missing " .. label) end
    vim.api.nvim_win_set_cursor(window, { row, 0 })
    vim.api.nvim_exec_autocmds("CursorMoved", { buffer = buffer })
  end
  move_to("The owner isolates state.")
  assert(question.focused and not vim.bo[buffer].modifiable, "reply did not expand its thread while remaining readonly")
  local lines = buffer_support.lines(buffer)
  for row, line in ipairs(lines) do
    if line:find("First answer", 1, true) then
      assert(lines[row - 1] == question.body, "question and answer retained duplicate divider rows")
    elseif line:find("Second answer", 1, true) then
      assert(lines[row - 1] == "The owner isolates state.", "attached answers retained duplicate divider rows")
    end
  end
  comments.delete_at_cursor(buffer)
  assert(#comments.capture(buffer) == 2, "deleting a reply deleted its parent")
  assert(comments.focus(buffer, "1"), "numeric and string identities did not match")
  assert(buffer_support.text(buffer):find("The owner isolates state.", 1, true), "focusing the parent discarded replies")
  move_to("Callers use the public interface.")
  assert(not vim.bo[buffer].modifiable, "attached reply became editable")
  assert(comments.capture(buffer)[1].source.body == "Why this boundary?", "capture merged answer text into the question")
  comments.focus(buffer, 1)
  local position = vim.api.nvim_win_get_cursor(window)
  vim.api.nvim_buf_set_text(buffer, position[1] - 1, 0, position[1] - 1, 0, { "Revised: " })
  vim.api.nvim_exec_autocmds("TextChanged", { buffer = buffer })
  local captured = comments.capture(buffer)
  assert(captured[1].kind == "question" and captured[1].source.body == "Revised: Why this boundary?", "question capture lost its tag or edited body")
  comments.update(buffer, { { id = 1, replies_body = "Why this boundary?", replies = { { heading = "Old answer", body_lines = { "Stale response" } } } } })
  assert(not buffer_support.text(buffer):find("Stale response", 1, true), "an answer to old text appeared under a changed question")
  comments.update(buffer, { { id = 1, heading = "Renamed question", replies_body = captured[1].source.body,
    replies = { { heading = "Updated answer", body_lines = { "Current response." } } } } })
  assert(buffer_support.text(buffer):find("Renamed question", 1, true) and buffer_support.text(buffer):find("Current response.", 1, true), "thread presentation did not update")
  assert(comments.capture(buffer)[2].source.body == ordinary.body, "another comment sharing the source line was changed")
  move_to("Current response.")
  comments.add_at_cursor(buffer, false, { kind = "question", heading = "Plan question" })
  local followup = state.annotation_list[3]
  assert(followup.parent_id == "1" and followup.source_line == 1, "answer follow-up lost its thread or source")
  local position = vim.api.nvim_win_get_cursor(window)
  vim.api.nvim_buf_set_lines(buffer, position[1] - 1, position[1], false, { "How do callers observe it?" })
  vim.api.nvim_exec_autocmds("TextChanged", { buffer = buffer })
  comments.update(buffer, { { id = followup.id, replies_body = followup.body,
    replies = { { heading = "Plan answer", body_lines = { "Use the getter." } } } } })
  move_to("Use the getter.")
  comments.add_at_cursor(buffer, false)
  local change = state.annotation_list[4]
  assert(change.parent_id == tostring(followup.id), "change request did not attach to the selected answer")
  local position = vim.api.nvim_win_get_cursor(window)
  vim.api.nvim_buf_set_lines(buffer, position[1] - 1, position[1], false, { "Add that getter." })
  vim.api.nvim_exec_autocmds("TextChanged", { buffer = buffer })
  move_to("Next source row")
  move_to("Current response.")
  assert(question.focused and followup.focused and change.focused and not ordinary.focused,
    "focusing an earlier answer failed to expand exactly its conversation")
  assert(not vim.bo[buffer].modifiable, "earlier answer became editable")
  local captured = comments.capture(buffer)
  assert(captured[3].parent_id == "1" and captured[4].parent_id == tostring(followup.id), "capture dropped thread links")
  assert(buffer_support.text(buffer):find("Use the getter.", 1, true) and buffer_support.text(buffer):find("Add that getter.", 1, true), "follow-up chain disappeared")
  local lines = buffer_support.lines(buffer)
  for row, line in ipairs(lines) do
    if line:find("Plan question", 1, true) then
      assert(lines[row - 1] == "Current response.", "follow-up question retained a duplicate border")
    elseif line:find("Plan comment", 1, true) and lines[row + 1] == "Add that getter." then
      assert(lines[row - 1] == "Use the getter.", "follow-up comment retained a duplicate border")
    end
  end
  move_to("Next source row")
  local top_count, bottom_count = 0, 0
  for _, line in ipairs(buffer_support.lines(buffer)) do
    if line:find("╭", 1, true) then top_count = top_count + 1 end
    if line:find("╰", 1, true) then bottom_count = bottom_count + 1 end
    if line:find("Plan question", 1, true) then assert(line:find("├", 1, true), "follow-up question began a separate box") end
  end
  assert(top_count == 2 and bottom_count == 2, "collapsed conversation did not merge independently of unrelated comments")
  move_to("Use the getter.")
  assert(not vim.bo[buffer].modifiable and followup.focused and change.focused, "merged compact answer lost readonly thread focus")
end

T["saved_comment_collapses_at_once"] = function()
  local comments = require("forge.draft_comments")
  local buffer = buffer_support.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, buffer)
  local state = comments.attach(buffer, window, { "pub struct Boundary;", "Next source row" },
    { { id = 1, source_line = 1, end_source_line = 1, body = "Keep this API." } }, { guard_source = true })
  assert(comments.focus(buffer, 1))
  local function compact()
    return vim.iter(state.range_list):all(function(range) return range.compact end)
  end
  assert(not compact(), "focusing did not expand the comment")
  comments.saved(buffer, comments.capture(buffer))
  -- The save is the visible acknowledgement: the comment collapses as if the cursor had left it.
  assert(compact(), "a saved comment stayed expanded until the cursor moved")
  -- The editor then reports the cursor the save placed, which must not reopen the comment.
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = buffer })
  assert(compact(), "the cursor the save placed reopened the saved comment")
  assert(not vim.bo[buffer].modified, "the saved comment left the buffer modified")
  -- A comment typed into after its save was sent keeps its editor open.
  assert(comments.focus(buffer, 1))
  local captured = comments.capture(buffer)
  local row = vim.api.nvim_win_get_cursor(window)[1] - 1
  vim.api.nvim_buf_set_lines(buffer, row, row + 1, false, { "Keep this API stable." })
  vim.api.nvim_exec_autocmds("TextChanged", { buffer = buffer })
  comments.saved(buffer, captured)
  assert(not compact(), "a save of older text collapsed a comment that is still being edited")
end

T["reopening a review cannot recycle a deleted thread identity"] = function()
  local comments = require("forge.draft_comments")
  local buffer = buffer_support.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, buffer)
  local function new_thread()
    comments.attach(buffer, window, { "Plan line", "Next line" }, {}, { popup_input = true, markdown = true })
    vim.api.nvim_win_set_cursor(window, { 1, 0 })
    MiniTest.expect.equality(comments.input_target(buffer).append("Explain this.", "question"), true)
    return comments.capture(buffer)[1].id
  end
  local first = new_thread()
  MiniTest.expect.no_equality(new_thread(), first)
end

T["an authored comment is the read-only root of its review thread"] = function()
  local comments = require("forge.draft_comments")
  local buffer = buffer_support.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, buffer)
  local source = {
    { id = "walkthrough", text = "", source_line = 30, omit_text = true },
    { id = "code", text = "fn setup();", source_line = 4 },
    { id = "next", text = "Next declaration", source_line = 5 },
  }
  local state = comments.attach(buffer, window, {}, {}, {
    source_provider = function() return source end, popup_input = true, markdown = true,
    source_message = { [30] = { id = "walkthrough", source_line = 30, end_source_line = 30,
      heading = "2/3 Setup", body = "Explain the setup.", readonly = true } },
  })
  assert(state.range_list[1].folded)
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
  comments.delete_at_cursor(buffer)
  assert(state.range_list[1].folded)
  MiniTest.expect.equality(comments.capture(buffer), {})
  local target = assert(comments.input_target(buffer))
  assert(target.expand())
  assert(target.append("Why this setup?", "question"))
  local question = comments.capture(buffer)[1]
  MiniTest.expect.equality(question.source, { start_line = 30, end_line = 30, body = "Why this setup?" })
  MiniTest.expect.equality(question.parent_id, nil)

  local question_row = assert(buffer_support.find_row(buffer, "Why this setup?"))
  vim.api.nvim_win_set_cursor(window, { question_row, 0 })
  local reply = assert(comments.input_target(buffer))
  assert(reply.append("Clarify this setup."))
  MiniTest.expect.equality(comments.capture(buffer)[2].parent_id, question.id)
  assert(comments.toggle_thread_fold(buffer, window))
  assert(state.range_list[1].folded and #state.range_list == 1)
  assert(not buffer_support.find_row(buffer, "Explain the setup."))
  assert(not buffer_support.find_row(buffer, "Clarify this setup."))

  vim.api.nvim_win_set_cursor(window, { assert(buffer_support.find_row(buffer, "fn setup();")), 0 })
  assert(assert(comments.input_target(buffer)).append("Keep this signature."))
  MiniTest.expect.equality(comments.capture(buffer)[3].source, {
    start_line = 4, end_line = 4, body = "Keep this signature.",
  })
end

T["reply_preview_requests_include_suggestion_context"] = function()
  local comments = require("forge.draft_comments")
  local requests = mock_client.record()
  local buf = buffer_support.scratch()
  local win = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(win, buf)
  local function reply_requests()
    local found = {}
    for _, request in ipairs(requests) do
      if request.spec.params.suggestion then found[#found + 1] = request end
    end
    return found
  end
  comments.attach(buf, win, { "Source" }, {
    { id = "draft", source_line = 1, end_source_line = 1, body = "Question", replies = {
      { heading = "Answer", body_lines = { "```suggestion 1-1", "x", "```" },
        suggestion = { request = "Question", opening = "Opening" } },
    } },
  }, { markdown = true, popup_input = true })
  local found = reply_requests()
  MiniTest.expect.equality(#found, 1)
  MiniTest.expect.equality(found[1].spec.params.suggestion, { request = "Question", opening = "Opening" })
  comments.update(buf, { { id = "draft", replies = {
    { heading = "Answer", body_lines = { "```suggestion 1-1", "x", "```" },
      suggestion = { request = "Question", opening = "Other opening" } },
  } } })
  found = reply_requests()
  MiniTest.expect.equality(#found, 2)
  MiniTest.expect.equality(found[2].spec.params.suggestion.opening, "Other opening")
end

T["suggestion_at_cursor_returns_edit_on_preview_rows"] = function()
  local comments = require("forge.draft_comments")
  local requests = mock_client.record()
  local buf = buffer_support.scratch()
  local win = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(win, buf)
  local edit = { path = "a.lua", first_line = 1, original = { "old" }, start_line = 1, end_line = 1,
    replacement = { "new" } }
  comments.attach(buf, win, { "Source" }, {
    { id = "draft", source_line = 1, end_source_line = 1, body = "Question", replies = {
      { heading = "Answer", body_lines = { "Answer prose" }, suggestion = { request = "Question" } },
    } },
  }, { markdown = true, popup_input = true })
  local request = requests[#requests]
  request.callback({ generation = request.spec.params.generation, block = {
    id = request.spec.params.id, text = { "Answer prose", "a.lua +1 -1", "old", "new", "tail" },
    metadata = { fold = { { start = { row = 1 }, ["end"] = { position = { row = 4 } },
      closed = false, heading_marker = true } } },
  }, suggestion = { target = "suggestion", rows = { start = 1, ["end"] = 4 }, edit = edit } })
  wait_until(function() return buffer_support.find_row(buf, "tail") end, "suggestion preview was not rendered")
  vim.api.nvim_win_set_cursor(win, { assert(buffer_support.find_row(buf, "a.lua")), 0 })
  MiniTest.expect.equality(comments.toggle_thread_fold(buf, win), true)
  MiniTest.expect.equality(buffer_support.find_row(buf, "old"), nil)
  MiniTest.expect.equality(comments.suggestion_at_cursor(win), edit)
  MiniTest.expect.equality(comments.toggle_thread_fold(buf, win), true)
  vim.api.nvim_win_set_cursor(win, { assert(buffer_support.find_row(buf, "old")), 0 })
  MiniTest.expect.equality(comments.suggestion_at_cursor(win), edit)
  vim.api.nvim_win_set_cursor(win, { assert(buffer_support.find_row(buf, "Answer prose")), 0 })
  MiniTest.expect.equality(comments.suggestion_at_cursor(win), nil)
  vim.api.nvim_win_set_cursor(win, { assert(buffer_support.find_row(buf, "tail")), 0 })
  MiniTest.expect.equality(comments.suggestion_at_cursor(win), nil)
end

T["suggestion continuation keeps the complete edit and respects a later close"] = function()
  local comments = require("forge.draft_comments")
  local requests = mock_client.record()
  local buf = buffer_support.scratch()
  local win = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(win, buf)
  local edit = { path = "a.lua", first_line = 1, original = { "old" }, start_line = 1, end_line = 1,
    replacement = { "first line", "second line" } }
  comments.attach(buf, win, { "Source" }, {
    { id = "draft", source_line = 1, end_source_line = 1, body = "Question", replies = {
      { heading = "Answer", body_lines = { "Answer" }, suggestion = { request = "Question" } },
    } },
  }, { markdown = true, popup_input = true })
  local function deliver(request, more)
    local last = more and 2 or 3
    local params = request.spec.params
    request.callback({ generation = params.generation, block = {
      id = params.id, text = more and { "a.lua +2 -1", "first line", "tail" }
        or { "a.lua +2 -1", "first line", "second line", "tail" },
      metadata = {
        section = more and { { id = "proposal", revision = 1, more = true } } or {},
        fold = { { id = "proposal", start = { row = 0 }, ["end"] = { position = { row = last } },
          closed = false, heading_marker = true } },
      },
    }, suggestion = { target = "proposal", rows = { start = 0, ["end"] = last }, edit = edit } })
  end
  local count = #requests
  deliver(requests[count], true)
  wait_until(function() return #requests > count end, "nearby suggestion did not request its second page")
  MiniTest.expect.equality(requests[count + 1].spec.params.suggestion.pages, 2)
  MiniTest.expect.equality(requests[count + 1].spec.params.suggestion.base, requests[count].spec.params.generation)
  vim.api.nvim_win_set_cursor(win, { assert(buffer_support.find_row(buf, "a.lua")), 0 })
  MiniTest.expect.equality(comments.suggestion_at_cursor(win), edit)
  MiniTest.expect.equality(comments.toggle_thread_fold(buf, win), true)
  deliver(requests[count + 1], false)
  local drained = false
  vim.schedule(function() vim.schedule(function() drained = true end) end)
  wait_until(function() return drained end, "preview delivery did not settle")
  MiniTest.expect.equality(buffer_support.find_row(buf, "second line"), nil)
  MiniTest.expect.equality(comments.toggle_thread_fold(buf, win), true)
  MiniTest.expect.equality(buffer_support.find_row(buf, "second line") ~= nil, true)
  MiniTest.expect.equality(#requests, count + 1)
end

return T
