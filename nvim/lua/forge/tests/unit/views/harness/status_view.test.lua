-- Unit tests for `forge.views.harness.status_view` (status_view.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["status_transitions_preserve_transcript_rows_and_reserve_idle_space"] = function()
  local layout = require("forge.views.harness.layout")
  local buffer = require("forge.buffer")
  local transcript_buffer, window, _, composer = layout.open("stable-status")
  local transcript = buffer.open("stable-status", { buffer = transcript_buffer, generated = true,
    expected_changedtick = vim.api.nvim_buf_get_changedtick(transcript_buffer),
    preserve_view = true, preserve_topline = true })
  eq(buffer.apply_snapshot(transcript, { document = transcript.document, revision = 1, block = {
    { id = "rows", text = vim.tbl_map(tostring, vim.fn.range(1, 60)), metadata = { target = {}, decoration = {}, editable_region = {} } },
  } }).kind, "Applied")
  local status = require("forge.views.harness.status_view").new({
    transcript = transcript, transcript_window = window, composer_window = composer,
    alive = function() return true end, notice = error, recover = function() end,
  })
  MiniTest.finally(function() pcall(status.close, status) end)
  local function publish(rows)
    local phase = rows[1] and vim.startswith(rows[1], "Working") and { row = 0, animated = true } or nil
    status.snapshot = { block = #rows > 0 and { { text = rows, metadata = { status = phase } } } or {} }
    status:render()
  end
  local function shown()
    return vim.api.nvim_buf_get_lines(status.buffer, 0, -1, false)
  end
  local function spinner_row()
    local mark = vim.api.nvim_buf_get_extmark_by_id(status.buffer, status.animation_namespace, 1, {})
    return mark[1]
  end
  publish({ "Working", "Check one", "Check two", "Check three" })
  eq(vim.api.nvim_win_get_height(status.window), 4)
  eq(spinner_row(), 0)
  local status_window = status.window
  vim.api.nvim_win_call(window, function() vim.fn.winrestview({ lnum = 50, topline = 44 }) end)
  local before = vim.fn.line("w0", window)
  for _, case in ipairs({
    { { "Working" }, { "", "  Working" }, 1 },
    { { "Working", "└ Check one" }, { "  Working", "└ Check one" }, 0 },
    { { "Working" }, { "", "  Working" }, 1 },
    { {}, { "", "" } },
    { { "Questions", "Choose a model" }, { "  Questions", "  Choose a model" } },
  }) do
    publish(case[1])
    eq(shown(), case[2])
    eq(spinner_row(), case[3])
    eq(vim.fn.line("w0", window), before)
    eq(status.window, status_window)
    eq(vim.api.nvim_win_get_height(status.window), 2)
    eq(vim.api.nvim_get_current_win(), composer)
  end
  local wrapped = "Working" .. (" more"):rep(math.ceil(vim.api.nvim_win_get_width(status.window) / 5))
  publish({ wrapped })
  eq(shown(), { "  " .. wrapped })
  eq(spinner_row(), 0)
  eq(vim.api.nvim_win_get_height(status.window), 2)
end

T["status_view_keeps_the_spinner_visible_below_wrapped_staging"] = function()
  vim.o.columns, vim.o.lines = 60, 40
  local layout = require("forge.views.harness.layout")
  local transcript_buffer, transcript_window, _, composer_window = layout.open("status-staging-overflow")
  local status = require("forge.views.harness.status_view").new({
    transcript = { document = "status-staging-overflow", buffer = transcript_buffer },
    transcript_window = transcript_window, composer_window = composer_window,
    alive = function() return true end, notice = error, recover = function() end,
  })
  MiniTest.finally(function() pcall(status.close, status) end)
  local staged = { "Steering active turn" }
  for _ = 1, 8 do staged[#staged + 1] = "• " .. ("pending steer "):rep(7) end
  status.snapshot = { block = {
    { text = staged },
    { text = { "" } },
    { text = { "Working" }, metadata = { status = { row = 0, animated = true } } },
  } }
  status:render()
  local working = assert(buffer.find_row(status.buffer, "Working"))
  local spinner = vim.api.nvim_buf_get_extmark_by_id(status.buffer, status.animation_namespace, 1, {})
  eq(spinner[1], working - 1)
  local top = vim.fn.line("w0", status.window)
  local height = vim.api.nvim_win_text_height(status.window, { start_row = top - 1, end_row = working - 1 }).all
  eq(top > 1 and top < working and height <= vim.api.nvim_win_get_height(status.window), true)
  eq(vim.api.nvim_get_current_win(), composer_window)
end

T["check_tree_spinners_share_clock_and_retire_completed_marks"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local current_time, tick, period = 0, nil, nil
  local status
  stub(vim.uv, "now", function() return current_time end)
  stub(require("forge.infra.render_loop"), "every", function(interval, callback)
    period = interval
    tick = function() callback(current_time) end
    return function() tick = nil end
  end)
  local layout = require("forge.views.harness.layout")
  local transcript_buffer, transcript_window, _, composer_window = layout.open("check-spinners")
  status = require("forge.views.harness.status_view").new({
    transcript = { document = "check-spinners", buffer = transcript_buffer },
    transcript_window = transcript_window, composer_window = composer_window,
    alive = function() return true end, notice = error, recover = function() end,
  })
  MiniTest.finally(function() pcall(status.close, status) end)
  local prefix = "  ├ "
  local function snapshot(completed)
    return { block = { { text = {
      "Working · 1s", "└ Checking · 0/2 finished", prefix .. (completed and "✓ first" or "⠋ first"),
      "  └ ⠋ second", "    └ literal ⠋ output",
    }, metadata = {
      status = { row = 0, animated = true, hint = "working" },
      decoration = {
        { range = { start = { row = 3, column = #prefix }, ["end"] = { row = 3, column = #prefix + #"⠋" } },
          capture = "ForgeTimelineStatusSpinner" },
      },
    } } } }
  end
  local running = snapshot(false)
  table.insert(running.block[1].metadata.decoration, {
    range = { start = { row = 2, column = #prefix }, ["end"] = { row = 2, column = #prefix + #"⠋" } },
    capture = "ForgeTimelineStatusSpinner",
  })
  status.snapshot = running
  status:render()
  local function marks()
    return vim.api.nvim_buf_get_extmarks(status.buffer, status.animation_namespace, 0, -1, { details = true })
  end
  local initial = marks()
  eq(#initial, 3)
  eq(initial[2][2], 2)
  eq(initial[2][3], #prefix)
  eq(initial[2][4].virt_text_pos, "overlay")
  eq(initial[2][4].virt_text[1][2], "ForgeStatusHint")
  eq(initial[1][4].virt_text[1][2], "ForgeTimelineStatusSpinner")
  eq(initial[2][4].virt_text[1][1], "◐")
  eq(period, 64)
  local writes = {}
  local set_mark = vim.api.nvim_buf_set_extmark
  stub(vim.api, "nvim_buf_set_extmark", function(buf, namespace, row, column, options)
    if namespace == status.animation_namespace then writes[#writes + 1] = options.id end
    return set_mark(buf, namespace, row, column, options)
  end)
  current_time = 64
  tick()
  wait_until(function() return marks()[1][4].virt_text[1][1] == "⠙" end, "status spinner did not advance")
  eq(marks()[2][4].virt_text[1][1], "◐")
  eq(writes, { 1 })
  local text = buffer.lines(status.buffer)
  for index, frame in ipairs({ "◓", "◑", "◒", "◐" }) do
    current_time = index * 128
    tick()
    wait_until(function() return marks()[2][4].virt_text[1][1] == frame end, "circle spinner did not advance")
    eq(marks()[3][4].virt_text[1][1], frame)
  end
  eq(buffer.lines(status.buffer), text)
  eq(vim.api.nvim_get_current_win(), composer_window)
  status.snapshot = snapshot(true)
  status:render()
  eq(#marks(), 2)
  eq(marks()[2][2], 3)
  local waiting = snapshot(true)
  waiting.block[1].metadata.status = { row = 0, animated = false, hint = "question" }
  status.snapshot = waiting
  status:render()
  eq(marks()[1][4].virt_text[1][1], "◷")
  eq(period, 128)
  current_time = 640
  tick()
  wait_until(function() return marks()[2][4].virt_text[1][1] == "◓" end, "check spinner stopped during a question")
  eq(marks()[1][4].virt_text[1][1], "◷")
  status:suspend(true)
  eq(#marks(), 0)
end

T["harness_status_view"] = function()
  vim.o.columns, vim.o.lines = 120, 42
  require("forge.infra.highlights").setup()
  local forge_buffer = require("forge.buffer")
  local layout = require("forge.views.harness.layout")
  local StatusView = require("forge.views.harness.status_view")
  local transcript_buffer, transcript_window, composer_buffer, composer_window = layout.open("status-test")
  local transcript = forge_buffer.open("status-test", { buffer = transcript_buffer, generated = true,
    expected_changedtick = vim.api.nvim_buf_get_changedtick(transcript_buffer), preserve_view = true })
  assert(forge_buffer.apply_snapshot(transcript, { document = "status-test", revision = 0, block = {
    { id = "history", text = vim.tbl_map(tostring, vim.fn.range(1, 100)), metadata = { target = {}, decoration = {}, editable_region = {} } },
  } }).kind == "Applied")
  local commands = require("forge.shared.view_command_set").new()
  require("forge.shared.view_command_set").register(commands, "cancel", function() end)
  require("forge.shared.view_command_set").register(commands, "reopen_question", function() end)
  local view = StatusView.new({ transcript = transcript, transcript_window = transcript_window,
    composer_window = composer_window, alive = function() return true end,
    notice = function(message) error(message) end, recover = function() error("unexpected recovery") end })
  local separator = vim.wo[transcript_window].fillchars
  view:render({}, commands)
  local revision = 0
  local function publish(lines, animated)
    revision = revision + 1
    local blocks = #lines > 0 and { { id = "status", text = lines, metadata = {
      target = {}, decoration = {}, editable_region = {}, status = { row = 0, animated = animated or false, hint = "working" },
    } } } or {}
    local applied
    view:apply({ document = "status-test:status", revision = revision, block = blocks }, function(ok) applied = ok end)
    wait_until(function() return applied ~= nil end, "status view did not settle its publication", { timeout_ms = 3000 })
    assert(applied)
  end
  publish({})
  eq(vim.api.nvim_win_get_height(view.window), 2)
  vim.api.nvim_set_current_win(transcript_window)
  vim.api.nvim_win_set_cursor(transcript_window, { 20, 0 })
  vim.api.nvim_win_call(transcript_window, function() vim.fn.winrestview({ topline = 10 }) end)
  local cursor = vim.api.nvim_win_get_cursor(transcript_window)
  vim.api.nvim_set_current_win(composer_window)
  publish({ "Working · 3s", "Current thought" }, true)
  eq(vim.api.nvim_get_current_win(), composer_window)
  eq(cursor, vim.api.nvim_win_get_cursor(transcript_window))
  assert(vim.api.nvim_win_get_position(view.window)[1] < vim.api.nvim_win_get_position(composer_window)[1])
  eq(vim.api.nvim_win_get_config(view.window).focusable, false)
  eq(vim.api.nvim_win_get_height(view.window), 2)
  vim.cmd("wincmd w")
  assert(vim.api.nvim_get_current_win() ~= view.window)
  vim.cmd("wincmd w")
  assert(vim.api.nvim_get_current_win() == composer_window, vim.inspect({current=vim.api.nvim_get_current_win(),status=view.window,composer=composer_window,windows=vim.api.nvim_tabpage_list_wins(0)}))
  assert(table.concat(view.content.lines, "\n"):find("<C-c> cancel", 1, true))
  local window = view.window
  local height = vim.api.nvim_win_get_height(window)
  vim.api.nvim_win_call(window, function()
    vim.fn.winrestview({ lnum = 2, col = 3, topline = 2 })
  end)
  vim.api.nvim_exec_autocmds("WinScrolled", { pattern = tostring(window) })
  local pinned = vim.api.nvim_win_call(window, vim.fn.winsaveview)
  assert(pinned.topline == 1 and pinned.lnum == 1 and pinned.col == 0 and pinned.skipcol == 0
    and pinned.leftcol == 0 and pinned.topfill == 0, "status viewport did not stay pinned")
  assert(vim.api.nvim_get_current_win() == composer_window, "pinning status changed focus")
  assert(vim.deep_equal(cursor, vim.api.nvim_win_get_cursor(transcript_window)), "pinning status moved transcript")
  vim.wait(260, function() return false end, 20)
  assert(view.window == window and vim.api.nvim_win_get_height(window) == height)
  publish({ "Working · 4s" })
  eq(vim.api.nvim_win_get_height(view.window), 2)
  vim.api.nvim_set_current_win(transcript_window)
  vim.cmd("normal! 20GV25G")
  local anchor, selected = vim.fn.getpos("v"), vim.api.nvim_win_get_cursor(transcript_window)
  publish({ "Working · 5s", "Selection remains in history" })
  vim.api.nvim_win_call(view.window, function() vim.fn.winrestview({ lnum = 2, col = 2, topline = 2 }) end)
  vim.api.nvim_exec_autocmds("WinScrolled", { pattern = tostring(view.window) })
  eq(anchor, vim.fn.getpos("v"))
  eq(selected, vim.api.nvim_win_get_cursor(transcript_window))
  eq(vim.fn.mode(), "V")
  vim.cmd("normal! \27")
  vim.api.nvim_set_current_win(composer_window)
  view:render({ message_notice = { text = ("long λ notice\n"):rep(200) .. "last notice", failed = true } }, commands)
  assert(vim.api.nvim_buf_get_lines(view.buffer, -2, -1, false)[1]:find("last notice", 1, true))
  assert(vim.api.nvim_win_get_height(transcript_window) >= 1)
  view:open_details()
  eq(vim.api.nvim_get_current_buf(), view.details.buffer)
  assert(vim.api.nvim_buf_line_count(view.details.buffer) > 200)
  keymap.invoke("q")
  eq(vim.api.nvim_get_current_win(), composer_window)
  view:render({}, commands)
  view:suspend(true)
  assert(view.window == nil and vim.wo[transcript_window].fillchars == separator)
  view:suspend(false)
  assert(view.window ~= nil)
  publish({})
  eq(vim.api.nvim_win_get_height(view.window), 2)
  local reserved_window = view.window
  view:render({ rename_status = "Renaming" }, commands)
  assert(view.window ~= nil)
  view:render({}, commands)
  eq(view.window, reserved_window)
  -- Question previews reflow in the real status window without stealing composer focus.
  local question_context = { questions = { revision = 1, questions = {
    { content = { question = ("Choose the function behavior "):rep(12) }, resolution = { kind = "pending" } },
    { content = { question = ("Choose the empty input behavior "):rep(12) }, resolution = { kind = "pending" } },
  } } }
  local preview_cursor = vim.api.nvim_win_get_cursor(transcript_window)
  vim.cmd("topleft vnew")
  local preview_neighbor = vim.api.nvim_get_current_win()
  local preview_buffer = vim.api.nvim_get_current_buf()
  vim.api.nvim_win_set_width(preview_neighbor, 52)
  vim.api.nvim_set_current_win(composer_window)
  view:render(question_context, commands)
  assert(view.window ~= nil and #view.content.lines == 5)
  eq(view.content.lines[3]:find("│ ", 1, true), 1)
  eq(view.content.lines[5]:find("  ", 1, true), 1)
  local narrow_preview = view.content.lines[2]
  vim.api.nvim_win_set_width(preview_neighbor, 20)
  view:resize()
  assert(view.content.lines[2] ~= narrow_preview, "resizing did not reflow the question preview: " .. vim.inspect({
    columns = vim.o.columns, width = vim.api.nvim_win_get_width(view.window), previous = narrow_preview,
    current = view.content.lines[2],
  }))
  eq(view.content.lines[5]:sub(-#"…"), "…")
  for index = 2, 5 do
    local line_width = vim.api.nvim_win_call(view.window, function()
      return vim.fn.strdisplaywidth(view.content.lines[index])
    end)
    assert(line_width <= vim.api.nvim_win_get_width(view.window), view.content.lines[index])
  end
  assert(vim.api.nvim_win_text_height(view.window, { start_row = 1 }).all == 4,
    "question branches wrapped into more than two display lines each")
  assert(vim.api.nvim_get_current_win() == composer_window, "question preview changed focus")
  assert(vim.deep_equal(preview_cursor, vim.api.nvim_win_get_cursor(transcript_window)), "question preview moved transcript cursor")
  view:render({}, commands)
  eq(vim.api.nvim_win_get_height(view.window), 2)
  eq(view.content.lines, {})
  vim.api.nvim_win_close(preview_neighbor, true)
  vim.api.nvim_buf_delete(preview_buffer, { force = true })
  vim.api.nvim_buf_delete(view.buffer, { force = true })
  assert(view.closed)
  view:close()
  assert(not vim.api.nvim_buf_is_valid(view.buffer) and view.stop_animation == nil)
  forge_buffer.close(transcript)
  vim.api.nvim_buf_delete(composer_buffer, { force = true })
  dofile("nvim/lua/forge/tests/support/status_scroll.lua")
end

T["timeline_status"] = function()
  local forge_buffer = require("forge.buffer")
  local health = require("forge.views.harness.health")
  local spinner = require("forge.render.harness.timeline_status")
  local commands = require("forge.shared.view_command_set").new()
  local transcript_buffer, transcript_window, composer_buffer, composer_window = require("forge.views.harness.layout").open("status-transitions")
  local transcript = forge_buffer.open("status-transitions", { buffer = transcript_buffer, generated = true,
    expected_changedtick = vim.api.nvim_buf_get_changedtick(transcript_buffer), preserve_view = true })
  eq(forge_buffer.apply_snapshot(transcript, { document = transcript.document, revision = 0, block = {} }).kind, "Applied")
  local notices = {}
  local status = require("forge.views.harness.status_view").new({ transcript = transcript,
    transcript_window = transcript_window, composer_window = composer_window, alive = function() return true end,
    notice = function(message) notices[#notices + 1] = message end, recover = function() end })
  status:render({}, commands)
  local revision = 0
  local function publish(text, animated)
    revision = revision + 1
    local result
    status:apply({ document = transcript.document .. ":status", revision = revision, block = {
      { id = "status", text = { text }, metadata = { target = {}, decoration = {}, editable_region = {},
        status = { row = 0, animated = animated } } },
    } }, function(ok) result = ok end)
    wait_until(function() return result ~= nil end, "status view did not settle its publication", { timeout_ms = 3000 })
    assert(result)
  end
  local function mark()
    return vim.api.nvim_buf_get_extmark_by_id(status.buffer, status.animation_namespace, 1, { details = true })
  end
  eq(spinner.frame_at(0), "⠋")
  eq(spinner.frame_at(63), "⠋")
  eq(spinner.frame_at(64), "⠙")
  eq(spinner.frame_at(639), "⠏")
  eq(spinner.frame_at(640), "⠋")
  for _, phase in ipairs({ "Working", "Planning", "Revising plan", "Implementing", "Verifying", "Resolving", "Saving exchange", "Waiting for 2 agents" }) do
    publish(phase, true)
    assert(status.stop_animation and mark()[3].virt_text[1][1] ~= "◷")
    eq(status.animation_interval, 64)
  end
  for _, phase in ipairs({ "Paused", "Waiting for your answer", "Waiting for plan review", "Planning stopped", "Saving exchange failed" }) do
    publish(phase, false)
    assert(status.stop_animation == nil and mark()[3].virt_text[1][1] == "◷")
  end
  publish("Working", true)
  local state = { status = { kind = "working" } }
  status:render({ status_notice = { text = "Waiting for your approval", waiting = true, animated = false } }, commands)
  assert(status.stop_animation == nil and mark()[3].virt_text[1][1] == "◷")
  assert(table.concat(status.content.lines):find("Waiting for your approval", 1, true))
  state.connection_error = "Waiting for provider or tool · 30s without update"
  status:render({ status_notice = health.notice(state) }, commands)
  assert(table.concat(status.content.lines):find("30s without update", 1, true))
  state.host_error = "Stopped · lost connection"
  status:render({ status_notice = health.notice(state) }, commands)
  eq(status.stop_animation, nil)
  status:render({}, commands)
  local first = mark()[3].virt_text[1][1]
  local text = buffer.lines(status.buffer)
  local calls = { clear = 0, read = 0 }
  local clear, read = vim.api.nvim_buf_clear_namespace, vim.api.nvim_buf_get_lines
  vim.api.nvim_buf_clear_namespace = function(...) calls.clear = calls.clear + 1 return clear(...) end
  vim.api.nvim_buf_get_lines = function(...) calls.read = calls.read + 1 return read(...) end
  wait_until(function() return mark()[3].virt_text[1][1] ~= first end, "status spinner did not advance", { timeout_ms = 600 })
  vim.api.nvim_buf_clear_namespace, vim.api.nvim_buf_get_lines = clear, read
  assert(calls.clear == 0 and calls.read == 0)
  eq(text, buffer.lines(status.buffer))
  local result
  status:apply({ document = transcript.document .. ":status", revision = revision + 1, block = {
    { id = "bad", text = { "bad" }, metadata = { target = {}, decoration = {}, editable_region = {}, status = { row = 2, animated = true } } },
  } }, function(ok) result = ok end)
  wait_until(function() return result ~= nil end, "status view did not settle the invalid publication", { timeout_ms = 3000 })
  assert(not result)
  eq(text, buffer.lines(status.buffer))
  status:close()
  forge_buffer.close(transcript)
  vim.api.nvim_buf_delete(composer_buffer, { force = true })
end


-- Neovim draws no window by itself while Command-line mode reads a line, so a status published
-- while the user sat at a `:` prompt stayed at its old text until the prompt was left, and an
-- approval could expire unseen. The status split shows each publication at once instead.
T["status_publications_draw_at_a_command_line_prompt"] = function()
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE" })
  MiniTest.finally(function() pcall(child.stop) end)
  child.o.columns, child.o.lines = 80, 20
  child.lua([[
    vim.opt.runtimepath:prepend(vim.fn.getcwd() .. "/nvim")
    local layout = require("forge.views.harness.layout")
    local transcript_buffer, transcript_window, _, composer_window = layout.open("command-line-status")
    _G.status_view = require("forge.views.harness.status_view").new({
      transcript = { document = "command-line-status", buffer = transcript_buffer },
      transcript_window = transcript_window, composer_window = composer_window,
      alive = function() return true end, notice = error, recover = function() end,
    })
    _G.publish = function(revision, text)
      _G.status_view:apply({ document = "command-line-status:status", revision = revision, block = { { id = "status",
        text = { text }, metadata = { target = {}, decoration = {}, editable_region = {},
          status = { row = 0, animated = false, hint = "working" } } } } }, function() end)
    end
    _G.publish(1, "Working 1s")
  ]])
  local function screen() return table.concat(vim.tbl_map(table.concat, child.get_screenshot({ redraw = false }).text), "\n") end
  wait_until(function() return screen():find("Working 1s", 1, true) ~= nil end, "the first status never drew")
  child.type_keys(":ec")
  eq(child.api.nvim_get_mode().mode, "c")
  child.lua("_G.publish(2, 'Waiting for your approval')")
  wait_until(function() return screen():find("Waiting for your approval", 1, true) ~= nil end,
    "the status split did not draw while the editor was at a `:` prompt")
  -- The prompt and its text survive the redraw.
  local command_row = vim.split(screen(), "\n")[20]
  eq({ child.api.nvim_get_mode().mode, child.fn.getcmdline(), vim.trim(command_row) }, { "c", "ec", ":ec" })
end

-- The hand-off flag in the recorded host status tells the transcript that a queued turn
-- follows the settled exchange; ordinary work and an empty status report no hand-off.
T["recorded_hand_off_status_reports_the_hand_off"] = function()
  local layout = require("forge.views.harness.layout")
  local transcript_buffer, transcript_window, _, composer_window = layout.open("status-handoff")
  local status = require("forge.views.harness.status_view").new({
    transcript = { document = "status-handoff", buffer = transcript_buffer },
    transcript_window = transcript_window, composer_window = composer_window,
    alive = function() return true end, notice = error, recover = function() end,
  })
  MiniTest.finally(function() pcall(status.close, status) end)
  eq(status:handoff(), false)
  local snapshot = vim.json.decode(table.concat(vim.fn.readfile("nvim/lua/forge/tests/fixtures/protocol/status-handoff.json"), "\n"))
  local applied
  status:apply(snapshot, function(ok) applied = ok end)
  wait_until(function() return applied ~= nil end, "status view did not settle its publication")
  eq(applied, true)
  eq(status:handoff(), true)
  snapshot.revision = snapshot.revision + 1
  snapshot.block[1].metadata.status.handoff = nil
  applied = nil
  status:apply(snapshot, function(ok) applied = ok end)
  wait_until(function() return applied ~= nil end, "status view did not settle its publication")
  eq(status:handoff(), false)
end


T["status_caps_at_twelve_rows_and_shrinks_during_stop"] = function()
  vim.o.lines = 40
  local layout = require("forge.views.harness.layout")
  local transcript_buffer, transcript_window, _, composer_window = layout.open("status-stopping")
  local status = require("forge.views.harness.status_view").new({
    transcript = { document = "status-stopping", buffer = transcript_buffer },
    transcript_window = transcript_window, composer_window = composer_window,
    alive = function() return true end, notice = error, recover = function() end,
  })
  MiniTest.finally(function() pcall(status.close, status) end)
  local recorded = vim.json.decode(table.concat(vim.fn.readfile("nvim/lua/forge/tests/fixtures/protocol/status-stopping.json"), "\n"))
  local revision = recorded.revision
  local function publish(rows, stopping)
    local snapshot = vim.deepcopy(recorded)
    revision = revision + 1
    snapshot.revision = revision
    local block = snapshot.block[1]
    block.text = rows
    block.metadata.decoration = {}
    block.metadata.status.stopping = stopping or nil
    if #rows == 0 then snapshot.block = {} end
    local applied
    status:apply(snapshot, function(ok) applied = ok end)
    wait_until(function() return applied ~= nil end, "status view did not settle its publication")
    eq(applied, true)
  end
  local function height() return status.window and vim.api.nvim_win_get_height(status.window) end
  local workers = { "Waiting for agents" }
  for index = 1, 16 do workers[#workers + 1] = "Worker " .. index end
  publish(workers, false)
  eq(height(), 12)
  eq(vim.api.nvim_buf_line_count(status.buffer), #workers)
  local children = vim.list_slice(recorded.block[1].text, 2)
  publish(vim.list_extend({ "Waiting for agents · 2 running" }, children), false)
  eq(height(), 3)
  local applied
  revision = revision + 1
  status:apply(vim.tbl_extend("force", recorded, { revision = revision }), function(ok) applied = ok end)
  wait_until(function() return applied ~= nil end, "status view did not settle the recorded stop")
  eq({ applied, height() }, { true, 3 })
  publish({ "Stopped", children[2] }, true)
  eq(height(), 2)
  publish({ "Stopped" }, true)
  eq(height(), 2)
  publish({}, false)
  eq(height(), 2)
end


T["work_after_stop_uses_the_current_status_height"] = function()
  local layout = require("forge.views.harness.layout")
  local transcript_buffer, transcript_window, _, composer_window = layout.open("status-stop-handover")
  local status = require("forge.views.harness.status_view").new({
    transcript = { document = "status-stop-handover", buffer = transcript_buffer },
    transcript_window = transcript_window, composer_window = composer_window,
    alive = function() return true end, notice = error, recover = function() end,
  })
  MiniTest.finally(function() pcall(status.close, status) end)
  local recorded = vim.json.decode(table.concat(vim.fn.readfile("nvim/lua/forge/tests/fixtures/protocol/status-stopping.json"), "\n"))
  recorded.document = "status-stop-handover:status"
  local revision = recorded.revision
  local function publish(rows, presentation)
    local snapshot = vim.deepcopy(recorded)
    revision = revision + 1
    snapshot.revision = revision
    local block = snapshot.block[1]
    block.text = rows
    block.metadata.decoration = {}
    block.metadata.status.stopping = presentation.stopping or nil
    block.metadata.status.animated = presentation.animated
    local applied
    status:apply(snapshot, function(ok) applied = ok end)
    wait_until(function() return applied ~= nil end, "status view did not settle its publication")
    eq(applied, true)
  end
  local function placement()
    return { vim.fn.win_screenpos(status.window)[1], vim.api.nvim_win_get_height(status.window) }
  end
  local children = vim.list_slice(recorded.block[1].text, 2)
  publish(vim.list_extend({ "Working · 12s" }, children), { animated = true })
  local working = placement()
  eq(working[2], 3)
  publish({ "Stopped" }, { animated = false, stopping = true })
  local stopping = placement()
  eq(stopping[2], 2)
  publish({ "Compacting · 0s" }, { animated = true })
  eq(placement(), stopping)
  publish({ "Compacting · 1s" }, { animated = true })
  eq(placement(), stopping)
  publish({ "Paused" }, { animated = false })
  eq(vim.api.nvim_win_get_height(status.window), 2)
end


-- The host reports when the next elapsed label changes, and the view asks for that change
-- once, at that delay. A one-second poll on the spinner tick drifted against the host's own
-- one-second gate and skipped a displayed second whenever the drift crossed a boundary.
T["refresh_follows_the_host_label_deadline"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local current_time = 0
  local timers = {}
  stub(vim.uv, "now", function() return current_time end)
  stub(vim.uv, "new_timer", function()
    local timer = { stopped = false }
    function timer:start(timeout, interval, callback) self.timeout, self.interval, self.callback = timeout, interval, callback end
    function timer:stop() self.stopped = true end
    function timer:close() self.closed = true end
    function timer:is_closing() return self.closed == true end
    timers[#timers + 1] = timer
    return timer
  end)
  local layout = require("forge.views.harness.layout")
  local transcript_buffer, transcript_window, _, composer_window = layout.open("label-deadline")
  local refreshes = 0
  local status = require("forge.views.harness.status_view").new({
    transcript = { document = "label-deadline", buffer = transcript_buffer },
    transcript_window = transcript_window, composer_window = composer_window,
    alive = function() return true end, notice = error, recover = function() end,
    refresh = function() refreshes = refreshes + 1 end,
  })
  MiniTest.finally(function() pcall(status.close, status) end)
  status.snapshot = { block = { { text = { "Working · 1s" }, metadata = {
    status = { row = 0, animated = true, hint = "working" }, decoration = {} } } } }
  status:render()
  local spinner = timers[#timers]
  -- The spinner never asks for labels, however long it runs.
  current_time = 5000
  spinner.callback()
  vim.wait(0)
  eq(refreshes, 0)
  status:schedule_refresh(250)
  local deadline = timers[#timers]
  eq({ deadline.timeout, deadline.interval }, { 250, 0 })
  -- A later deadline replaces the pending one instead of adding a second request.
  status:schedule_refresh(600)
  eq(deadline.stopped, true)
  local replaced = timers[#timers]
  eq(replaced.timeout, 600)
  replaced.callback()
  wait_until(function() return refreshes == 1 end, "the deadline never requested a refresh")
  -- No running clock leaves nothing scheduled.
  status:schedule_refresh(100)
  local cancelled = timers[#timers]
  status:schedule_refresh(nil)
  eq(cancelled.stopped, true)
  cancelled.callback()
  vim.wait(0)
  eq(refreshes, 1)
end


-- A view whose host stopped or now serves another provider is no longer live, and its status rows
-- still say so, because that notice is how the view explains what happened and how to come back.
T["a_host_notice_stays_visible_after_the_view_stops_being_live"] = function()
  local forge_buffer = require("forge.buffer")
  local layout = require("forge.views.harness.layout")
  local StatusView = require("forge.views.harness.status_view")
  local transcript_buffer, transcript_window, _, composer_window = layout.open("status-host-notice")
  local transcript = forge_buffer.open("status-host-notice", { buffer = transcript_buffer, generated = true,
    expected_changedtick = vim.api.nvim_buf_get_changedtick(transcript_buffer), preserve_view = true })
  local live = true
  local view = StatusView.new({ transcript = transcript, transcript_window = transcript_window,
    composer_window = composer_window, alive = function() return live end,
    notice = function(message) error(message) end, recover = function() error("unexpected recovery") end })
  MiniTest.finally(function() pcall(view.close, view) end)
  local commands = require("forge.shared.view_command_set").new()
  live = false
  view:render({ status_notice = { text = "Presentation failed", animated = false } }, commands)
  eq(view.window, nil)
  view:render({ status_notice = { text = "Harness now serves Fixture 2.", animated = false, outlives_host = true } }, commands)
  eq(view.window ~= nil and vim.api.nvim_win_is_valid(view.window), true)
  eq(vim.api.nvim_buf_get_lines(view.buffer, 0, -1, false), { "  Harness now serves Fixture 2." })
end

return T
