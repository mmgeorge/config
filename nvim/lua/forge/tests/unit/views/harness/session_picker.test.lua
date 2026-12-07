-- Unit tests for `forge.views.harness.session_picker` (session_picker.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function preview_snapshot(lines)
  return { document = "session-preview", revision = 0, block = #lines == 0 and {} or {
    { id = "preview", text = lines, metadata = { decoration = {}, target = {}, editable_region = {} } },
  } }
end

---@class SessionPickerFixture
---@field spec fun(): table the specification the session picker last gave the shared picker
---@field is_open fun(): boolean whether the shared picker is still open
---@field rendered table[] every preview render as `{ snapshot = ..., visible_height = ... }`
---@field requests RecordedRequest[]
---@field option fun(session_id: string): table the Workspace option that lists `session_id`

---Open the session picker over a stubbed shared picker and preview, listing `entry_list`.
---The case then drives the picker's own callbacks, which is the behavior these cases verify.
---@param current_session table the session shown in the calling view
---@param entry_list table[] the `session.list` reply
---@return SessionPickerFixture
local function open_session_picker(current_session, entry_list)
  local picker = require("forge.views.picker")
  local preview = require("forge.views.harness.session_preview")
  local picker_spec, picker_open = nil, false
  local rendered = {}
  stub(picker, "open", function(spec) picker_spec, picker_open = spec, true end)
  stub(picker, "update", function(spec) picker_spec = spec end)
  stub(picker, "is_open", function() return picker_open end)
  stub(picker, "close", function() picker_open = false end)
  stub(preview, "open", function() end)
  stub(preview, "close", function() end)
  stub(preview, "render", function(snapshot, visible_height)
    rendered[#rendered + 1] = { snapshot = snapshot, visible_height = visible_height }
  end)
  require("forge.session").harness.session = current_session
  local requests = mock_client.respond({
    ["session.list"] = entry_list,
    ["session.preview"] = function(spec, callback) callback(preview_snapshot({ "preview " .. spec.params.session_id })) end,
  })
  require("forge.views.harness.session_picker").open({ transcript_win = vim.api.nvim_get_current_win() })
  return {
    spec = function() return picker_spec end,
    is_open = function() return picker_open end,
    rendered = rendered,
    requests = requests,
    option = function(session_id)
      return assert(vim.iter(picker_spec.page_list[1].option_list):find(function(option) return option.id == session_id end),
        "session picker did not list " .. session_id)
    end,
  }
end

T["session_picker_orders_each_group_by_last_activity"] = function()
  local fixture = open_session_picker({ id = "active" }, {
    { id = "new", created_at_ms = 5, last_activity_at_ms = 10 },
    { id = "fallback", created_at_ms = 4 },
    { id = "same", created_at_ms = 4, last_activity_at_ms = 10 },
    { id = "recent", created_at_ms = 3, last_activity_at_ms = 20 },
    { id = "pinned", created_at_ms = 2, last_activity_at_ms = 8, pinned = true },
    { id = "active", created_at_ms = 1, last_activity_at_ms = 6, active = true },
  })

  eq(vim.tbl_map(function(option) return option.id end, fixture.spec().page_list[1].option_list),
    { "active", "pinned", "recent", "new", "same", "fallback" })
end

T["lease_recovery_browses_all_sessions_without_resuming_preview_only_rows"] = function()
  local picker = require("forge.views.picker")
  local preview = require("forge.views.harness.session_preview")
  local workspace = vim.fn.getcwd()
  local leased = { id = "leased", name = "Leased", provider = "mock", workspace = workspace }
  local compatible = { id = "compatible", name = "Compatible", provider = "mock", workspace = workspace }
  local other_provider = { id = "provider", name = "Other provider", provider = "fixture_beta", workspace = workspace }
  local other_worktree = { id = "worktree", name = "Other worktree", provider = "mock", workspace = workspace .. "-other" }
  local scopes, warnings = {}, {}
  local selected, selection_mode, previewed
  stub(preview, "open", function() end)
  stub(preview, "close", function() end)
  stub(preview, "render", function(snapshot) previewed = snapshot.id end)
  stub(require("forge.infra.notifications"), "warn", function(message) warnings[#warnings + 1] = message end)
  mock_client.respond({
    ["session.list"] = function(request, callback)
      local scope = request.params.scope
      scopes[#scopes + 1] = scope
      local rows = { leased, compatible, other_provider,
        { id = "empty", provider = "mock", workspace = workspace, has_conversation = false },
        { id = "archived", provider = "mock", workspace = workspace, archived = true },
      }
      if scope == "all" then rows[#rows + 1] = other_worktree end
      callback(vim.deepcopy(rows))
    end,
    ["session.preview"] = function(request, callback) callback({ id = request.params.session_id }) end,
  })
  require("forge.views.harness.session_picker").open({ transcript_win = vim.api.nvim_get_current_win() }, {
    leased_id = leased.id,
    disabled_reason = function(entry)
      if entry.provider ~= "mock" or entry.workspace ~= workspace then return "Preview only" end
    end,
    on_select = function(entry, selection)
      selected, selection_mode = entry.id, selection.open_mode
      selection.close()
    end,
  })
  MiniTest.finally(function() pcall(picker.close, true) end)
  local instance = picker._state_for_test()
  eq(scopes, { "repo" })
  eq(instance.spec.title, "Select Session")
  eq(instance.spec.page_navigation, "tabs")
  eq(vim.tbl_map(function(action) return action.command or action.id end, instance.spec.page_list[1].action_list),
    { "fork", "toggle-pin", "select", "select_tab", "archive", "delete", "show-archive" })
  eq(#instance.spec.page_list[1].option_list, 3)
  eq(instance.spec.page_list[1].option_list[3].value.id, other_provider.id)
  eq(instance.spec.page_list[1].option_list[3].columns[3], "Other provider (preview only)")
  keymap.invoke("<Tab>", { buffer = instance.buf })
  eq(scopes, { "repo", "all" })
  eq(instance.spec.page_list[2].option_list[4].columns[3], "Other worktree (preview only)")
  for _ = 1, 3 do keymap.invoke("<Down>", { buffer = instance.buf }) end
  eq(previewed, other_worktree.id)
  keymap.invoke("<CR>", { buffer = instance.buf })
  keymap.invoke("f", { buffer = instance.buf })
  eq(#warnings, 2)
  eq(selected, nil)
  eq(picker.is_open("sessions"), true)
  keymap.invoke("<Up>", { buffer = instance.buf })
  keymap.invoke("<Up>", { buffer = instance.buf })
  keymap.invoke("<S-CR>", { buffer = instance.buf })
  eq(selected, compatible.id)
  eq(selection_mode, "tab")
end

T["active_session_offers_fork_or_retry_and_f_targets_the_highlighted_row"] = function()
  local workspace = vim.fn.getcwd()
  local fixture = open_session_picker({ id = "current", provider = "mock", workspace = workspace }, {
    { id = "current", provider = "mock", workspace = workspace, active = true },
    { id = "saved", provider = "mock", workspace = workspace },
  })
  local list = fixture.spec()
  local saved = fixture.option("saved")
  list.on_confirm({ option = fixture.option("current") })
  eq(vim.tbl_map(function(choice) return choice.value end, fixture.spec().page_list[1].option_list), { "fork", "retry" })
  local request
  stub(require("forge.client"), "request", function(spec) request = spec end)
  local shortcut = assert(vim.iter(list.page_list[1].action_list):find(function(action) return action.key == "f" end))
  shortcut.callback({ option = saved })
  eq(request.method, "session.fork")
  eq(request.params.session_id, "saved")
end

T["stop_targets_only_the_highlighted_host_active_session"] = function()
  local controller = require("forge.views.harness.controller")
  local picker = require("forge.views.picker")
  local session = require("forge.session")
  local navigation = require("forge.views.harness.session_navigation")
  local workspace = vim.fn.getcwd()
  local current = { id = "current", workspace = workspace, active = true }
  local target = { id = "target", workspace = workspace, active = true }
  local saved = { id = "saved", workspace = workspace }
  local stopped = {}
  stub(navigation, "session_stopped", function(id, epoch) stopped[#stopped + 1] = { id, epoch } end)
  stub(require("forge.views.harness.session_preview"), "render", function() end)
  local failure = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local requests = mock_client.respond({
    ["session.list"] = { current, target, saved },
    ["session.preview"] = {},
  }, { unknown = "record", unrecorded = { ["session.preview"] = true } })
  session.harness.session = current
  session.harness.transcript_win = vim.api.nvim_get_current_win()
  controller.open_session_picker()
  MiniTest.finally(function() pcall(picker.close, true) end)
  local instance = picker._state_for_test()
  keymap.invoke("<Down>", { buffer = instance.buf })
  keymap.invoke("S", { buffer = instance.buf })
  keymap.invoke("S", { buffer = instance.buf })
  eq(#requests, 2)
  eq(requests[2].spec, { method = "session.stop", session_id = "target" })
  requests[2].callback(nil, "Owner refused")
  eq(failure:messages(), { "Owner refused" })
  eq(stopped, {})
  keymap.invoke("S", { buffer = instance.buf })
  target.active = false
  requests[3].callback({ stopped = "target", runtime_epoch = "target-owner" })
  eq(stopped, { { "target", "target-owner" } })
  eq(requests[4].spec.method, "session.list")
  eq(instance.spec.page_list[1].option_list[2].section, "Inactive")
  keymap.invoke("S", { buffer = instance.buf })
  eq(#requests, 4)
end

T["session_picker"] = function()
  local forge = require("forge")
  local controller = require("forge.views.harness.controller")
  local layout = require("forge.views.harness.layout")
  local picker = require("forge.views.picker")
  local session = require("forge.session")
  local session_picker = require("forge.views.harness.session_picker")
  local datetime = require("forge.integrations.datetime")

  local function interaction(session_id, prompt)
    local interaction_id = session_id .. ":interaction"
    local turn_id = interaction_id .. ":turn"
    local message_id = turn_id .. ":message"
    local record = {
      id = interaction_id,
      session_id = session_id,
      ordinal = 1,
      prompt = prompt,
      state = "complete",
      attributed_diff_text = vim.NIL,
      checkpoint_diff_text = vim.NIL,
      created_at_ms = 1,
      completed_at_ms = 2,
      duration_ms = 1,
      token_count = 10,
      node_list = {
        {
          kind = "turn_content",
          id = message_id .. ":content",
          turn_id = turn_id,
          item = { kind = "message", id = message_id },
        },
      },
      turn = { {
        id = turn_id,
        state = { kind = "finished", outcome = "completed" },
        started_at_ms = 1,
        completed_at_ms = 2,
        token_count = 10,
        tool = { order = {}, item = {} },
        message = { {
          id = message_id,
          kind = "assistant",
          delivery = "final",
          text = "Preview response for " .. prompt,
        } },
        item = { { kind = "message", id = message_id } },
      } },
    }
    return record
  end

  local function snapshot(entry)
    local record = interaction(entry.id, "Preview " .. (entry.name == "" and "unnamed" or entry.name))
    return {
      session = entry,
      lines = { record.prompt, record.turn[1].message[1].text },
      status = { kind = "idle" },
      artifact = {},
      approval = {},
      capability = {},
      prompt_history = {},
      agent = { definition = {}, run = {}, turn = {} },
    }
  end

  forge.setup({ walkthrough_inventory = "sem", text_correction = { enabled = false }, harness = { provider = "mock" } })
  local state = session.harness
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win = layout.open()
  layout.attach_scroll_boundary(state.transcript_buf, state.transcript_win)
  controller.attach()

  local workspace = vim.fn.getcwd()
  local now = 1700000000
  datetime.now_override = function() return now end
  local entry_list = {
    { id = "beta", name = "Beta cleanup", workspace = workspace, provider = "mock", approval_mode = "ask",
      created_at_ms = (now - 3 * 3600) * 1000, last_activity_at_ms = (now - 2 * 3600) * 1000, artifact_count = 2 },
    { id = "active", name = "Architecture review", workspace = workspace, provider = "mock", approval_mode = "ask", created_at_ms = (now - 2 * 86400) * 1000, active = true, artifact_count = 0 },
    { id = "gamma", name = "Gamma migration", workspace = workspace, provider = "mock", approval_mode = "ask", active = true },
    { id = "remote", name = "Remote review", workspace = workspace .. "-other", provider = "mock", approval_mode = "ask", pinned = true },
  }
  state.session = entry_list[2]
  state.interaction = {}
  state.timeline = {}
  state.agent = { definition = {}, run = {}, turn = {} }
  local original_transcript_buf = state.transcript_buf
  local input_host = dofile("nvim/lua/forge/tests/support/input.lua").new(state)
  local request_list
  local deleted_session_id = nil
  local defer_preview = false
  local preview_callback_by_session = {}
  local function last_request(method)
    for request_index = #request_list, 1, -1 do
      if request_list[request_index].spec.method == method then return request_list[request_index].spec end
    end
    return nil
  end
  local function find_entry(session_id)
    return vim.iter(entry_list):find(function(candidate) return candidate.id == session_id end)
  end
  request_list = mock_client.respond({
    ["session.list"] = function(request_specification, callback)
      local params = request_specification.params or {}
      local result = vim.tbl_filter(function(entry)
        return not deleted_session_id or entry.id ~= deleted_session_id
      end, entry_list)
      if params.scope == "repo" then
        result = vim.tbl_filter(function(entry) return entry.workspace == workspace end, result)
      end
      callback(vim.deepcopy(result))
    end,
    ["session.preview"] = function(request_specification, callback)
      local params = request_specification.params or {}
      eq(request_specification.session_id, nil,
        { fail_reason = "preview reads saved history without routing through a session" })
      local entry = find_entry(params.session_id)
      if defer_preview then
        preview_callback_by_session[params.session_id] = function()
          callback(preview_snapshot(snapshot(entry).lines))
        end
      else
        callback(preview_snapshot(snapshot(entry).lines))
      end
    end,
    ["session.delete"] = function(request_specification, callback)
      deleted_session_id = request_specification.params.session_id
      callback({ deleted = request_specification.params.session_id })
    end,
    ["session.pin.set"] = function(request_specification, callback)
      local params = request_specification.params
      find_entry(params.session_id).pinned = params.pinned
      callback({ pinned = params.pinned })
    end,
    ["session.resume"] = function(request_specification, callback)
      callback(snapshot(vim.deepcopy(find_entry(request_specification.params.session_id))))
    end,
    -- Activation reconciles through the reconnect primitive after applying the resume snapshot.
    ["session.state.get"] = function(request_specification, callback)
      callback(snapshot(vim.deepcopy(find_entry(request_specification.session_id))))
    end,
    ["session.provider.model.list"] = function(_, callback) callback({}) end,
    ["session.input.get"] = function(request_specification, callback)
      input_host.request(request_specification.method, request_specification.params, callback)
    end,
  })

  session_picker.open({
    transcript_win = state.transcript_win,
    composer_win = state.composer_win,
    window_list = { state.transcript_win, state.composer_win },
    control_win = state.composer_win,
  })
  assert(picker.is_open("sessions"), "session search picker should open")
  eq(request_list[1].spec.params.scope, "repo", { fail_reason = "session search should default to the current workspace" })
  local active_picker = picker._state_for_test()
  local picker_bounds = require("forge.views.picker.layout").host_bounds(active_picker.spec.host.window_list)
  local expected_height = math.max(1, math.floor(picker_bounds.height * 0.35) - 2)
  eq(vim.api.nvim_win_get_height(active_picker.win), expected_height)
  eq(active_picker.spec.page_list[1].wrap_selection, false,
    { fail_reason = "session selection should stop at either end" })
  eq(vim.api.nvim_win_get_config(active_picker.win).title_pos, "left")
  eq(active_picker.spec.page_navigation, "tabs")
  eq(vim.tbl_map(function(page) return page.title end, active_picker.spec.page_list), { "Workspace", "All" })
  eq(active_picker.spec.page_list[1].column_headers, { " ", "Activity", "Session", "Harness", "Artifacts" })
  eq(active_picker.spec.page_list[2].column_headers, { " ", "Activity", "Session", "Harness", "Artifacts", "Workspace" })
  for _, page in ipairs(active_picker.spec.page_list) do
    eq(page.fixed_column, { index = 3, width_ratio = 0.4 })
  end
  eq(vim.tbl_map(function(entry) return entry.columns[5] end, active_picker.spec.page_list[1].option_list),
    { "", "", "2" })
  local frame = require("forge.views.picker.layout").build(active_picker.spec.page_list[1], 1, 100)
  local activity_column, active_column, inactive_column
  for _, line in ipairs(frame.lines) do
    activity_column = activity_column or line:find("Activity", 1, true)
    active_column = active_column or line:match("^%s*()Active$")
    inactive_column = inactive_column or line:match("^%s*()Inactive$")
  end
  assert(activity_column and active_column and inactive_column)
  eq({ active_column, inactive_column }, { activity_column, activity_column })
  assert(buffer.line(active_picker.buf, 1):find("[Workspace]  All", 1, true))
  eq(active_picker.spec.page_list[1].header_right, nil)
  assert(active_picker.spec.page_list[1].option_list[1].label:find("2 days ago", 1, true) == 1)
  assert(active_picker.spec.page_list[1].option_list[3].label:find("2 hours ago", 1, true) == 1)
  eq(active_picker.spec.page_list[1].option_list[3].columns[2], "2 hours ago")
  eq(vim.tbl_map(function(entry) return { entry.id, entry.section } end, active_picker.spec.page_list[1].option_list), {
    { "active", "Active" }, { "gamma", "Active" }, { "beta", "Inactive" },
  }, { fail_reason = "loaded sessions, including hidden ones, precede saved-only history" })
  local picker_state = require("forge.views.picker.state")
  picker_state.set_query(active_picker.state, active_picker.spec, "a")
  local matched = picker_state.page(active_picker.state, active_picker.spec).option_list
  eq(vim.tbl_map(function(entry) return entry.section end, matched), { "Active", "Active", "Inactive" },
    { fail_reason = "fuzzy scores must not move inactive matches above active matches" })
  picker_state.set_query(active_picker.state, active_picker.spec, "")
  eq(vim.api.nvim_get_current_win(), active_picker.win, { fail_reason = "session picker should start on options" })
  eq(vim.api.nvim_get_mode().mode, "n", { fail_reason = "session picker should start in normal mode" })
  eq(active_picker.frame.search_start, nil, { fail_reason = "normal-mode session picker should hide the search row" })
  eq(active_picker.search_win, nil, { fail_reason = "normal-mode session picker should not open search input" })
  local search_mapping = keymap.get("/")
  assert(search_mapping.callback ~= nil, "session picker should retain search access")
  search_mapping.callback()
  assert(active_picker.frame.search_start ~= nil, "entering search should reveal its row")
  eq(vim.api.nvim_win_get_height(active_picker.win), expected_height)
  eq(vim.api.nvim_get_current_win(), active_picker.search_win, { fail_reason = "/ should focus session search" })
  vim.cmd("stopinsert")
  vim.api.nvim_exec_autocmds("InsertLeave", { buffer = active_picker.search_buf })
  wait_until(function() return active_picker.search_win == nil end, "leaving an empty search should close its input")
  eq(active_picker.frame.search_start, nil, { fail_reason = "empty search row should disappear in normal mode" })
  eq(vim.api.nvim_get_current_win(), active_picker.win, { fail_reason = "empty search should return focus to options" })
  search_mapping.callback()
  assert(active_picker.search_win ~= nil, "search should reopen after the empty row disappears")
  ---@return string text of the float that previews the highlighted session, empty when none shows
  local function preview_text()
    for _, window in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
      local window_config = vim.api.nvim_win_get_config(window)
      if window_config.relative ~= "" and window_config.focusable == false and window ~= active_picker.win then
        return buffer.text(vim.api.nvim_win_get_buf(window))
      end
    end
    return ""
  end
  eq(vim.api.nvim_win_get_buf(state.transcript_win), original_transcript_buf,
    { fail_reason = "session search must draw its preview over the transcript, not in its window" })
  eq(preview_text(), "", { fail_reason = "the current session's own transcript needs no preview" })
  buffer.set(active_picker.search_buf, { "gamma" })
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = active_picker.search_buf })
  assert(preview_text():find("Preview Gamma migration", 1, true) ~= nil,
    "the highlighted session should be previewed over the transcript")
  local live_record = interaction("active", "Live update while preview is open")
  state.interaction = { live_record }
  state.timeline = { { kind = "exchange", id = live_record.id, created_at_ms = 1, exchange = live_record } }
  controller.render(true)
  eq(vim.api.nvim_win_get_buf(state.transcript_win), original_transcript_buf,
    { fail_reason = "background Harness renders keep the transcript in its window" })
  assert(preview_text():find("Preview Gamma migration", 1, true) ~= nil,
    "background Harness renders must not overwrite the visible session preview")
  buffer.set(active_picker.search_buf, { "" })
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = active_picker.search_buf })
  keymap.invoke("J", { buffer = active_picker.search_buf })
  eq(deleted_session_id, nil, { fail_reason = "J should refuse to delete the active session" })
  assert(picker.is_open("sessions"), "refusing active-session deletion should keep search open")

  buffer.set(active_picker.search_buf, { "gamma" })
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = active_picker.search_buf })
  eq(vim.api.nvim_win_get_height(active_picker.win), expected_height,
    { fail_reason = "filtering sessions should preserve the fixed picker height" })
  assert(preview_text():find("Preview Gamma migration", 1, true) ~= nil,
    "fuzzy filtering should preview the selected matching session")
  eq(last_request("session.preview").params.session_id, "gamma",
    { fail_reason = "same-provider preview must keep the candidate identity in params" })
  eq(state.session.id, "active", { fail_reason = "preview must not resume its candidate" })
  vim.api.nvim_exec_autocmds("InsertLeave", { buffer = active_picker.search_buf })
  vim.wait(20, function() return false end, 5)
  assert(active_picker.search_win ~= nil and active_picker.frame.search_start ~= nil,
    "leaving a nonempty search should preserve the filter and input")

  defer_preview = true
  local preview_owner = state.session
  state.session = vim.tbl_extend("force", preview_owner, { id = "another-active-view" })
  buffer.set(active_picker.search_buf, { "beta" })
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = active_picker.search_buf })
  state.session = preview_owner
  buffer.set(active_picker.search_buf, { "gamma" })
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = active_picker.search_buf })
  preview_callback_by_session.gamma()
  preview_callback_by_session.beta()
  assert(preview_text():find("Preview Gamma migration", 1, true) ~= nil,
    "an older asynchronous preview must not replace the latest selection")
  defer_preview = false

  keymap.invoke("<Tab>", { mode = "i" })
  eq(last_request("session.list").params.scope, "all", { fail_reason = "Tab should switch to all workspaces" })
  active_picker = picker._state_for_test()
  eq(active_picker.state.page_index, 2)
  assert(buffer.line(active_picker.buf, 1):find("Workspace  [All]", 1, true))
  eq(#active_picker.spec.page_list[2].option_list, 4)
  eq(vim.tbl_map(function(entry) return entry.columns[5] end, active_picker.spec.page_list[2].option_list),
    { "", "", "", "2" })
  local function session_ids()
    return vim.tbl_map(function(entry) return entry.id end, active_picker.spec.page_list[2].option_list)
  end
  eq(session_ids(), { "active", "gamma", "remote", "beta" })
  local all_options = active_picker.spec.page_list[2].option_list
  eq(vim.tbl_map(function(entry) return entry.columns[1] end, all_options), { "", "", "", "" })
  eq(all_options[3].columns[3], "Remote review")
  vim.api.nvim_set_current_win(active_picker.win)
  -- Pinning advances past the selected row in the order the user was browsing.
  keymap.invoke("<Down>", { buffer = active_picker.buf })
  keymap.invoke("p", { buffer = active_picker.buf })
  eq(last_request("session.pin.set").params, { session_id = "gamma", pinned = true })
  eq(session_ids(), { "gamma", "active", "remote", "beta" })
  eq(picker_state.selected_option(active_picker.state, active_picker.spec).id, "remote")
  picker_state.set_query(active_picker.state, active_picker.spec, "a")
  local matches = picker_state.page(active_picker.state, active_picker.spec).option_list
  eq(vim.tbl_map(function(entry) return entry.id end, matches), { "gamma", "active", "beta" })
  picker_state.set_query(active_picker.state, active_picker.spec, "")
  keymap.invoke("p", { buffer = active_picker.buf })
  eq(last_request("session.pin.set").params, { session_id = "gamma", pinned = false })
  eq(session_ids(), { "active", "gamma", "remote", "beta" })
  eq(picker_state.selected_option(active_picker.state, active_picker.spec).id, "active")
  for _ = 1, 3 do keymap.invoke("<Down>", { buffer = active_picker.buf }) end
  keymap.invoke("p", { buffer = active_picker.buf })
  eq(last_request("session.pin.set").params, { session_id = "beta", pinned = true })
  eq(session_ids(), { "active", "gamma", "beta", "remote" })
  eq(picker_state.selected_option(active_picker.state, active_picker.spec).id, "remote")
  eq(active_picker.state.query_by_page.all, "",
    { fail_reason = "All should have its own search query" })
  vim.api.nvim_set_current_win(active_picker.win)
  keymap.invoke("<Tab>")
  eq(last_request("session.list").params.scope, "repo")
  eq(active_picker.state.page_index, 1)
  eq(active_picker.state.query_by_page.repo, "gamma",
    { fail_reason = "returning to Workspace should restore its query" })
  keymap.invoke("<Right>")
  eq(active_picker.state.page_index, 2)
  keymap.invoke("/")
  buffer.set(active_picker.search_buf, { "remote" })
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = active_picker.search_buf })
  keymap.invoke("<CR>", { mode = "i" })
  assert(picker.is_open("sessions"), "cross-repository history should preview without resuming")
  eq(state.session.id, "active", { fail_reason = "cross-repository Enter should preserve the active session" })
  buffer.set(active_picker.search_buf, { "gamma" })
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = active_picker.search_buf })
  local picker_owner = state.session
  state.session = vim.tbl_extend("force", picker_owner, { id = "another-active-view" })
  keymap.invoke("J", { buffer = active_picker.search_buf })
  state.session = picker_owner
  eq(deleted_session_id, "gamma", { fail_reason = "J should delete the filtered session" })
  eq(last_request("session.delete").session_id, "active",
    { fail_reason = "deletion must retain the picker owner's context instead of the deletion target" })
  assert(picker.is_open("sessions"), "deletion should keep the session search open")

  active_picker = picker._state_for_test()
  buffer.set(active_picker.search_buf, { "beta" })
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = active_picker.search_buf })
  local original_tab = vim.api.nvim_get_current_tabpage()
  local original_tab_count = #vim.api.nvim_list_tabpages()
  keymap.invoke("<CR>", { mode = "i" })
  assert(not picker.is_open("sessions"), "resuming should close the session search")
  local resumed = session.harness
  eq(resumed.session.id, "beta", { fail_reason = "Enter should resume the selected same-repository session" })
  eq(vim.api.nvim_get_current_tabpage(), original_tab)
  eq(#vim.api.nvim_list_tabpages(), original_tab_count,
    { fail_reason = "resuming a session should not create a tab" })
  eq(vim.api.nvim_win_get_buf(resumed.transcript_win), resumed.transcript_buf,
    { fail_reason = "the resumed session should replace the transcript pane, not draw over it" })
  eq(vim.api.nvim_buf_is_valid(original_transcript_buf), true,
    { fail_reason = "the session left behind keeps its transcript" })

  entry_list[#entry_list + 1] = { id = "tab-target", name = "New tab target", workspace = workspace, provider = "mock" }
  buffer.set(resumed.composer_buf, { "Keep this draft" })
  session_picker.open({ transcript_win = resumed.transcript_win,
    window_list = { resumed.transcript_win, resumed.composer_win }, control_win = resumed.composer_win })
  active_picker = picker._state_for_test()
  keymap.invoke("/", { buffer = active_picker.buf })
  buffer.set(active_picker.search_buf, { "New tab target" })
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = active_picker.search_buf })
  keymap.invoke("<S-CR>", { mode = "i" })
  eq(picker.is_open("sessions"), false)
  local opened = session.harness
  eq(opened.session.id, "tab-target")
  eq(vim.api.nvim_get_current_tabpage(), opened.timeline_tab)
  eq(#vim.api.nvim_list_tabpages(), original_tab_count + 1)
  eq(resumed.timeline_tab, original_tab)
  eq(vim.api.nvim_win_get_buf(resumed.transcript_win), resumed.transcript_buf)
  eq(buffer.lines(resumed.composer_buf), { "Keep this draft" })
end

T["enter_on_another_provider_session_switches_provider"] = function()
  local workspace = vim.fn.getcwd()
  local warnings = notify.capture({ min_level = vim.log.levels.WARN, notifications = true })
  local harness = require("forge.views.harness")
  local switch_starts, switch_request = false, nil
  stub(harness, "switch_provider", function(provider, destination)
    switch_request = { provider = provider, destination = destination }
    return switch_starts
  end)
  local fixture = open_session_picker(
    { id = "current", provider = "fixture_alpha", workspace = workspace },
    {
      { id = "current", provider = "fixture_alpha", workspace = workspace, created_at_ms = 2, active = true },
      { id = "other", provider = "fixture_beta", workspace = workspace, created_at_ms = 1 },
    })

  -- A switch that cannot start, such as one blocked by pending work, leaves the picker open.
  eq(fixture.spec().on_confirm({ option = fixture.option("other") }), false)
  eq(switch_request.provider, "fixture_beta")
  eq(switch_request.destination.kind, "resume")
  eq(switch_request.destination.session_id, "other")
  eq(switch_request.destination.persist_default, false)
  eq(switch_request.destination.open_mode, "current")
  eq(fixture.is_open(), true, { fail_reason = "a switch that did not start must keep the picker open" })

  switch_starts = true
  local select_tab = assert(vim.iter(fixture.spec().page_list[1].action_list):find(function(action)
    return action.command == "select_tab"
  end))
  select_tab.callback({ option = fixture.option("other") })
  eq(switch_request.destination.open_mode, "tab")
  eq(fixture.is_open(), false, { fail_reason = "a switch to a new tab closes the picker when it starts" })
  eq(require("forge.views.harness.session_picker")._state_for_test(), nil)
  eq(vim.tbl_filter(function(request) return request.spec.method == "session.resume" end, fixture.requests), {},
    { fail_reason = "the provider switch owns the resume request" })
  eq(warnings:messages(), {})
end

-- The deleted row stayed listed until the host confirmed the deletion and answered a new list
-- request, while a repeated delete key still targeted it or the row that followed. The row now
-- leaves the list when the delete is sent, so the selection moves to a row the user can see.
T["deleting_a_session_removes_its_row_at_once"] = function()
  local workspace = vim.fn.getcwd()
  local failures = notify.capture({ min_level = vim.log.levels.WARN, notifications = true })
  local listed = {
    { id = "current", provider = "fixture_alpha", workspace = workspace, created_at_ms = 3, active = true },
    { id = "first", provider = "fixture_alpha", workspace = workspace, created_at_ms = 2 },
    { id = "second", provider = "fixture_alpha", workspace = workspace, created_at_ms = 1 },
  }
  local fixture = open_session_picker(listed[1], listed)
  local delete_reply_list = {}
  local picker_session = require("forge.views.harness.session_picker")
  stub(require("forge.client"), "request", function(spec, callback)
    fixture.requests[#fixture.requests + 1] = { spec = spec, callback = callback }
    if spec.method == "session.delete" then delete_reply_list[#delete_reply_list + 1] = callback
    elseif spec.method == "session.list" then callback(vim.deepcopy(listed)) end
  end)
  local function listed_ids()
    return vim.tbl_map(function(option) return option.id end, fixture.spec().page_list[1].option_list)
  end
  local function delete(option)
    local action = vim.iter(fixture.spec().page_list[1].action_list):find(function(item) return item.id == "delete" end)
    assert(action).callback({ option = option })
  end
  local first = fixture.option("first")

  delete(first)
  eq(listed_ids(), { "current", "second" })
  -- The key repeats before the host answers; the row it named is gone, so nothing else is deleted.
  delete(first)
  eq(#delete_reply_list, 1)
  table.remove(listed, 2)
  delete_reply_list[1]({ deleted = "first" })
  eq(listed_ids(), { "current", "second" })

  -- A refused delete restores the row from the host's list.
  delete(fixture.option("second"))
  eq(listed_ids(), { "current" })
  delete_reply_list[2](nil, "session is in use")
  eq(listed_ids(), { "current", "second" })
  eq(failures:messages(), { "session is in use" })
  eq(picker_session._state_for_test() ~= nil, true)
end

T["preview_receives_the_rows_above_the_picker"] = function()
  local workspace = vim.fn.getcwd()
  local fixture = open_session_picker(
    { id = "current", provider = "fixture_alpha", workspace = workspace },
    { { id = "current", provider = "fixture_alpha", workspace = workspace, created_at_ms = 2, active = true },
      { id = "saved", provider = "fixture_alpha", workspace = workspace, created_at_ms = 1 } })
  fixture.spec().on_change({ page = { id = "repo" }, option = fixture.option("saved"), preview_height = 9 })
  eq(fixture.rendered, { { snapshot = preview_snapshot({ "preview saved" }), visible_height = 9 } },
    { fail_reason = "the preview must learn how many rows the picker leaves uncovered" })
end

T["the current session shows its own transcript instead of a preview"] = function()
  local workspace = vim.fn.getcwd()
  local hidden = 0
  stub(require("forge.views.harness.session_preview"), "hide", function() hidden = hidden + 1 end)
  local fixture = open_session_picker(
    { id = "current", provider = "fixture_alpha", workspace = workspace },
    { { id = "current", provider = "fixture_alpha", workspace = workspace, created_at_ms = 1, active = true } })
  fixture.spec().on_change({ page = { id = "repo" }, option = fixture.option("current"), preview_height = 9 })
  eq({ fixture.rendered, hidden }, { {}, 1 })
  eq(vim.tbl_filter(function(request) return request.spec.method == "session.preview" end, fixture.requests), {})
end

-- The first listed row was highlighted, so a newer session's preview covered the transcript as
-- soon as the picker opened. The picker opens on the calling session's own row instead.
T["the picker opens with the current session highlighted"] = function()
  local workspace = vim.fn.getcwd()
  local fixture = open_session_picker(
    { id = "current", provider = "fixture_alpha", workspace = workspace },
    { { id = "newer", provider = "fixture_alpha", workspace = workspace, created_at_ms = 2, active = true },
      { id = "current", provider = "fixture_alpha", workspace = workspace, created_at_ms = 1, active = true } })
  wait_until(function() return fixture.spec() ~= nil end, "the session picker did not open")
  local page = fixture.spec().page_list[1]
  eq(page.option_list[page.selected_index or 1].id, "current")
end

T["session search hides empty sessions in both scopes"] = function()
  local workspace = vim.fn.getcwd()
  local fixture = open_session_picker({ id = "current", provider = "mock", workspace = workspace }, {
    { id = "current", provider = "mock", workspace = workspace, active = true, has_conversation = false },
    { id = "empty", provider = "mock", workspace = workspace, pinned = true, has_conversation = false },
    { id = "conversation", provider = "mock", workspace = workspace, has_conversation = true },
  })
  local function listed(page)
    return vim.tbl_map(function(option) return option.id end, fixture.spec().page_list[page].option_list)
  end
  eq(listed(1), { "conversation" })
  fixture.spec().on_change({ page = { id = "all" } })
  eq(listed(2), { "conversation" })
end

T["footer_and_help_describe_session_commands"] = function()
  local columns = vim.o.columns
  vim.o.columns = 120
  MiniTest.finally(function() vim.o.columns = columns end)
  require("forge.infra.config").setup({})
  local preview = require("forge.views.harness.session_preview")
  stub(preview, "open", function() end)
  stub(preview, "close", function() end)
  stub(preview, "render", function() end)
  local workspace = vim.fn.getcwd()
  require("forge.session").harness.session = { id = "current", provider = "fixture_alpha", workspace = workspace }
  mock_client.respond({
    ["session.list"] = { { id = "current", provider = "fixture_alpha", workspace = workspace, created_at_ms = 1, active = true } },
    ["session.preview"] = function(_, callback) callback(preview_snapshot({})) end,
  })
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close, true) end)
  require("forge.views.harness.session_picker").open({ transcript_win = vim.api.nvim_get_current_win() })
  wait_until(function() return picker.is_open("sessions") end, "session picker did not open")
  local instance = picker._state_for_test()
  local footer = vim.api.nvim_win_get_config(instance.win).footer[1][1]
  eq(vim.trim(footer), "? help  / search  p pin  <CR> select  <S-CR> new tab  A archive  J delete  <C-a> archived")
  for _, mapping in ipairs(vim.api.nvim_buf_get_keymap(instance.buf, "n")) do
    eq((mapping.desc or ""):find("planning", 1, true), nil, { fail_reason = mapping.lhs .. " says " .. tostring(mapping.desc) })
  end
  keymap.invoke("?", { buffer = instance.buf })
  local help = buffer.text(0)
  for _, description in ipairs({ "Switch Workspace and All sessions", "Open selected session", "Open selected session in a new tab", "Delete selected Harness session", "Pin or unpin selected session",
    "Search picker options", "Archive selected session", "Toggle viewing archived sessions" }) do
    assert(help:find(description, 1, true), "help omitted " .. description)
  end
end

T["archive_toggles_between_exclusive_session_lists"] = function()
  local picker = require("forge.views.picker")
  local preview = require("forge.views.harness.session_preview")
  local workspace = vim.fn.getcwd()
  local entry = { id = "saved", provider = "mock", workspace = workspace }
  local archived
  stub(preview, "open", function() end)
  stub(preview, "close", function() end)
  stub(preview, "render", function() end)
  stub(preview, "hide", function() end)
  require("forge.session").harness.session = { id = "current", provider = "mock", workspace = workspace }
  mock_client.respond({
    ["session.list"] = function(_, callback) callback({ vim.deepcopy(entry) }) end,
    ["session.preview"] = function(_, callback) callback(preview_snapshot({})) end,
    ["session.archive.set"] = function(request, callback)
      eq(request.params.session_id, "saved")
      archived = request.params.archived
      entry.archived = archived
      callback({ archived = archived })
    end,
  })
  require("forge.views.harness.session_picker").open({ transcript_win = vim.api.nvim_get_current_win() })
  MiniTest.finally(function() pcall(picker.close, true) end)
  local instance = picker._state_for_test()
  local function snapshot()
    local page = require("forge.views.picker.state").page(instance.state, instance.spec)
    return { #page.option_list, page.header_title }
  end
  eq(snapshot(), { 1 })
  keymap.invoke("A", { buffer = instance.buf })
  eq(archived, true)
  eq(snapshot(), { 0 })
  keymap.invoke("<C-a>", { buffer = instance.buf })
  eq(snapshot(), { 1, "Select Session · Archived" })
  keymap.invoke("<Tab>", { buffer = instance.buf })
  eq(snapshot(), { 1, "Select Session · Archived" })
  keymap.invoke("A", { buffer = instance.buf })
  eq(archived, false)
  eq(snapshot(), { 0, "Select Session · Archived" })
  keymap.invoke("<C-a>", { buffer = instance.buf })
  eq(snapshot(), { 1 })
end


T["a_session_shown_in_a_tab_after_host_loss_is_marked_disconnected"] = function()
  local workspace = vim.fn.getcwd()
  local session = require("forge.session")
  local diagnostic = require("forge.views.harness.diagnostic")
  local detached = session.new_harness_state()
  detached.session = { id = "detached", provider = "fixture_alpha", workspace = workspace }
  detached.transcript_win = vim.api.nvim_get_current_win()
  diagnostic.set(detached, "host_error", "Forge host stopped", { category = "host", recovery = "reconnect" })
  session.register_harness("detached", detached)
  local fixture = open_session_picker(
    { id = "current", provider = "fixture_beta", workspace = workspace },
    { { id = "current", provider = "fixture_beta", workspace = workspace, created_at_ms = 2, active = true },
      { id = "detached", provider = "fixture_alpha", workspace = workspace, created_at_ms = 1, active = false } })
  wait_until(function() return fixture.spec() ~= nil end, "the session picker did not open")
  eq({ fixture.option("detached").section, fixture.option("detached").columns[3] },
    { "Inactive", "[unnamed] (open, disconnected)" })
  eq(fixture.option("current").columns[3], "[unnamed] (current)")
end

return T
