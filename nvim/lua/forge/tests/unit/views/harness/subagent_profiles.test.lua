local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local eq = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function focused_text(buffer)
  local fragments = {}
  local namespace = vim.api.nvim_get_namespaces().ForgePicker
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(buffer, namespace, 0, -1, { details = true })) do
    local details = mark[4]
    if details.hl_group == "ForgePickerSelected" and details.end_row == mark[2] then
      fragments[#fragments + 1] = vim.api.nvim_buf_get_text(buffer, mark[2], mark[3], mark[2], details.end_col, {})[1]
    end
  end
  return table.concat(fragments, " ")
end

T["shows scoped Markdown sources and toggles through settings"] = function()
  local mock_client = require("forge.tests.support.mock_client")
  local session = require("forge.session")
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close) end)
  local source = {
    id = "source-id", name = "explore", scope = "user",
    path = "/fixture/explore.md", enabled = true, provider = "copilot",
  }
  local saved
  local snapshot = { sources = { source }, document = { profiles = {} } }
  mock_client.respond({
    ["agent.profile.get"] = snapshot,
    ["agent.profile.save"] = function(request, callback)
      saved = request.params
      source.enabled = saved.enabled
      callback(snapshot)
    end,
  })
  local window = vim.api.nvim_get_current_win()
  local state = session.new_harness_state()
  state.session = { id = "agent-picker", provider = "copilot" }
  require("forge.views.harness.subagent_profiles").open(
    state,
    { window_list = { window }, control_win = window }
  )
  local spec = assert(picker._state_for_test()).spec
  local row = spec.page_list[1].option_list[2]
  eq(row and row.section, "User")
  for _, action in ipairs(spec.action_list) do
    if action.id == "toggle-agent" then action.callback({ option = row }) end
  end
  eq(saved, { id = "source-id", mode = "global", enabled = false })
end

T["tabs between highlighted fields and applies the focused option"] = function()
  local mock_client = require("forge.tests.support.mock_client")
  local session = require("forge.session")
  local picker = require("forge.views.picker")
  local temp = require("forge.tests.support.temp")
  local keymap = require("forge.tests.support.keymap")
  MiniTest.finally(function() pcall(picker.close) end)
  local contents = { "---", "name: example", "---", "Prompt." }
  local path = temp.file("example-agent.md", contents)
  local source = {
    id = "source-id", name = "example", scope = "workspace", path = path, enabled = true,
    history = "fork", effective_provider = "codex",
    provider = "default", default_provider = "codex", provider_choices = { "default", "inherit", "copilot" },
  }
  local saved
  local snapshot = { sources = { source }, document = { profiles = {} } }
  mock_client.respond({
    ["agent.profile.get"] = snapshot,
    ["provider.model.pin.list"] = {},
    ["session.active.agent.model.list"] = function(request, callback)
      eq(request.params.provider, "copilot")
      callback({ capability = { fast_mode = true }, models = {
        { id = "fixture-model", reasoning = { "low", "high" }, default_reasoning = "low",
          context_window = { { id = "standard", label = "Standard" }, { id = "long_context", label = "Long" } },
          default_context_window = "standard", service_tiers = { "fast" } },
      } })
    end,
    ["agent.profile.save"] = function(request, callback)
      saved = request.params
      if saved.provider then source.provider, source.effective_provider = saved.provider, "copilot"
      else source.model_override = saved.model_override end
      callback(snapshot)
    end,
  })
  local window = vim.api.nvim_get_current_win()
  local function spec()
    return assert(picker._state_for_test()).spec
  end
  local function selected_field()
    return focused_text(assert(picker._state_for_test()).buf)
  end
  local state = session.new_harness_state()
  state.session = { id = "agent-model-fixture", provider = "copilot" }
  require("forge.views.harness.subagent_profiles").open(state, { window_list = { window }, control_win = window })
  local picker_win = assert(picker._state_for_test()).win
  local footer = vim.api.nvim_win_get_config(picker_win).footer[1][1]
  eq(footer:find("? help  . open file", 1, true) ~= nil, true)
  local row = spec().page_list[1].option_list[2]
  eq(row.section, "Workspace")
  eq(row.columns, { "● example", "Default · codex", "—", "Fork (emulated)" })
  eq(row.column_segments[4][2], { " (emulated)", "Comment" })
  eq(selected_field(), "Default · codex")
  keymap.invoke("<CR>")
  eq(spec().page_list[1].title, "Provider · example")
  eq(saved, nil)
  keymap.invoke("<Down>")
  keymap.invoke("<CR>")
  eq(saved, { id = "source-id", mode = "global", provider = "inherit" })
  eq(spec().page_list[1].option_list[2].columns, { "● example", "Inherit", "—", "Fork" })
  eq(selected_field(), "Inherit")
  keymap.invoke("<Tab>")
  eq(selected_field(), "Fork")
  keymap.invoke("<Tab>")
  eq(selected_field(), "Inherit")
  keymap.invoke("<CR>")
  eq(spec().page_list[1].title, "Provider · example")
  eq(spec().page_list[1].selected_index, 2)
  keymap.invoke("<Down>")
  keymap.invoke("<CR>")
  eq(saved, { id = "source-id", mode = "global", provider = "copilot" })
  eq(selected_field(), "copilot")
  keymap.invoke("<Tab>")
  eq(selected_field(), "Default")
  keymap.invoke("<CR>")
  eq(spec().page_list[1].title, "Select Model")
  eq(vim.tbl_map(function(option) return option.id end, spec().page_list[1].option_list), { "fixture-model" })
  keymap.invoke("<Right>")
  keymap.invoke("<Tab>")
  keymap.invoke("<Right>")
  keymap.invoke("<Tab>")
  keymap.invoke("<Right>")
  keymap.invoke("<CR>")
  eq(saved, { id = "source-id", mode = "global", model_provider = "copilot", model_override = {
    model = "fixture-model", effort = "high", context_window = "long_context", service_tier = "fast",
  } })
  eq(selected_field(), "fixture-model · high · long_context · fast")
  keymap.invoke("<Tab>")
  eq(selected_field(), "Fork")
  keymap.invoke("<Tab>")
  eq(selected_field(), "copilot")
  keymap.invoke("<Tab>")
  eq(selected_field(), "fixture-model · high · long_context · fast")
  keymap.invoke("<CR>")
  keymap.invoke("<CR>")
  eq(saved.model_override, {
    model = "fixture-model", effort = "high", context_window = "long_context", service_tier = "fast",
  })
  keymap.invoke("<BS>")
  eq(saved.model_override, vim.NIL)
  eq(selected_field(), "Default")
  eq(vim.fn.readfile(path), contents)
  keymap.invoke(".")
  eq(vim.api.nvim_buf_get_name(0), vim.fn.fnamemodify(path, ":p"))
  eq(vim.bo.buftype, "")
end

T["selects a named built-in profile and skips its Markdown action"] = function()
  local mock_client = require("forge.tests.support.mock_client")
  local session = require("forge.session")
  local picker = require("forge.views.picker")
  local profiles = require("forge.views.harness.subagent_profiles")
  local temp = require("forge.tests.support.temp")
  local keymap = require("forge.tests.support.keymap")
  MiniTest.finally(function() pcall(picker.close) end)

  local path = temp.file("example-agent.md", { "---", "name: example", "---", "Prompt." })
  local builtin = {
    id = "builtin:plan-implementor", name = "plan-implementor", scope = "builtin",
    enabled = true, provider = "inherit", provider_choices = { "inherit", "codex" },
  }
  local snapshot = { sources = {
    builtin,
    { id = "source-id", name = "example", scope = "workspace", path = path,
      enabled = true, provider = "inherit", provider_choices = { "inherit", "codex" } },
  } }
  local requests = mock_client.respond({
    ["agent.profile.get"] = snapshot,
    ["agent.profile.save"] = function(request, callback)
      builtin.enabled = request.params.enabled
      callback(snapshot)
    end,
  })
  local window = vim.api.nvim_get_current_win()
  local original_tab = vim.api.nvim_get_current_tabpage()
  local host = { window_list = { window }, control_win = window }
  local state = session.new_harness_state()
  state.session = { id = "agent-picker", provider = "copilot" }

  profiles.open(state, host)
  profiles.open(state, host, "plan-implementor")
  local page = assert(picker._state_for_test()).spec.page_list[1]
  local row = page.option_list[page.selected_index]
  eq(page.selected_index, 3)
  eq(row.id, builtin.id)
  eq(row.section, "Built-in")
  eq(row.value.path, nil)
  eq(assert(picker.capture_state()).selected_option_id_by_page["subagent-profiles"], builtin.id)

  keymap.invoke(".")
  eq(vim.api.nvim_get_current_tabpage(), original_tab)
  eq(picker.is_open("subagent-profiles"), true)
  for _, action in ipairs(assert(picker._state_for_test()).spec.action_list) do
    if action.id == "toggle-agent" then action.callback({ option = row }) end
  end
  eq(requests[3].spec.method, "agent.profile.save")
  eq(requests[3].spec.params, { id = builtin.id, mode = "global", enabled = false })
  page = assert(picker._state_for_test()).spec.page_list[1]
  eq(page.option_list[page.selected_index].label, "○ plan-implementor")

  profiles.open(state, host, "example")
  eq(picker.is_open("subagent-profiles"), false)
  eq(vim.api.nvim_buf_get_name(0), vim.fn.fnamemodify(path, ":p"))
end

T["switches profile scope and saves edits in the displayed scope"] = function()
  local mock_client = require("forge.tests.support.mock_client")
  local keymap = require("forge.tests.support.keymap")
  local picker = require("forge.views.picker")
  local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
  MiniTest.finally(function() pcall(picker.close) end)
  local source = { id = "worker", name = "worker", scope = "builtin", provider = "inherit", enabled = true }
  local snapshot = { mode = "global", sources = { source } }
  local saved
  mock_client.respond({
    ["agent.profile.get"] = snapshot,
    ["agent.profile.save"] = function(request, callback)
      saved = request.params
      if saved.set_mode then
        snapshot.mode = saved.set_mode
        source.provider = saved.set_mode == "provider" and "copilot" or "inherit"
      else
        source.enabled = saved.enabled
      end
      callback(snapshot)
    end,
  })
  local window = vim.api.nvim_get_current_win()
  local state = require("forge.session").new_harness_state()
  state.session = { id = "scope-fixture", provider = "fixture-main" }
  require("forge.views.harness.subagent_profiles").open(state, { window_list = { window }, control_win = window })
  local function rows()
    return assert(picker._state_for_test()).spec.page_list[1].option_list
  end
  eq(rows()[1].columns[2], "Global")
  keymap.invoke("<Up>")
  local function selected_field()
    return focused_text(assert(picker._state_for_test()).buf)
  end
  wait_until(function() return selected_field() == "Global" end, "Profile scope value was not highlighted")
  keymap.invoke("<CR>")
  eq(saved, { set_mode = "provider" })
  eq(rows()[1].columns[2], "Provider · fixture-main")
  eq(selected_field(), "Provider · fixture-main")
  eq(rows()[2].columns[2], "copilot")
  keymap.invoke("<Down>")
  keymap.invoke("<Space>")
  eq(saved, { id = "worker", mode = "provider", enabled = false })
  keymap.invoke("<Up>")
  keymap.invoke("<Space>")
  eq(saved, { set_mode = "global" })
  eq(rows()[2].columns[2], "Inherit")
end

T["history uses the displayed scope and resets independently of model settings"] = function()
  local picker = require("forge.views.picker")
  local keymap = require("forge.tests.support.keymap")
  MiniTest.finally(function() pcall(picker.close) end)
  local source = { id = "a", name = "a", scope = "builtin", enabled = true,
    provider = "inherit", history = "fork", effective_provider = "codex" }
  local snapshot = { mode = "provider", sources = { source } }
  local saved
  require("forge.tests.support.mock_client").respond({
    ["agent.profile.get"] = snapshot,
    ["agent.profile.save"] = function(request, callback)
      saved = request.params
      source.history = saved.history or "fork"
      source.history_overridden = not saved.reset_history
      callback(snapshot)
    end,
  })
  local state = require("forge.session").new_harness_state()
  state.session = { id = "history", provider = "codex" }
  local window = vim.api.nvim_get_current_win()
  require("forge.views.harness.subagent_profiles").open(state, { window_list = { window }, control_win = window })
  keymap.invoke("<Tab>")
  keymap.invoke("<CR>")
  local page = assert(picker._state_for_test()).spec.page_list[1]
  eq(page.selected_index, 1)
  eq(page.option_list[1].detail:find("text handoff", 1, true) ~= nil, true)
  keymap.invoke("<Down>")
  keymap.invoke("<CR>")
  eq(saved, { id = "a", mode = "provider", history = "fresh" })
  eq(focused_text(assert(picker._state_for_test()).buf), "Fresh")
  keymap.invoke("<BS>")
  eq(saved, { id = "a", mode = "provider", reset_history = true })
  eq(focused_text(assert(picker._state_for_test()).buf), "Fork")
end

T["history discards stale choices and keeps the last confirmed value after a failed save"] = function()
  local picker = require("forge.views.picker")
  local keymap = require("forge.tests.support.keymap")
  local errors = dofile("nvim/lua/forge/tests/support/notify.lua").capture({ notifications = true })
  MiniTest.finally(function() pcall(picker.close) end)
  local state = require("forge.session").new_harness_state()
  state.session = { id = "history", provider = "codex" }
  local reads, saves, reply = 0, 0, nil
  require("forge.tests.support.mock_client").respond({
    ["agent.profile.get"] = function(_, callback)
      reads = reads + 1
      callback({ mode = "provider", sources = { {
        id = "worker", name = "worker", scope = "builtin", enabled = true, provider = "inherit",
        history = "fork", effective_provider = state.session.provider,
      } } })
    end,
    ["agent.profile.save"] = function(_, callback)
      saves, reply = saves + 1, callback
    end,
  })
  local window = vim.api.nvim_get_current_win()
  require("forge.views.harness.subagent_profiles").open(state, { window_list = { window }, control_win = window })
  keymap.invoke("<Tab>")
  keymap.invoke("<CR>")
  state.session.provider = "copilot"
  keymap.invoke("<CR>")
  eq(reads, 2)
  eq(saves, 0)
  eq(focused_text(assert(picker._state_for_test()).buf), "Fork")
  keymap.invoke("<CR>")
  keymap.invoke("<Down>")
  keymap.invoke("<CR>")
  keymap.invoke("<CR>")
  eq(saves, 1)
  reply(nil, "Save failed")
  eq(errors:messages(), { "Save failed" })
  eq(focused_text(assert(picker._state_for_test()).buf), "Fork")
  keymap.invoke("<CR>")
  keymap.invoke("<CR>")
  eq(saves, 2)
  picker.close(false)
  state.session.provider = "codex"
  reply(nil, "Stale failure")
  eq(picker.is_open(), false)
  eq(reads, 2)
  eq(errors:messages(), { "Save failed" })
end

return T
