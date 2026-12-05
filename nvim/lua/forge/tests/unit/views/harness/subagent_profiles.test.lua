local MiniTest = require("mini.test")
local mock_client = require("forge.tests.support.mock_client")
local session = require("forge.session")
local eq = MiniTest.expect.equality
local T = MiniTest.new_set()

T["shows scoped Markdown sources and toggles through settings"] = function()
  local picker = require("forge.views.picker")
  MiniTest.finally(function() picker.close() end)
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
  local row = spec.page_list[1].option_list[1]
  eq(row and row.section, "User")
  for _, action in ipairs(spec.action_list) do
    if action.id == "toggle-agent" then action.callback({ option = row }) end
  end
  eq(saved, { id = "source-id", enabled = false })
end

T["tabs between highlighted fields and applies the focused option"] = function()
  local picker = require("forge.views.picker")
  local temp = require("forge.tests.support.temp")
  local keymap = require("forge.tests.support.keymap")
  local original_tab = vim.api.nvim_get_current_tabpage()
  MiniTest.finally(function()
    picker.close()
    if vim.api.nvim_get_current_tabpage() ~= original_tab then vim.cmd("tabclose") end
  end)
  local contents = { "---", "name: example", "---", "Prompt." }
  local path = temp.file("example-agent.md", contents)
  local source = {
    id = "source-id", name = "example", scope = "workspace", path = path, enabled = true,
    provider = "inherit", provider_choices = { "inherit", "codex" },
  }
  local saved
  local snapshot = { sources = { source }, document = { profiles = {} } }
  mock_client.respond({
    ["agent.profile.get"] = snapshot,
    ["provider.model.pin.list"] = {},
    ["session.agent.model.list"] = function(request, callback)
      eq(request.params.provider, "copilot")
      callback({ capability = { fast_mode = true }, models = {
        { id = "fixture-model", reasoning = { "low", "high" }, default_reasoning = "low",
          context_window = { { id = "standard", label = "Standard" }, { id = "long_context", label = "Long" } },
          default_context_window = "standard", service_tiers = { "fast" } },
      } })
    end,
    ["agent.profile.save"] = function(request, callback)
      saved = request.params
      if saved.provider then source.provider = saved.provider
      else source.model_override = saved.model_override end
      callback(snapshot)
    end,
  })
  local window = vim.api.nvim_get_current_win()
  local function spec()
    return assert(picker._state_for_test()).spec
  end
  local function focused_text()
    local buffer = assert(picker._state_for_test()).buf
    local namespace = vim.api.nvim_get_namespaces().ForgePicker
    for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(buffer, namespace, 0, -1, { details = true })) do
      local details = mark[4]
      if details.hl_group == "ForgePickerSelected" and details.end_row == mark[2] then
        return vim.api.nvim_buf_get_text(buffer, mark[2], mark[3], mark[2], details.end_col, {})[1]
      end
    end
  end
  local state = session.new_harness_state()
  state.session = { id = "agent-model-fixture", provider = "copilot" }
  require("forge.views.harness.subagent_profiles").open(state, { window_list = { window }, control_win = window })
  local footer = table.concat(vim.api.nvim_buf_get_lines(0, 0, -1, false), "\n")
  eq(footer:find("? help  . open file", 1, true) ~= nil, true)
  local row = spec().page_list[1].option_list[1]
  eq(row.section, "Workspace")
  eq(row.columns, { "● example", "Inherit", "Inherit" })
  eq(focused_text(), "Inherit")
  keymap.invoke("<CR>")
  eq(spec().page_list[1].title, "Provider · example")
  eq(saved, nil)
  keymap.invoke("<Down>")
  keymap.invoke("<CR>")
  eq(saved, { id = "source-id", provider = "codex" })
  eq(focused_text(), "codex")
  keymap.invoke("<CR>")
  eq(spec().page_list[1].selected_index, 2)
  keymap.invoke("<Up>")
  keymap.invoke("<CR>")
  eq(saved, { id = "source-id", provider = "inherit" })
  local before_tab = vim.api.nvim_buf_get_lines(0, 0, -1, false)
  keymap.invoke("<Tab>")
  eq(vim.api.nvim_buf_get_lines(0, 0, -1, false), before_tab)
  keymap.invoke("<CR>")
  eq(spec().page_list[1].title, "Select Model")
  eq(vim.tbl_map(function(option) return option.id end, spec().page_list[1].option_list), { "fixture-model" })
  keymap.invoke("<Right>")
  keymap.invoke("<Tab>")
  keymap.invoke("<Right>")
  keymap.invoke("<Tab>")
  keymap.invoke("<Right>")
  keymap.invoke("<CR>")
  eq(saved, { id = "source-id", model_provider = "copilot", model_override = {
    model = "fixture-model", effort = "high", context_window = "long_context", service_tier = "fast",
  } })
  eq(focused_text(), "fixture-model · high · long_context · fast")
  keymap.invoke("<Tab>")
  eq(focused_text(), "Inherit")
  keymap.invoke("<Tab>")
  eq(focused_text(), "fixture-model · high · long_context · fast")
  keymap.invoke("<CR>")
  keymap.invoke("<CR>")
  eq(saved.model_override, {
    model = "fixture-model", effort = "high", context_window = "long_context", service_tier = "fast",
  })
  keymap.invoke("<BS>")
  eq(saved.model_override, vim.NIL)
  eq(vim.fn.readfile(path), contents)
  keymap.invoke(".")
  eq(vim.api.nvim_buf_get_name(0), vim.fn.fnamemodify(path, ":p"))
  eq(vim.bo.buftype, "")
end

return T
