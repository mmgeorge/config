local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local eq = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function open(config, extra, responses, live_picker)
  local captured
  if not live_picker then
    package.loaded["forge.views.picker"] = {
      is_open = function() return captured ~= nil end,
      open = function(spec) captured = spec end,
      update = function(spec) captured = spec end,
    }
  end
  stub(require("forge.client"), "session_events_subscribe", function() return function() end end)
  local catalog = vim.tbl_extend("force", {
    configured = true, revision = "fixture", snapshot = { config = config },
    overrides = { enabled = {}, auto = {}, scopes = {} }, history = {},
  }, extra or {})
  local requests = mock_client.respond(vim.tbl_extend("force", { ["session.active.check.list"] = catalog }, responses or {}))
  local window = vim.api.nvim_get_current_win()
  require("forge.views.harness.checks").open({ session = { id = "checks" } }, { control_win = window, window_list = { window } })
  return function() return live_picker and live_picker._state_for_test().spec or captured end, requests
end

T["J confirms deletion of the check under the cursor"] = function()
  require("forge.infra.config").setup({})
  local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close, false) end)
  local config = {
    keep = { action = { category = "custom", command = "keep" } },
    remove = { action = { category = "custom", command = "remove", label = "Remove me" } },
  }
  local current, requests = open(config, nil, {
    ["session.active.check.delete"] = function(_, callback)
      config.remove = nil
      callback({})
    end,
  }, picker)
  local instance = picker._state_for_test()
  keymap.invoke("<Down>", { buffer = instance.buf })
  keymap.invoke("J", { buffer = instance.buf })
  local window, buffer = vim.api.nvim_get_current_win(), vim.api.nvim_get_current_buf()
  eq(vim.bo[buffer].filetype, "ForgeConfirm")
  eq(vim.api.nvim_win_get_config(window).zindex > vim.api.nvim_win_get_config(instance.win).zindex, true)
  eq(vim.api.nvim_buf_get_lines(buffer, 0, 1, false), { "Delete Remove me from project checks?" })
  keymap.invoke("n", { buffer = buffer })
  eq(#requests, 1)
  keymap.invoke("J", { buffer = instance.buf })
  keymap.invoke("y", { buffer = vim.api.nvim_get_current_buf() })
  eq(requests[2].spec, { session_id = "checks", method = "session.active.check.delete",
    params = { check_id = "remove", expected_revision = "fixture" } })
  eq(requests[3].spec.method, "session.active.check.list")
  eq(vim.tbl_map(function(row) return row.id end, current().page_list[1].option_list), { "keep" })
end

T["Space toggles whether the selected project check is ignored"] = function()
  require("forge.infra.config").setup({})
  local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close, false) end)
  local definitions = { { name = "first" }, { name = "second", ignore = true }, { name = "third", ignore = false } }
  local current, requests = open({}, { definitions = definitions }, {
    ["session.active.check.ignore.set"] = function(spec, callback)
      definitions[2].ignore = spec.params.ignore
      callback({})
    end,
  }, picker)
  local function marker_list()
    return vim.tbl_map(function(row) return row.columns[1] end, current().page_list[1].option_list)
  end
  eq(marker_list(), { "● first", "○ second", "● third" })
  local buffer = picker._state_for_test().buf
  local footer = vim.api.nvim_win_get_config(picker._state_for_test().win).footer
  local text = table.concat(vim.tbl_map(function(chunk) return chunk[1] end, footer or {}))
  assert(text:find("<Space> toggle", 1, true), text)
  assert(text:find("J delete", 1, true), text)
  assert(text:find("<Tab> details", 1, true), text)
  keymap.invoke("<Down>", { buffer = buffer })
  keymap.invoke("<Space>", { buffer = buffer })
  eq(requests[2].spec, { session_id = "checks", method = "session.active.check.ignore.set",
    params = { check_id = "second", expected_revision = "fixture", ignore = false } })
  eq(requests[3].spec.method, "session.active.check.list")
  eq(marker_list(), { "● first", "● second", "● third" })
  keymap.invoke("<Space>", { buffer = buffer })
  eq(requests[4].spec.params, { check_id = "second", expected_revision = "fixture", ignore = true })
  eq(marker_list(), { "● first", "○ second", "● third" })
end

T["adapter and custom categories retain their details and execution order"] = function()
  local notices = notify.capture({ notifications = true })
  local current = open({
    custom = { action = { category = "custom", command = { "rulesync", "generate" } } },
    lua = { action = { category = "test", adapter = { script = { command = { "nu", "--stdin", "tests.nu" } } } } },
    compiler = { action = { category = "typecheck", command = { "compiler" } } },
  })
  local rows = current().page_list[1].option_list
  eq(vim.tbl_map(function(row) return row.id end, rows), { "compiler", "lua", "custom" })
  current().action_list[1].callback({ option = rows[2] })
  local details = current().page_list[1].option_list[2].child_field_list
  eq(details, {
    { label = "adapter", value = "script" },
    { label = "  command", value = "nu --stdin tests.nu" },
  })
  notices:assert_none()
end

T["details retain nextest configuration and omit execution information"] = function()
  local current = open({ rust = {
    action = { category = "test", directory = "rust", adapter = { rust_nextest = {
      cargo_profile = "dev", locked = false, features = { "feature_one", "feature_two" },
      cargo_args = {}, all_features = false, nextest_profile = "default",
    } } },
    trigger = { auto = true, paths = { "rust/**" }, exclude = { "**/target/**", "**/*.md" } },
  } }, {
    applicability = { { id = "rust", selected = false, reason = "no changes" } },
    preview = { { id = "rust", selected = false, command = "cargo nextest", reason = "no changes" } },
    coverage = { { id = "rust", evidence = { state = "passed", run_id = "old" } } },
    history = { { id = "old", commands = { { context = { definition_id = "rust", selection = { kind = "all" } },
      state = "failed", command = "cargo nextest", error = "old failure", output = "old.output" } } } },
  })
  current().action_list[1].callback({ option = current().page_list[1].option_list[1] })
  local row = current().page_list[1].option_list[1]
  eq(row.child_field_list, {
    { label = "adapter", value = "rust_nextest" },
    { label = "  cargo_profile", value = "dev" },
    { label = "  features", value = "feature_one" },
    { label = "", value = "feature_two" },
    { label = "  locked", value = "false" },
    { label = "paths", value = "rust/**" },
    { label = "exclude", value = "**/target/**" },
    { label = "", value = "**/*.md" },
  })
  eq(row.child_line_list, nil)
  current().action_list[1].callback({ option = row })
  eq(current().page_list[1].option_list[1].child_field_list, nil)
end

T["script details preserve arguments prerequisites and trigger lists"] = function()
  local current = open({
    build = { action = { category = "build", adapter = { script = { command = { "build" } } } } },
    lua = { action = { category = "test", after = { "build" }, adapter = { script = {
      command = { "nu", "--stdin", "checks with spaces.nu", "", 'quoted"argument' },
    } } }, trigger = { paths = { "lua/**", "tests/**" }, exclude = { "tests/fixtures/**" } } },
  })
  current().action_list[1].callback({ option = current().page_list[1].option_list[2] })
  eq(current().page_list[1].option_list[2].child_field_list, {
    { label = "adapter", value = "script" },
    { label = "  command", value = 'nu --stdin "checks with spaces.nu" "" "quoted\\"argument"' },
    { label = "after", value = "build" },
    { label = "paths", value = "lua/**" },
    { label = "", value = "tests/**" },
    { label = "exclude", value = "tests/fixtures/**" },
  })
end

T["custom details retain declared inputs and explicit false values"] = function()
  local current = open({ custom = { action = {
    category = "custom", command = "run custom", prepare = false,
    inputs = { verbose = { type = "boolean", default = false, required = false, description = "Verbose output" } },
  } } })
  current().action_list[1].callback({ option = current().page_list[1].option_list[1] })
  eq(current().page_list[1].option_list[1].child_field_list, {
    { label = "command", value = "run custom" },
    { label = "prepare", value = "false" },
    { label = "inputs", value = "" },
    { label = "  verbose", value = "" },
    { label = "    default", value = "false" },
    { label = "    description", value = "Verbose output" },
    { label = "    required", value = "false" },
    { label = "    type", value = "boolean" },
  })
end

T["removed category is reported instead of rendering default validation"] = function()
  local notices = notify.capture({ notifications = true })
  local current = open({ compiler = { action = { category = "check", command = { "compiler" } } } })
  eq(current().page_list[1].option_list[1].id, "error")
  assert(table.concat(notices:messages(), "\n"):find("expected typecheck", 1, true))
end

return T
