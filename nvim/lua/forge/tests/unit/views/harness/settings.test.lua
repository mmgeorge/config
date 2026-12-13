-- Unit tests for `forge.views.harness.settings` (settings.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local temp = dofile("nvim/lua/forge/tests/support/temp.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function open_settings()
  local fixture = { feature_writes = 0, log_level = "info" }
  vim.o.columns = 130
  vim.o.lines = 50
  require("forge").setup({ harness = { provider = "mock" } })
  local client = require("forge.client")
  dofile("nvim/lua/forge/tests/support/provider_catalog.lua").install()
  local settings = require("forge.views.harness.settings")
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close) end)
  local controller = require("forge.views.harness.controller")
  local source_buffer = vim.api.nvim_get_current_buf()
  local source_clue_disabled = vim.b[source_buffer].miniclue_disable
  local clue_requests = 0
  package.loaded["mini.clue"] = {
    ensure_buf_triggers = function(buffer)
      clue_requests = clue_requests + 1
      if vim.b[buffer].miniclue_disable then return end
      vim.keymap.set("n", "<Space>", function()
        error("mini.clue replaced the settings toggle")
      end, { buffer = buffer, nowait = true })
    end,
  }
  local state
  local configured_session = {
    id = "settings-session", provider = "fixture_alpha", model = "mock-model", effort = "medium",
    plan_executor = { enabled = false, model = "mock-model", effort = "medium" }, plan_compact = false,
  }
  local commit_settings = require("forge.integrations.background_settings")
  fixture.background_preferences = { provider = "fixture_alpha", auto_compaction = { enabled = true, threshold_tokens = 128000 },
    models = { fixture_alpha = { model = "mock-model", thinking = "low" },
      fixture_beta = { model = "mock-model", thinking = "low" },
      fixture_gamma = { model = "mock-model" }, fixture_delta = { model = "mock-model" }, mock = { model = "mock-model" } } }
  fixture.background_revision = 0
  commit_settings.request = function(snapshot, preferences, callback)
    if preferences then
      eq(snapshot.revision, fixture.background_revision)
      fixture.background_preferences, fixture.background_revision = vim.deepcopy(preferences), fixture.background_revision + 1
    end
    callback({ revision = fixture.background_revision, settings = vim.deepcopy(fixture.background_preferences) })
  end
  fixture.commit_preferences = vim.deepcopy(fixture.background_preferences)
  require("forge.integrations.commit_settings").request = function(snapshot, preferences, callback)
    if preferences then
      eq(snapshot.revision, fixture.background_revision)
      fixture.commit_preferences = vim.deepcopy(preferences)
      fixture.background_revision = fixture.background_revision + 1
    end
    callback({ revision = fixture.background_revision, settings = vim.deepcopy(fixture.commit_preferences) })
  end
  local path = vim.fn.tempname()
  local compact = false
  client.request = function(request_specification, callback)
    local session_id = request_specification.session_id
    local method = request_specification.method
    local params = request_specification.params or {}

    if method == "settings.get" then
      eq(params.provider_features_only, true)
      callback({ revision = fixture.feature_writes, provider_features = {
        { provider = "codex", section = "Codex CLI", saved = compact, running = false,
          feature = { id = "async_compaction", label = "Background compaction", editable = true,
            description = "Summarize older context in the background." } },
        { provider = "codex", section = "Codex CLI", saved = false, running = false,
          feature = { id = "goals", label = "Native goals", editable = false,
            description = "Forge tracks goals." } },
      } })
      return
    elseif method == "settings.update" then
      eq(session_id, nil)
      eq(params.expected_revision, fixture.feature_writes)
      eq(params.provider, "codex")
      eq(params.provider_settings, { features = { async_compaction = not compact } })
      compact, fixture.feature_writes = not compact, fixture.feature_writes + 1
      callback({ revision = fixture.feature_writes })
      return
    end
    local context = require("forge.event_contract").method_policy(method).session_context
    assert(context == "required" and session_id == "settings-session"
      or context ~= "required" and (session_id == nil or session_id == "settings-session"))
    assert(method == "host.trace.status" or method == "host.trace.configure" or method == "session.trace.clear"
      or method == "session.active.configure" or method == "session.active.provider.model.list" or method == "session.active.check.editing.set"
      or method == "session.active.agent.model.list")
    if method == "session.active.agent.model.list" then
      callback({ capability = { fast_mode = true }, models = {
        { id = "mock-model", reasoning = { "low", "high" }, default_reasoning = "low", service_tiers = { "fast" } },
      } })
      return
    end
    if method == "session.active.provider.model.list" then
      callback({
        { id = "mock-model", reasoning = { "low", "medium", "high" }, default_reasoning = "medium",
          service_tiers = { "fast", "ultrafast" }, default_context_window = "default",
          context_window = { { id = "default", token_limit = 200000 }, { id = "long_context", token_limit = 1100000 } } },
        { id = "other-model", reasoning = { "low", "high" }, default_reasoning = "low", service_tiers = { "fast", "ultrafast" } },
      })
      return
    end
    if method == "session.active.check.editing.set" then
      callback({ check_editing = params.enabled })
      return
    end
    if method == "session.active.configure" then
      fixture.background_revision = fixture.background_revision + 1
      if params.ask_model then
        state.ask_model = vim.deepcopy(params.ask_model)
        callback({ ask_model = state.ask_model })
        return
      end
      for _, key in ipairs({ "model", "effort", "context_window", "service_tier", "auto_compaction", "approval_timeout", "answer_timeout" }) do
        if params[key] ~= nil then configured_session[key] = params[key] end
      end
      if params.shell then configured_session.shell = params.shell end
      if params.access then
        configured_session.access = vim.deepcopy(params.access)
        if not state.capability.os_sandbox then configured_session.access.sandbox = false end
      end
      if params.plan_executor_enabled ~= nil then configured_session.plan_executor.enabled = params.plan_executor_enabled end
      if params.plan_compact ~= nil then configured_session.plan_compact = params.plan_compact end
      if params.plan_executor_model then configured_session.plan_executor.model = params.plan_executor_model end
      if params.plan_executor_effort then configured_session.plan_executor.effort = params.plan_executor_effort end
      callback(vim.deepcopy(configured_session))
      if params.session_tools ~= nil then state.session_tools = params.session_tools end
      if params.subagent_limit ~= nil then state.subagent_limit = params.subagent_limit end
      return
    end
    if method == "host.trace.configure" then fixture.log_level = params.level end
    callback({ level = fixture.log_level, path = path, rejected_record_count = 0 })
  end
  controller.configure = function(params, completed)
    client.request({ session_id = "settings-session", method = "session.active.configure", params = params }, function(result)
      state.session = result
      if params.status_thoughts ~= nil then state.status_thoughts = params.status_thoughts end
      if params.show_token_usage ~= nil then state.show_token_usage = params.show_token_usage end
      if params.show_context_growth ~= nil then state.show_context_growth = params.show_context_growth end
      if params.show_transcript_guides ~= nil then state.show_transcript_guides = params.show_transcript_guides end
      if params.check_timing then state.check_timing = params.check_timing end
      if params.automatic_checks ~= nil then state.automatic_checks = params.automatic_checks end
      completed(true)
    end)
  end
  controller.task_transition = function(action, _, completed)
    assert(action.action == "permission" and action.change.kind == "set_approval")
    configured_session.approval_mode = action.change.mode
    state.session.approval_mode = action.change.mode
    completed(true)
  end
  state = { session = configured_session, capability = { model_selection = true, effort_selection = true, fast_mode = true, ultrafast_mode = true, native_compact = true, os_sandbox = true, integration = { isolation_modes = {
    { id = "elevated", description = "Setup needs admin approval" },
    { id = "unelevated", description = "Restricted token; denied-read paths are unsupported" },
    { id = "mxc", description = "Microsoft Execution Containers on compatible Windows 11. Falls back to Elevated" },
  } } }, busy = true }
  local host = { window_list = { vim.api.nvim_get_current_win() }, control_win = vim.api.nvim_get_current_win() }
  settings.open(state, host)
  local instance = picker._state_for_test()
  local function find(id)
    local current = picker._state_for_test()
    for page_index, page in ipairs(current.spec.page_list) do
      for index, option in ipairs(page.option_list) do
        for _, field in ipairs(option.fields or {}) do
          if field.id == id then return option, field, index, page_index, page.id end
        end
      end
    end
    error("Missing field " .. id)
  end
  local function select(id)
    local option, field, index, page_index, page_id = find(id)
    local current = picker._state_for_test()
    current.state.page_index = page_index
    current.state.selected_index_by_page[page_id] = index
    current.state.field_by_page[page_id] = { [option.id] = field.id }
    picker.update(current.spec)
    return field
  end
  local function key(id, binding)
    select(id)
    keymap.invoke(binding, { buffer = picker._state_for_test().buf })
  end
  local function assert_configuration_geometry()
    local current = picker._state_for_test()
    local bounds = require("forge.views.picker.layout").host_bounds(host.window_list)
    local window = vim.api.nvim_win_get_config(current.win)
    assert(window.width + 2 == bounds.width, "configuration does not fill its host width")
    assert(window.height + 2 == math.floor(bounds.height * 0.8), "configuration height is not 80% of its host")
    assert(window.col == bounds.left, "configuration is not anchored to the left")
    assert(window.row == bounds.bottom - window.height - 2, "configuration is not anchored to the bottom")
    assert(#current.frame.lines == window.height, "short category did not fill the fixed window")
    if window.width >= 104 then
      assert(buffer.text(current.buf):find("│", 1, true), "missing details pane")
    else
      local help = current.frame.content_range[#current.frame.content_range]
      assert(help.last == window.height - 1 and help.last - help.first + 1 == 2, "missing narrow help")
    end
  end
  fixture.instance, fixture.picker = instance, picker
  fixture.settings, fixture.host = settings, host
  fixture.state, fixture.configured_session = state, configured_session
  fixture.source_buffer, fixture.source_clue_disabled = source_buffer, source_clue_disabled
  fixture.clue_requests = clue_requests
  fixture.find, fixture.select, fixture.key = find, select, key
  fixture.assert_configuration_geometry = assert_configuration_geometry
  return fixture
end

T["configuration_protects_space_from_clue_without_disabling_source_triggers"] = function()
  local fixture = open_settings()
  assert(fixture.clue_requests > 0, "settings did not exercise the mini.clue integration")
  assert(vim.b[fixture.instance.buf].miniclue_disable == true, "picker permits leader triggers to replace its bindings")
  assert(vim.b[fixture.source_buffer].miniclue_disable == fixture.source_clue_disabled, "picker disabled source-buffer clues")
  package.loaded["mini.clue"].ensure_buf_triggers(fixture.instance.buf)
  local space_mapping = keymap.get("<Space>", { buffer = fixture.instance.buf })
  assert(space_mapping.buffer == 1 and space_mapping.callback, "configuration lost the generic Space toggle binding")
end

T["configuration_fills_the_host_with_tabs_and_help_footer"] = function()
  local fixture = open_settings()
  local text = buffer.text(fixture.instance.buf)
  assert(not text:find("CLI:", 1, true), text)
  assert(fixture.instance.spec.page_list[1].subtitle == nil, "settled configuration should have no subtitle")
  assert(not text:find("Plan Executor", 1, true) and not text:find("Plan Compact", 1, true), text)
  assert(not text:find("[←", 1, true), text)
  assert(not text:find("Description", 1, true), "the permanent description column remains")
  fixture.assert_configuration_geometry()
  assert(fixture.instance.spec.page_navigation == "tabs" and #fixture.instance.spec.page_list == 6)
  local footer = vim.api.nvim_win_get_config(fixture.instance.win).footer
  assert(type(footer) == "table" and vim.trim(footer[1][1]) == "? help",
    "configuration must show only the help shortcut")
end

T["provider_features_only_request_restart_for_changed_editable_values"] = function()
  local fixture = open_settings()
  fixture.key("codex.goals", "<Space>")
  fixture.key("codex.goals", "<CR>")
  eq(fixture.feature_writes, 0)
  assert(buffer.text(fixture.instance.buf):find("○ Disabled (managed)", 1, true))
  assert(buffer.text(fixture.instance.buf):find("│  Forge tracks goals.", 1, true))
  local notice = "Changes apply after restarting the provider"
  assert(not buffer.text(fixture.instance.buf):find(notice, 1, true))
  fixture.key("codex.async_compaction", "<Space>")
  eq(fixture.feature_writes, 1)
  assert(buffer.text(fixture.instance.buf):find("● Enabled", 1, true))
  assert(buffer.text(fixture.instance.buf):find(notice, 1, true))
  eq(fixture.find("codex.async_compaction").fields[1].value, true)
  fixture.key("codex.async_compaction", "<CR>")
  eq(fixture.feature_writes, 2)
  assert(not buffer.text(fixture.instance.buf):find(notice, 1, true))
end

T["each_setting_has_one_category_and_description"] = function()
  local fixture = open_settings()
  local row_count, row_id_set = 0, {}
  for page_index, page in ipairs(fixture.instance.spec.page_list) do
    eq(page.id, ({ "models", "workflow", "permissions", "tools", "providers", "system" })[page_index])
    for _, row in ipairs(page.option_list) do
      assert(not row_id_set[row.id], "setting row occurs in multiple categories")
      row_id_set[row.id] = true
      row_count = row_count + 1
      assert(page.toggle_on_confirm == true, "configuration does not use Enter for toggles")
      assert(page.field_description_height == 2, "configuration help must reserve exactly two lines")
      assert(row.fields[1].description, "configuration description is missing: " .. row.id)
      for index = 2, #row.fields do
        assert(row.fields[index].join_previous, "independent settings share a row")
      end
      assert(row.id ~= "permission-defaults" and row.label ~= "Defaults", "obsolete Defaults row remains")
    end
  end
  assert(row_count > 22, "compound settings have not been split into individual rows")
end

T["category_navigation_stops_at_each_end_and_survives_resize"] = function()
  local fixture = open_settings()
  for _, page in ipairs(fixture.instance.spec.page_list) do
    fixture.key(page.option_list[1].fields[1].id, "<Up>")
    assert(fixture.picker._state_for_test().state.selected_index_by_page[page.id] == 1,
      "Up wrapped from the first setting in " .. page.id)
    fixture.key(page.option_list[#page.option_list].fields[1].id, "<Down>")
    assert(fixture.picker._state_for_test().state.selected_index_by_page[page.id] == #page.option_list,
      "Down wrapped from the last setting in " .. page.id)
    fixture.assert_configuration_geometry()
  end
  vim.o.columns, vim.o.lines = 82, 30
  fixture.picker.update(fixture.picker._state_for_test().spec)
  fixture.assert_configuration_geometry()
  vim.o.columns, vim.o.lines = 130, 50
  fixture.picker.update(fixture.picker._state_for_test().spec)
  fixture.assert_configuration_geometry()
end

T["compaction_controls_belong_to_their_model"] = function()
  local fixture = open_settings()
  for _, section in ipairs({ "Main model", "Background model" }) do
    local rows = vim.tbl_filter(function(row) return row.section == section end, fixture.instance.spec.page_list[1].option_list)
    local compact_end = #rows
    if section == "Main model" then
      eq(rows[#rows].label, "Jumplist")
      compact_end = compact_end - 1
    end
    eq({ rows[compact_end - 1].label, rows[compact_end].label }, { "Compact", "Threshold" })
  end
  for _, page in ipairs(fixture.instance.spec.page_list) do
    for _, row in ipairs(page.option_list) do
      assert(row.section ~= "Main compaction" and row.section ~= "Background compaction",
        "separate compaction section remains")
    end
  end
end

T["context_switch_preserves_compaction"] = function()
  local fixture = open_settings()
  local context_row, context_field = fixture.find("main-context")
  eq({ context_row.section, context_row.label, context_field.value },
    { "Main model", "Context window", "200K" })
  local compaction = vim.deepcopy(fixture.configured_session.auto_compaction)
  fixture.key("main-context", "<Right>")
  eq(fixture.configured_session.context_window, "long_context")
  local _, long_context = fixture.find("main-context")
  eq(long_context.value, "1.1M")
  eq(fixture.configured_session.auto_compaction, compaction)
  fixture.key("main-context", "<CR>")
  eq(fixture.configured_session.context_window, "default")
end

T["ask_override_starts_with_the_main_model"] = function()
  local fixture = open_settings()
  eq(fixture.find("ask-model").section, "Ask model")
  local _, ask_field = fixture.find("ask-model")
  assert(ask_field.value == fixture.configured_session.model and ask_field.disabled_reason)
  local override_row, override_field = fixture.find("ask-override")
  assert(override_row.label == "Override" and override_field.value == false)
  assert(override_field.description:find("main model used for planning", 1, true))
  local ask_rows = vim.tbl_filter(function(row) return row.section == "Ask model" end, fixture.instance.spec.page_list[1].option_list)
  assert(ask_rows[1].id == "ask-override" and #ask_rows == 4)
  local _, thinking_field = fixture.find("ask-thinking")
  local _, speed_field = fixture.find("ask-speed")
  assert(thinking_field.disabled_reason and speed_field.disabled_reason)
  fixture.key("ask-override", "<CR>")
  assert(fixture.state.ask_model.model == fixture.configured_session.model and fixture.state.ask_model.effort == fixture.configured_session.effort)
  eq(fixture.state.ask_model.service_tier, "default")
  local _, enabled_model = fixture.find("ask-model")
  assert(not enabled_model.disabled_reason)
end

T["picker_help_restores_the_selected_setting"] = function()
  local fixture = open_settings()
  fixture.select("session-tools")
  local before_help = fixture.picker.capture_state()
  fixture.key("session-tools", "?")
  local help_window = vim.api.nvim_get_current_win()
  assert(vim.bo.filetype == "ForgeHelp", "? did not open picker help")
  assert(vim.api.nvim_win_get_config(help_window).zindex > vim.api.nvim_win_get_config(fixture.picker._state_for_test().win).zindex,
    "help opened behind the picker")
  local help_text = buffer.text(0)
  assert(help_text:find("<Space>", 1, true) and help_text:find("<CR>", 1, true), "help omitted activation bindings: " .. help_text)
  assert(help_text:find("Toggle, edit, or open", 1, true))
  assert(help_text:find("Show the next picker page", 1, true))
  keymap.invoke("q")
  assert(not vim.api.nvim_win_is_valid(help_window))
  assert(vim.deep_equal(fixture.picker.capture_state(), before_help), "closing help changed the selected setting")
end

T["ask_changes_leave_the_main_model_untouched_and_reset_on_inheritance"] = function()
  local fixture = open_settings()
  fixture.key("ask-override", "<CR>")
  fixture.key("ask-model", "<Right>")
  assert(fixture.state.ask_model.model == "other-model" and fixture.configured_session.model == "mock-model")
  fixture.settings.open(fixture.state, fixture.host)
  fixture.key("ask-thinking", "<Right>")
  assert(fixture.state.ask_model.effort == "high" and fixture.configured_session.effort == "medium")
  fixture.key("ask-speed", "<Right>")
  assert(fixture.state.ask_model.service_tier == "fast" and fixture.configured_session.model == "mock-model")
  fixture.key("ask-override", "<Space>")
  assert(fixture.state.ask_model.model == nil and fixture.state.ask_model.effort == nil and fixture.state.ask_model.service_tier == nil)
  local _, inherited_model = fixture.find("ask-model")
  assert(inherited_model.value == fixture.configured_session.model and inherited_model.disabled_reason)
  fixture.key("ask-model", "<Right>")
  assert(fixture.state.ask_model.model == nil, "disabled Ask model changed without Override")
end

T["session_tools_toggle_independently_of_subagent_and_lsp_tools"] = function()
  local fixture = open_settings()
  eq(fixture.find("session-tools").section, "Tools")
  fixture.key("session-tools", "<CR>")
  eq(fixture.state.session_tools, false)
  assert(fixture.find("session-tools").fields[1].value == false, "confirmed history setting kept the stale picker value")
  fixture.key("session-tools", "<Space>")
  eq(fixture.state.session_tools, true)
  eq(fixture.find("session-tools").fields[1].value, true)
  local subagent_row = fixture.find("subagent-tools")
  local lsp_row = fixture.find("lsp-tools")
  assert(subagent_row ~= lsp_row and #subagent_row.fields == 1 and #lsp_row.fields == 1)
  assert(subagent_row.section == "Tools" and lsp_row.section == "Tools")
end

T["workflow_excludes_retired_and_session_only_options"] = function()
  local fixture = open_settings()
  local workflow_rows = fixture.picker._state_for_test().spec.page_list[2].option_list
  for _, row in ipairs(workflow_rows) do
    assert(row.id ~= "automatic-checks", "retired automatic check settings must not appear")
    assert(row.id ~= "plan-approval", "unused planning approval must not appear in configuration")
    assert(row.id ~= "default-approval", "new-session approval defaults must not appear in configuration")
    assert(row.id ~= "plan-revisions", "task acceptance must not appear in global configuration")
  end
end

T["display_toggles_require_activation_and_reflect_saved_values"] = function()
  local fixture = open_settings()
  eq(fixture.find("status-thoughts").section, "Display")
  fixture.key("status-thoughts", "<Right>")
  assert(fixture.state.status_thoughts ~= true, "arrows must not toggle booleans")
  fixture.key("status-thoughts", "<CR>")
  eq(fixture.state.status_thoughts, true)
  for _, setting in ipairs({
    { "token-usage", "show_token_usage", true },
    { "context-growth", "show_context_growth", false },
    { "transcript-guides", "show_transcript_guides", true },
  }) do
    local id, property, initial = unpack(setting)
    eq(fixture.find(id).section, "Display")
    eq(fixture.find(id).fields[1].value, initial)
    fixture.key(id, "<CR>")
    eq(fixture.state[property], not initial)
    eq(fixture.find(id).fields[1].value, not initial)
    fixture.key(id, "<CR>")
    eq(fixture.state[property], initial)
  end
end

T["tab_wrap_preserves_each_category_selection"] = function()
  local fixture = open_settings()
  fixture.key("status-thoughts", "<Tab>")
  assert(fixture.picker._state_for_test().spec.page_list[fixture.picker._state_for_test().state.page_index].id == "models",
    "Tab did not wrap from the last category to the first")
  keymap.invoke("<S-Tab>", { buffer = fixture.picker._state_for_test().buf })
  assert(fixture.picker._state_for_test().spec.page_list[fixture.picker._state_for_test().state.page_index].id == "system",
    "Shift-Tab did not wrap from the first category to the last")
  local focused = require("forge.views.picker.state").selected_field(fixture.picker._state_for_test().state, fixture.picker._state_for_test().spec)
  assert(focused.id == "status-thoughts", "category cycling lost its selected row")
  fixture.key("subagent-tools", "<Tab>")
  eq(fixture.picker._state_for_test().state.page_index, 5)
  fixture.key("codex.goals", "<Tab>")
  assert(fixture.picker._state_for_test().spec.page_list[fixture.picker._state_for_test().state.page_index].id == "system",
    "Tab did not switch to the next category")
  keymap.invoke("<S-Tab>", { buffer = fixture.picker._state_for_test().buf })
  eq(fixture.picker._state_for_test().state.page_index, 5)
  keymap.invoke("<S-Tab>", { buffer = fixture.picker._state_for_test().buf })
  assert(fixture.picker._state_for_test().spec.page_list[fixture.picker._state_for_test().state.page_index].id == "tools",
    "Shift-Tab did not switch to the previous category")
  focused = require("forge.views.picker.state").selected_field(fixture.picker._state_for_test().state, fixture.picker._state_for_test().spec)
  assert(focused.id == "subagent-tools", "returning to a category lost its selected setting")
end

T["invalid_subagent_limit_stays_editable_until_corrected"] = function()
  local fixture = open_settings()
  local _, subagent_limit = fixture.find("subagent_limit")
  eq(subagent_limit.value, "8")
  fixture.key("subagent_limit", "<CR>")
  local limit_editor = assert(fixture.picker._state_for_test().field_editor)
  vim.api.nvim_buf_set_lines(limit_editor.buffer, 0, -1, false, { "0" })
  keymap.invoke("<CR>", { buffer = limit_editor.buffer })
  eq(limit_editor.error, "Enter a whole number of at least 1.")
  eq(fixture.state.subagent_limit, nil)
  vim.api.nvim_buf_set_lines(limit_editor.buffer, 0, -1, false, { "24" })
  keymap.invoke("<CR>", { buffer = limit_editor.buffer })
  eq(fixture.state.subagent_limit, 24)
  local _, saved_limit = fixture.find("subagent_limit")
  eq(saved_limit.value, "24")
end

T["approval_timeout_edits_amount_and_unit_as_one_value"] = function()
  local fixture = open_settings()
  local timeout_row = fixture.find("approval_timeout")
  assert(#timeout_row.fields == 1 and timeout_row.fields[1].value == "10m", "timeout must be one combined value")
  assert(not pcall(fixture.find, "approval_timeout:unit") and not pcall(fixture.find, "answer_timeout:unit"), "timeout retained a unit field")
  local approval_row, _, _, _, approval_page = fixture.find("approval_timeout")
  assert(approval_row.section == "Tools" and approval_page == "permissions")
  assert(not pcall(fixture.find, "answer_timeout"), "optional questions must not have an answer timeout")
  fixture.key("approval_timeout", "<CR>")
  local editor = assert(fixture.picker._state_for_test().field_editor)
  keymap.invoke("<Up>", { buffer = editor.buffer })
  keymap.invoke("<CR>", { buffer = editor.buffer })
  assert(fixture.configured_session.approval_timeout.amount == 11 and fixture.configured_session.approval_timeout.unit == "m"
    and not fixture.picker._state_for_test().field_editor)
end

T["log_level_picker_returns_to_configuration_and_updates_tracing"] = function()
  local fixture = open_settings()
  fixture.key("logging", "<CR>")
  assert(fixture.picker.is_open("harness-log-level"), "Logging did not open the shared level picker")
  local logging = fixture.picker._state_for_test()
  eq(vim.tbl_map(function(option) return option.value end, logging.spec.page_list[1].option_list),
    { "none", "error", "warn", "info", "trace" })
  eq(logging.spec.page_list[1].selected_index, 4)
  require("forge.views.picker.state").move(logging.state, logging.spec, 1)
  keymap.invoke("<CR>", { buffer = logging.buf })
  eq(fixture.log_level, "trace")
  assert(require("forge.infra.perf").enabled("harness"))
  assert(fixture.picker.is_open("harness-config"), "saving the level did not restore configuration")
  fixture.key("logging", "<CR>")
  logging = fixture.picker._state_for_test()
  require("forge.views.picker.state").move(logging.state, logging.spec, -1)
  keymap.invoke("<CR>", { buffer = logging.buf })
  eq(fixture.log_level, "info")
  assert(not require("forge.infra.perf").enabled("harness"))
end

T["check_editing_toggles_in_permissions"] = function()
  local fixture = open_settings()
  local check_editing = fixture.find("check-editing")
  assert(check_editing.section == "Checks" and check_editing.label == "Allow editing")
  local access_rows = fixture.picker._state_for_test().spec.page_list[3].option_list
  local last_permission
  for _, row in ipairs(access_rows) do
    if row.section == "Checks" then last_permission = row end
  end
  assert(last_permission.id == "check-editing", "Allow editing must be in its own Checks subsection")
  fixture.key("check-editing", "<CR>")
  assert(fixture.state.check_editing == true and fixture.find("check-editing").fields[1].value == true)
  fixture.key("check-editing", "<Space>")
  eq(fixture.state.check_editing, false)
end

T["approval_mode_cycles_through_available_choices"] = function()
  local fixture = open_settings()
  local mode_row, mode_field, _, _, mode_page = fixture.find("approval-mode")
  assert(mode_page == "permissions" and mode_row.section == "Tools" and mode_field.value == "Ask")
  for _, choice in ipairs({ { "deny", "Deny" }, { "allow", "Approve" }, { "ask", "Ask" } }) do
    fixture.key("approval-mode", "<Right>")
    assert(fixture.configured_session.approval_mode == choice[1] and fixture.find("approval-mode").fields[1].value == choice[2])
  end
end

T["disabling_sandbox_updates_help_and_survives_write_access_changes"] = function()
  local fixture = open_settings()
  local enabled_description = fixture.find("sandbox").fields[1].description
  assert(enabled_description:find("implementation guarantees", 1, true))
  fixture.key("sandbox", "<CR>")
  eq(fixture.configured_session.access.sandbox, false)
  local disabled_description = fixture.find("sandbox").fields[1].description
  assert(disabled_description ~= enabled_description and disabled_description:find("without OS sandbox", 1, true))
  assert(table.concat(fixture.picker._state_for_test().frame.lines, " "):find("without OS sandbox", 1, true),
    "sandbox option description did not reach the rendered help area")
  fixture.key("write-access", "<Right>")
  assert(fixture.configured_session.access.write_access == "full" and fixture.configured_session.access.sandbox == false)
end

T["windows_isolation_mode_remains_editable_while_muted"] = function()
  local fixture = open_settings()
  if vim.fn.has("win32") == 1 then
    fixture.key("sandbox", "<CR>")
    local windows_row, windows_field = fixture.find("isolation-mode")
    assert(windows_field.muted and not windows_field.disabled_reason and not windows_field.description:find("Inactive", 1, true))
    local _, spans = require("forge.views.picker.field").columns(windows_row, "isolation-mode", true)
    assert(spans[2][1][2] == "ForgePickerHint", "disabled Windows mode is not gray when focused")
    local saved_mode = fixture.configured_session.access.isolation_mode
    fixture.key("isolation-mode", "<Right>")
    assert(fixture.configured_session.access.isolation_mode ~= saved_mode, "muted Windows mode could not be changed")
    assert(fixture.find("isolation-mode").fields[1].muted, "changing the saved mode enabled an inactive control")
    fixture.key("isolation-mode", "<Left>")
    fixture.key("sandbox", "<CR>")
    assert(not fixture.find("isolation-mode").fields[1].muted)
  end
end

T["windows_isolation_help_tracks_selected_mode"] = function()
  local fixture = open_settings()
  if vim.fn.has("win32") == 1 then
    fixture.key("isolation-mode", "<Right>")
    local unelevated_description = fixture.find("isolation-mode").fields[1].description
    assert(unelevated_description:find("Restricted token", 1, true) and unelevated_description:find("denied-read paths", 1, true))
    fixture.key("isolation-mode", "<Right>")
    local mxc_description = fixture.find("isolation-mode").fields[1].description
    assert(mxc_description:find("Microsoft Execution Containers", 1, true)
      and mxc_description:find("compatible Windows 11", 1, true)
      and mxc_description:find("Falls back to Elevated", 1, true))
    assert(table.concat(fixture.picker._state_for_test().frame.lines, " "):find("Microsoft Execution Containers", 1, true),
      "Windows mode changes did not refresh the rendered description")
    fixture.key("isolation-mode", "<Right>")
    assert(fixture.find("isolation-mode").fields[1].description:find("Setup needs admin approval", 1, true))
  end
end

T["compaction_picker_returns_focus_to_threshold"] = function()
  local fixture = open_settings()
  fixture.key("compact-threshold", "<Right>")
  eq(fixture.configured_session.auto_compaction.threshold_tokens, 256000)
  fixture.key("compact-threshold", "<CR>")
  local threshold_picker = fixture.picker._state_for_test()
  local threshold_rows = threshold_picker.spec.page_list[1].option_list
  eq(vim.tbl_map(function(row) return row.label end, threshold_rows), { "64k", "128k", "256k", "512k" })
  keymap.invoke("<Down>", { buffer = fixture.picker._state_for_test().buf })
  keymap.invoke("<CR>", { buffer = fixture.picker._state_for_test().buf })
  eq(fixture.configured_session.auto_compaction.threshold_tokens, 512000)
  eq(require("forge.views.picker.state").selected_field(fixture.picker._state_for_test().state, fixture.picker._state_for_test().spec).id, "compact-threshold")
end

T["model_switch_resets_context_and_selects_supported_effort"] = function()
  local fixture = open_settings()
  fixture.key("main-context", "<Right>")
  fixture.key("main-model", "<Right>")
  assert(fixture.configured_session.model == "other-model" and fixture.configured_session.effort == "low")
  eq(fixture.configured_session.context_window, vim.NIL)
  assert(not pcall(fixture.find, "main-context"), "a model without context metadata gained a context setting")
  fixture.key("main-thinking", "<Right>")
  eq(fixture.configured_session.effort, "high")
  fixture.key("main-speed", "<Right>")
  eq(fixture.configured_session.service_tier, "fast")
end

T["shell_picker_skips_unavailable_nushell"] = function()
  local fixture = open_settings()
  local executable = vim.fn.executable
  MiniTest.finally(function() vim.fn.executable = executable end)
  vim.fn.executable = function(name) return name == "nu" and 0 or executable(name) end
  fixture.key("shell", "<Right>")
  eq(fixture.configured_session.shell, "system")
  vim.fn.executable = function(name) return name == "nu" and 1 or executable(name) end
  fixture.key("shell", "<Right>")
  eq(fixture.configured_session.shell, "nushell")
  fixture.key("shell", "<Right>")
  eq(fixture.configured_session.shell, "system")
end

T["access_and_provider_actions_appear_in_their_own_sections"] = function()
  local fixture = open_settings()
  for _, page in ipairs(fixture.picker._state_for_test().spec.page_list) do
    for _, option in ipairs(page.option_list) do
      assert(option.id ~= "native-import", "session import must not appear in configuration")
    end
  end
  eq(fixture.find("read-access").section, "Access")
  eq(fixture.find("write-access").section, "Access")
  eq(fixture.find("readable-directories").section, "Access")
  eq(fixture.find("writable-directories").section, "Access")
  eq(fixture.find("sandbox").section, "Sandbox")
  if vim.fn.has("win32") == 1 then assert(fixture.find("isolation-mode").section == "Sandbox") end
  fixture.key("main-provider", "<Left>")
  assert(fixture.picker.is_open("harness-config"), "Left opened an action")
  eq(fixture.find("main-provider").section, "Main model")
  assert(not pcall(fixture.find, "provider") and not pcall(fixture.find, "provider-setup"), "System kept provider rows")
end

T["system_page_ends_with_debug_logging"] = function()
  local fixture = open_settings()
  local system_rows = vim.tbl_map(function(row) return row.id end, fixture.picker._state_for_test().spec.page_list[6].option_list)
  eq(system_rows, { "status-thoughts", "token-usage", "context-growth", "transcript-guides", "logging" })
  local all_pages = fixture.picker._state_for_test().spec.page_list
  local rows = all_pages[#all_pages].option_list
  local last = rows[#rows]
  assert(last.id == "logging" and last.section == "Debug", "Debug must be the final category")
end

T["commit_settings_preserve_concurrent_changes_and_leave_background_alone"] = function()
  local fixture = open_settings()
  eq(fixture.find("commit-provider").section, "Commit model")
  fixture.commit_preferences.models.fixture_alpha.thinking = "high"
  fixture.background_revision = fixture.background_revision + 1
  fixture.key("commit-speed", "<Right>")
  eq(fixture.commit_preferences.models.fixture_alpha.service_tier, "fast")
  eq(fixture.commit_preferences.models.fixture_alpha.thinking, "high")
  eq(fixture.background_preferences.models.fixture_alpha.service_tier, nil)
  local _, commit_field = fixture.find("commit-model")
  eq(commit_field.id, "commit-model")
  assert(not pcall(fixture.find, "commit-compact"), "one-shot generation must not offer compaction")
end

T["commit_provider_selection_is_independent_of_background_and_session"] = function()
  local fixture = open_settings()
  fixture.key("commit-provider", "<Right>")
  eq(fixture.commit_preferences.provider, "fixture_beta")
  eq(fixture.background_preferences.provider, "fixture_alpha")
  require("forge.infra.config").options.harness.providers.fixture_gamma.capability.integration.isolated_generation = false
  fixture.key("commit-provider", "<Right>")
  eq(fixture.commit_preferences.provider, "fixture_delta")
  fixture.key("commit-provider", "<Right>")
  eq(fixture.commit_preferences.provider, "fixture_gamma")
  eq(fixture.configured_session.provider, "fixture_alpha")
end

T["background_provider_selection_does_not_switch_the_session"] = function()
  local fixture = open_settings()
  eq(fixture.find("background-provider").section, "Background model")
  fixture.key("background-provider", "<Right>")
  eq(fixture.background_preferences.provider, "fixture_beta")
  eq(fixture.configured_session.provider, "fixture_alpha")
  eq(fixture.find("background-provider").fields[1].value, "Fixture 2")
end

T["unsupported_sandbox_saves_the_preference_without_enabling_isolation"] = function()
  local fixture = open_settings()
  fixture.key("sandbox", "<CR>")
  fixture.picker.close()
  fixture.configured_session.provider, fixture.configured_session.provider_label = "fixture_beta", "Fixture Beta"
  fixture.state.capability.os_sandbox = false
  fixture.settings.open(fixture.state, fixture.host)
  local _, sandbox = fixture.find("sandbox")
  assert(sandbox.muted and not sandbox.disabled_reason, "unsupported sandbox must remain editable and muted")
  assert(sandbox.description:find("does not declare enforced isolation", 1, true))
  if vim.fn.has("win32") == 1 then
    local _, windows_mode = fixture.find("isolation-mode")
    assert(windows_mode.muted and not windows_mode.disabled_reason
      and windows_mode.description:find("unavailable for this provider", 1, true))
  end
  local failure_message
  local original_warn = require("forge.infra.notifications").warn
  require("forge.infra.notifications").warn = function(message) failure_message = message end
  fixture.key("sandbox", "<CR>")
  require("forge.infra.notifications").warn = original_warn
  assert(not failure_message and fixture.configured_session.access.sandbox == false)
  assert(fixture.state.access_preference.sandbox and fixture.find("sandbox").fields[1].value == true,
    "unsupported provider lost the selected sandbox preference")
  fixture.picker.close()
  fixture.settings.open(fixture.state, fixture.host)
  assert(fixture.find("sandbox").fields[1].value == true, "reopening displayed effective access instead of the preference")
end

T["unsupported_sandbox_does_not_block_read_and_write_access"] = function()
  local fixture = open_settings()
  fixture.key("sandbox", "<CR>")
  fixture.key("write-access", "<Right>")
  fixture.picker.close()
  fixture.configured_session.provider, fixture.configured_session.provider_label = "fixture_beta", "Fixture Beta"
  fixture.state.capability.os_sandbox = false
  fixture.settings.open(fixture.state, fixture.host)
  fixture.key("read-access", "<Right>")
  eq(fixture.configured_session.access.read_access, "workspace")
  fixture.key("write-access", "<Right>")
  eq(fixture.configured_session.access.write_access, "off")
  fixture.key("write-access", "<Right>")
  eq(fixture.configured_session.access.write_access, "workspace")
end

T["unsupported_providers_keep_muted_isolation_controls_editable"] = function()
  local fixture = open_settings()
  fixture.picker.close()
  for _, provider in ipairs({ "fixture_beta", "fixture_gamma", "fixture_delta", "mock" }) do
    fixture.configured_session.provider = provider
    fixture.state.capability.os_sandbox = false
    fixture.settings.open(fixture.state, fixture.host)
    for _, id in ipairs(vim.fn.has("win32") == 1 and { "sandbox", "isolation-mode" } or { "sandbox" }) do
      local row, field = fixture.find(id)
      assert(field.muted and not field.disabled_reason, provider .. " did not keep " .. id .. " editable and muted")
      local _, spans = require("forge.views.picker.field").columns(row, id, true)
      assert(spans[2][1][2] == "ForgePickerHint", provider .. " did not gray out " .. id)
      local before = field.value
      fixture.key(id, id == "sandbox" and "<CR>" or "<Right>")
      assert(fixture.find(id).fields[1].value ~= before, provider .. " could not change muted " .. id)
      assert(not fixture.configured_session.access.sandbox, "unsupported provider enabled runtime isolation")
    end
    fixture.picker.close()
  end
end

local function open_log()
  require("forge").setup({ harness = { provider = "mock" } })
  local client = require("forge.client")
  local settings = require("forge.views.harness.settings")
  local path = temp.directory("settings-log") .. "/trace.jsonl"
  vim.fn.writefile({ '{"timestamp_ms":1700000000123,"event":"request","session_id":"settings-session","payload":{"method":"operation/start","items":["a,b","c"]}}' }, path)
  local status = { level = "info", path = path, rejected_record_count = 0 }
  client.request = function(request, callback)
    if request.method == "host.trace.configure" then
      status.level = request.params.level
    elseif request.method == "session.trace.clear" then
      vim.fn.writefile({}, path)
    else
      eq(request.method, "host.trace.status")
    end
    callback(vim.deepcopy(status))
  end
  settings.log("settings-session", "trace")
  eq(status.level, "trace")
  local before = #vim.api.nvim_list_tabpages()
  settings.log("settings-session", "open")
  eq(#vim.api.nvim_list_tabpages(), before + 1)
  assert(vim.bo.readonly and not vim.bo.modifiable)
  local log_buffer = vim.api.nvim_get_current_buf()
  return settings, status, log_buffer
end

T["log_reload_handles_missing_files_and_reuses_the_tab"] = function()
  local settings, status, log_buffer = open_log()
  local path = status.path
  local before = #vim.api.nvim_list_tabpages()
  local log_text = buffer.text(log_buffer)
  assert(log_text:find("request  #1", 1, true), log_text)
  assert(log_text:find('"method": "operation/start"', 1, true), log_text)
  assert(log_text:find('"a,b"', 1, true), log_text)
  vim.fn.delete(path)
  keymap.invoke("R")
  eq(buffer.line(log_buffer, 1), "No log events yet")
  vim.fn.writefile({ '{"timestamp_ms":1700000000123,"event":"request","payload":{"method":"operation/start"}}' }, path)
  vim.fn.writefile({ '{"timestamp_ms":1700000000123,"event":"response","payload":{"ok":true}}' }, path, "a")
  keymap.invoke("R")
  log_text = buffer.text(log_buffer)
  assert(log_text:find("response  #2", 1, true), log_text)
  settings.log("settings-session", "open")
  assert(#vim.api.nvim_list_tabpages() == before, "log open duplicated the tab")
  eq(vim.api.nvim_get_current_buf(), log_buffer)
end

T["log_refresh_and_reset_update_diagnostic_loss"] = function()
  local settings, status = open_log()
  assert(not vim.wo.winbar:find("lost", 1, true), "zero losses appeared as diagnostic loss")
  status.rejected_record_count = 7
  local refresh = keymap.get("R")
  refresh.callback()
  assert(vim.wo.winbar:find("7 records lost", 1, true), "log refresh hid host-reported saturation")
  status.rejected_record_count = 0
  settings.adopt(vim.deepcopy(status))
  assert(not vim.wo.winbar:find("lost", 1, true), "adopting reset host status retained diagnostic loss")
end

T["rotated_utf8_log_chunks_reassemble_in_order_and_report_missing_parts"] = function()
  local _, status, log_buffer = open_log()
  local path = status.path
  local refresh = keymap.get("R")
  local logical = vim.json.encode({ timestamp_ms = 1700000000123, event = "chunked",
    payload = { text = "λ retained across rotations" } })
  local split = assert(logical:find("λ", 1, true))
  local function chunk(sequence, payload)
    local hex = payload:gsub(".", function(byte) return ("%02x"):format(byte:byte()) end)
    return vim.json.encode({ trace_chunk = { id = "retained-large-record", sequence = sequence,
      part_count = 3, payload_hex = hex } })
  end
  vim.fn.writefile({ chunk(0, logical:sub(1, split)) }, path .. ".10")
  vim.fn.writefile({ chunk(1, logical:sub(split + 1, split + 1)) }, path .. ".1")
  vim.fn.writefile({ chunk(2, logical:sub(split + 2)),
    '{"timestamp_ms":1700000000123,"event":"ordinary","payload":{"after_chunk":true}}' }, path)
  refresh.callback()
  local log_text = buffer.text(log_buffer)
  assert(log_text:find("chunked  #1", 1, true) and log_text:find("λ retained across rotations", 1, true),
    "log viewer did not reassemble UTF-8 fragments across all retained archives: " .. log_text)
  assert(log_text:find("ordinary  #2", 1, true), "chunk reassembly lost ordinary records or logical ordering")
  assert(not log_text:find("unknown event", 1, true) and not log_text:find("trace_chunk", 1, true),
    "chunk transport envelopes appeared as log events")
  vim.fn.delete(path .. ".10")
  refresh.callback()
  log_text = buffer.text(log_buffer)
  assert(log_text:find("Incomplete retained log record", 1, true), "missing archived fragments disappeared silently")
  assert(log_text:find("ordinary  #2", 1, true), "incomplete chunks hid the following ordinary event")
end

T["clearing_log_preserves_level_and_cancelling_picker_leaves_logging_off"] = function()
  local settings, status, log_buffer = open_log()
  local picker = require("forge.views.picker")
  settings.log("settings-session", "clear")
  eq(status.level, "trace")
  eq(buffer.line(log_buffer, 1), "No log events yet")
  settings.log("settings-session", "none")
  eq(status.level, "none")
  settings.log("settings-session")
  assert(picker.is_open("harness-log-level"), "/log did not open the level picker")
  picker.close()
  eq(status.level, "none")
end

T["log_level_picker_retains_failed_saves_and_ignores_stale_responses"] = function()
  require("forge").setup({ log_level = "info", harness = { provider = "mock" } })
  local picker = require("forge.views.picker")
  local settings = require("forge.views.harness.settings")
  local errors = dofile("nvim/lua/forge/tests/support/notify.lua").capture({ notifications = true })
  local pending = {}
  require("forge.client").request = function(request, callback)
    if request.method == "host.trace.status" then callback({ level = "info" })
    else
      eq(request.method, "host.trace.configure")
      pending[#pending + 1] = { params = request.params, callback = callback }
    end
  end
  settings.log("session")
  local current = picker._state_for_test()
  require("forge.views.picker.state").move(current.state, current.spec, -1)
  keymap.invoke("<CR>", { buffer = current.buf })
  eq(pending[1].params, { level = "warn" })
  pending[1].callback(nil, "settings write failed")
  assert(picker.is_open("harness-log-level"), "failed save dismissed the level picker")
  eq(errors[#errors].message, "settings write failed")
  keymap.invoke("<CR>", { buffer = current.buf })
  settings.log("session")
  local replacement = picker._state_for_test()
  pending[2].callback({ level = "warn" })
  eq(picker._state_for_test(), replacement)
  assert(picker.is_open("harness-log-level"), "stale save closed the replacement picker")
  picker.close()
end

-- `/log open` is typed in the composer, so the viewer opens while Insert mode is active. The
-- read-only log must start in Normal mode; Insert mode used to carry over into it.
T["log_open_from_insert_mode_starts_in_normal_mode"] = function()
  local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
  local path = temp.directory("settings-log-mode") .. "/trace.jsonl"
  vim.fn.writefile({ '{"timestamp_ms":1700000000123,"event":"request","payload":{}}' }, path)
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE" })
  MiniTest.finally(function() pcall(child.stop) end)
  child.lua([[
    vim.opt.runtimepath:prepend(vim.fn.getcwd() .. "/nvim")
    local path = ...
    require("forge.client").request = function(_, callback)
      callback({ level = "info", path = path, rejected_record_count = 0 })
    end
    _G.composer_buffer = vim.api.nvim_get_current_buf()
  ]], { path })
  child.type_keys("i")
  eq(child.api.nvim_get_mode().mode, "i")
  child.lua([[require("forge.views.harness.settings").log("session", "open")]])
  assert(child.api.nvim_get_current_buf() ~= child.lua_get("_G.composer_buffer"), "the log viewer did not open")
  wait_until(function() return child.api.nvim_get_mode().mode == "n" end,
    "the log viewer stayed in Insert mode")
end

return T
