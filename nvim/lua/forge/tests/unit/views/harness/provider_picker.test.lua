-- Unit tests for `forge.views.harness.provider_picker` (provider_picker.lua).
local MiniTest = require("mini.test")
local eq = MiniTest.expect.equality
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["instructions shows saved exclusions and toggles the selected source"] = function()
  require("forge").setup()
  local picker = require("forge.views.picker")
  local picker_state = require("forge.views.picker.state")
  local provider_picker = require("forge.views.harness.provider_picker")
  local source = require("forge.lsp.source")
  local reads = {}
  source.read = function(path, receive) reads[path] = receive end
  local enabled = {
    id = "shared", path = "/shared/general.instructions.md",
    file_name = "general.instructions.md", scope = "user", apply_to = {}, excluded = false,
  }
  local excluded = {
    id = "repo", path = "/checkout/.github/general.instructions.md",
    file_name = "general.instructions.md", scope = "workspace",
    apply_to = { "**/*.ts", "**/*.tsx" }, excluded = true,
  }
  mock_client.respond({
    ["session.active.provider.instructions.list"] = function(spec, callback)
      eq(spec.session_id, "copilot-session")
      callback({ excluded, enabled })
    end,
    ["session.active.provider.instructions.set"] = function(spec, callback)
      eq(spec.session_id, "copilot-session")
      eq(spec.params, { id = "repo", excluded = false })
      callback({ vim.tbl_extend("force", excluded, { excluded = false }), enabled })
    end,
  })

  local opened
  local win = vim.api.nvim_get_current_win()
  provider_picker.open_instructions({
    host = { window_list = { win }, control_win = win },
    session_id = "copilot-session",
    is_current = function() return true end,
    open_source = function(path) opened = path end,
  })
  local instance = picker._state_for_test()
  local page = picker_state.page(instance.state, instance.spec)
  eq(page.column_headers, { "File", "Applies to" })
  eq(vim.tbl_map(function(option) return option.columns end, page.option_list), {
    { "●  general.instructions.md", "Always" },
    { "○  general.instructions.md", "**/*.ts, **/*.tsx" },
  })
  local lines = instance.frame.lines
  local user_row = instance.frame.section_line[1]
  local workspace_row = instance.frame.section_line[2]
  eq({ lines[user_row], lines[workspace_row - 1], lines[workspace_row] }, { "  User", "", "  Workspace" })
  local function preview_window()
    for _, window in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
      local config = vim.api.nvim_win_get_config(window)
      if config.relative == "win" and config.win == win and config.focusable == false then return window end
    end
  end
  instance.spec.on_change({ option = page.option_list[2], preview_height = 4 })
  reads[excluded.path]("# Workspace rules\r\n\r\nOnly for TypeScript.\r\n")
  reads[enabled.path]("# Stale user rules")
  local preview = assert(preview_window())
  eq(vim.api.nvim_buf_get_lines(vim.api.nvim_win_get_buf(preview), 0, -1, false),
    { "# Workspace rules", "", "Only for TypeScript." })
  eq(vim.api.nvim_get_current_win(), instance.win)
  eq(instance.spec.action_list[1].command, "toggle_field")
  instance.spec.action_list[1].callback({ option = page.option_list[2] })
  instance = picker._state_for_test()
  page = picker_state.page(instance.state, instance.spec)
  eq(page.option_list[2].columns, { "●  general.instructions.md", "**/*.ts, **/*.tsx" })
  eq(page.subtitle, "Changes apply when Copilot opens or resumes")
  instance.spec.on_confirm({ option = page.option_list[2] })
  wait_until(function() return opened ~= nil end, "opening the instruction did not settle")
  eq(opened, excluded.path)
  picker.close(false)
  eq(preview_window(), nil)
end

T["provider_catalog"] = function()
  require("forge").setup()

  dofile("nvim/lua/forge/tests/support/provider_catalog.lua").install()
  local picker = require("forge.views.picker")
  local picker_state = require("forge.views.picker.state")
  local provider_catalog = require("forge.views.harness.provider_catalog")
  local provider_picker = require("forge.views.harness.provider_picker")
  local session = require("forge.session")

  local skill_enabled = { walkthrough = true, imagegen = false }
  local mcp_enabled = false
  local workspace_mcp_enabled = false

  local catalog_requests = mock_client.respond({
    ["session.active.provider.skill.list"] = function(_, callback)
      callback({
        {
          name = "walkthrough",
          resource_id = "import:workspace-walkthrough",
          scope = "workspace",
          path = "D:/repo/.rulesync/skills/walkthrough/SKILL.md",
          description = "Build a review walkthrough",
          enabled = skill_enabled.walkthrough,
          user_invocable = true,
        },
        {
          name = "imagegen",
          scope = "global",
          path = "D:/config/rulesync-global/.rulesync/skills/imagegen/SKILL.md",
          description = "Generate an image",
          enabled = skill_enabled.imagegen,
          user_invocable = true,
        },
        {
          name = "internal-helper",
          description = "Provider internal skill",
          enabled = true,
          user_invocable = false,
        },
      })
    end,
    ["settings.skill.set_enabled"] = function(request_specification, callback)
      local params = request_specification.params or {}
      assert(params.scope == "workspace" and params.resource_id == "import:workspace-walkthrough",
        "skill toggle must preserve the selected resource identity and workspace scope")
      skill_enabled[params.name] = params.enabled
      callback({ name = params.name, enabled = params.enabled })
    end,
    ["session.active.provider.mcp.list"] = function(_, callback)
      callback({
        {
          name = "github-mcp",
          resource_id = "import:global-github",
          scope = "global",
          source_path = "D:/config/rulesync-global/.rulesync/mcp.json",
          transport = "stdio",
          enabled = mcp_enabled,
          status = mcp_enabled and "connected" or "disabled",
          token_count = 704,
          token_estimated = true,
          tools = {
            { name = "actions_list" },
            { name = "user_get" },
          },
        },
        {
          name = "github-mcp",
          resource_id = "import:workspace-github",
          scope = "workspace",
          transport = "stdio",
          enabled = workspace_mcp_enabled,
          status = workspace_mcp_enabled and "connected" or "disabled",
        },
      })
    end,
    ["settings.mcp.set_enabled"] = function(request_specification, callback)
      local params = request_specification.params or {}
      if params.resource_id == "import:workspace-github" then
        assert(params.scope == "workspace", "workspace MCP toggle must write its displayed scope")
        workspace_mcp_enabled = params.enabled
      else
        assert(params.scope == "global" and params.resource_id == "import:global-github",
          "global MCP toggle must preserve the selected resource identity and scope")
        mcp_enabled = params.enabled
      end
      callback({ name = params.name, enabled = params.enabled })
    end,
  })

  session.harness.session = {
    id = "provider-catalog-test",
    provider = "fixture_alpha",
    workspace = "D:/repo",
  }
  session.harness.capability = {
    catalog = { skill = true, mcp = true, live_mcp_mutation = false },
  }
  provider_catalog.clear()

  local input_buf = buffer.scratch()
  require("forge.shared.prompt").attach(input_buf, { session = session.harness })
  vim.api.nvim_win_set_buf(0, input_buf)
  buffer.set(input_buf, { "$wa" })
  vim.api.nvim_win_set_cursor(0, { 1, 3 })
  local command_source = require("forge.views.harness.completion.command_source").new()
  assert(command_source:enabled(), "$ completion should activate for the first token")
  local completion
  command_source:get_completions({}, function(result) completion = result end)
  assert(completion ~= nil, "$ completion should return provider skills")
  assert(#completion.items == 1, "$ completion should hide disabled skills")
  assert(completion.items[1].label == "$walkthrough", "$ completion should label the enabled skill")
  assert(completion.items[1].textEdit.newText == "walkthrough ", "$ completion should preserve the leading $")

  buffer.set(input_buf, { "use $ now" })
  vim.api.nvim_win_set_cursor(0, { 1, 5 })
  eq(command_source:enabled(), true)
  command_source:get_completions({}, function(result) completion = result end)
  eq(completion.items[1].textEdit.range.start, { line = 0, character = 5 })
  buffer.set(input_buf, { "$walkthrough explain" })
  vim.api.nvim_win_set_cursor(0, { 1, 20 })
  assert(not command_source:enabled(), "$ completion should stop after the skill selector")

  local host = { window_list = { vim.api.nvim_get_current_win() }, control_win = vim.api.nvim_get_current_win() }
  local inserted_text
  provider_picker.open_skills({
    host = host,
    on_insert = function(text) inserted_text = text end,
  })
  local skill_picker = picker._state_for_test()
  assert(skill_picker ~= nil, "/skills should open the shared picker")
  local skill_page = picker_state.page(skill_picker.state, skill_picker.spec)
  assert(skill_page.option_list[1].label == "✓ walkthrough", "enabled skills should use the check icon")
  assert(skill_page.option_list[2].label == "× imagegen", "disabled skills should use the cross icon")
  assert(#skill_page.option_list == 2, "/skills should hide provider-internal skills")
  assert(vim.deep_equal(skill_page.column_headers, { "Skill", "Source", "Description" }),
    "skills should label source separately from description")
  assert(skill_page.option_list[1].columns[2] == "Workspace" and skill_page.option_list[2].columns[2] == "Global",
    "skills should preserve both source scopes")
  skill_picker.spec.action_list[2].callback({ option = skill_page.option_list[1] })
  skill_picker = picker._state_for_test()
  assert(vim.iter(skill_picker.frame.lines):any(function(line)
    return line:find("D:/repo/.rulesync/skills/walkthrough/SKILL.md", 1, true)
  end), "Tab should reveal the skill's source definition")
  skill_picker.spec.on_confirm({ option = skill_page.option_list[1] })
  assert(inserted_text == "$walkthrough ", "Enter should insert an enabled skill selector")

  skill_picker.spec.action_list[1].callback({ option = skill_page.option_list[1] })
  skill_picker = picker._state_for_test()
  skill_page = picker_state.page(skill_picker.state, skill_picker.spec)
  assert(skill_page.option_list[1].label == "× walkthrough", "Space should disable an enabled skill")
  inserted_text = nil
  assert(skill_picker.spec.on_confirm({ option = skill_page.option_list[1] }) == false,
    "Enter should reject a disabled skill")
  assert(inserted_text == nil, "disabled skills should not enter the composer")
  buffer.set(input_buf, { "$wa" })
  vim.api.nvim_win_set_cursor(0, { 1, 3 })
  completion = nil
  command_source:get_completions({}, function(result) completion = result end)
  assert(completion ~= nil and #completion.items == 0,
    "disabling a skill should remove it from $ completion")
  picker.close(false)

  local mutation
  provider_picker.open_mcp({
    host = host,
    on_mutation = function(result) mutation = result end,
  })
  local mcp_picker = picker._state_for_test()
  assert(mcp_picker ~= nil, "/mcp should open the shared picker")
  local mcp_page = picker_state.page(mcp_picker.state, mcp_picker.spec)
  assert(vim.deep_equal(mcp_page.column_headers, { "Server", "Source", "Transport", "Tokens", "Status" }),
    "MCP picker should label each structured column")
  assert(mcp_page.option_list[1].columns[2] == "Global"
      and mcp_page.option_list[1].columns[3] == "stdio"
      and mcp_page.option_list[1].columns[4] == "~704 tokens",
    "MCP transport and token values should occupy their labeled columns")
  assert(mcp_page.option_list[1].label == "○ github-mcp", "disabled MCPs should use the empty-circle icon")
  assert(mcp_page.option_list[1].detail:find("stdio", 1, true) ~= nil, "MCP rows should show transport")
  assert(mcp_page.option_list[1].detail:find("~704 tokens", 1, true) ~= nil,
    "MCP rows should distinguish estimated token counts")

  mcp_picker.spec.action_list[2].callback({ option = mcp_page.option_list[1] })
  mcp_picker = picker._state_for_test()
  assert(vim.iter(mcp_picker.frame.lines):any(function(line)
    return line:find("Tools: actions_list, user_get", 1, true) ~= nil
  end), "Tab should unfold cached tools into real picker lines")
  assert(vim.iter(mcp_picker.frame.lines):any(function(line)
    return line:find("D:/config/rulesync-global/.rulesync/mcp.json", 1, true)
  end), "MCP details should reveal the source configuration")

  mcp_page = picker_state.page(mcp_picker.state, mcp_picker.spec)
  mcp_picker.spec.action_list[1].callback({ option = mcp_page.option_list[1] })
  assert(mutation and mutation.enabled, "Space should report the completed MCP enable mutation")
  mcp_picker = picker._state_for_test()
  mcp_page = picker_state.page(mcp_picker.state, mcp_picker.spec)
  assert(mcp_page.option_list[1].label == "✓ github-mcp", "connected MCPs should use the check icon")
  assert(vim.tbl_contains(vim.tbl_map(function(request) return request.spec.method end, catalog_requests),
    "settings.mcp.set_enabled"),
    "MCP toggles should use the normalized broker operation")
  assert(mcp_page.option_list[2].columns[2] == "Workspace", "workspace MCP must display its source scope")
  mcp_picker.spec.action_list[1].callback({ option = mcp_page.option_list[2] })
  mcp_picker = picker._state_for_test()
  mcp_page = picker_state.page(mcp_picker.state, mcp_picker.spec)
  assert(mcp_page.option_list[2].label == "✓ github-mcp" and workspace_mcp_enabled and mcp_enabled,
    "workspace MCP toggle must enable that resource while preserving the same-name global resource")

  picker.close(false)
  provider_catalog.clear()
  local initial_requests = mock_client.record()
  provider_picker.open_mcp({ host = host })
  mcp_picker = picker._state_for_test()
  assert(mcp_picker.frame.lines[1] ~= nil, "MCP picker must open before inventory arrives")
  assert(vim.iter(mcp_picker.frame.lines):any(function(line) return line:find("Loading MCP", 1, true) end),
    "pending catalog should show loading feedback")
  picker.close(false)
  initial_requests[1].callback({ { name = "late", enabled = true, status = "connected" } })
  assert(picker._state_for_test() == nil, "closed pending picker must not reopen after inventory arrives")
  provider_picker.open_mcp({ host = host })
  initial_requests[2].callback(nil, "simulated initial failure")
  mcp_picker = picker._state_for_test()
  assert(vim.iter(mcp_picker.frame.lines):any(function(line) return line:find("simulated initial failure", 1, true) end),
    "catalog failures must remain visible in the picker")
  picker.close(false)
  -- The picker polls MCP status from a repeating `vim.uv` timer. A mock timer lets the fixture
  -- advance ticks deterministically instead of waiting for the real interval.
  local active_timer_set, now = {}, 0
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(vim.uv, "now", function() return now end)
  stub(vim.uv, "new_timer", function()
    local timer = {}
    function timer:start(delay, interval, callback)
      self.callback, self.interval, active_timer_set[self] = callback, interval, now + delay
    end
    function timer:stop() active_timer_set[self] = nil end
    function timer:close() self.closed = true active_timer_set[self] = nil end
    function timer:is_closing() return self.closed == true end
    function timer:is_active() return active_timer_set[self] ~= nil end
    return timer
  end)
  local function flush_scheduled()
    local flushed = false
    vim.schedule(function() flushed = true end)
    wait_until(function() return flushed end, "scheduled callbacks did not run")
  end
  local function advance_ticks(count)
    for _ = 1, count do
      now = now + 128
      local timer_list = vim.tbl_keys(active_timer_set)
      for _, timer in ipairs(timer_list) do
        if active_timer_set[timer] and active_timer_set[timer] <= now then
          active_timer_set[timer] = timer.interval > 0 and now + timer.interval or nil
          timer.callback()
        end
      end
      flush_scheduled()
    end
  end
  -- Advance at most two catalog refresh intervals.
  local function advance_until(predicate, message)
    for _ = 1, 34 do
      if predicate() then return end
      advance_ticks(1)
    end
    assert(predicate(), message)
  end
  local catalog_reads = 0
  local pending_refresh
  local pending_tools
  mock_client.respond({
    ["session.active.provider.mcp.list"] = function(request, callback)
      if request.params.details == "starting-server" then
        pending_tools = callback
        return
      end
      catalog_reads = catalog_reads + 1
      if catalog_reads == 1 then
        callback({
          { name = "starting-server", enabled = true, status = "loading" },
          { name = "unknown-server", enabled = true, status = "unavailable" },
        })
      else
        pending_refresh = callback
      end
    end,
  })
  provider_picker.open_mcp({ host = host })
  for _, icon in ipairs({ "◐", "◓", "◑", "◒", "◐" }) do
    mcp_picker = picker._state_for_test()
    mcp_page = picker_state.page(mcp_picker.state, mcp_picker.spec)
    MiniTest.expect.equality(mcp_page.option_list[1].label, icon .. " starting-server")
    MiniTest.expect.equality(mcp_page.option_list[2].label, icon .. " unknown-server")
    MiniTest.expect.equality(mcp_page.option_list[2].columns[5], "status unavailable")
    advance_ticks(1)
  end
  -- Skip two frames while the editor is busy. The next callback catches up to 1024 ms.
  now = now + 256
  advance_ticks(1)
  mcp_picker = picker._state_for_test()
  eq(picker_state.page(mcp_picker.state, mcp_picker.spec).option_list[1].label, "◐ starting-server")
  advance_until(function() return pending_refresh ~= nil end,
    "starting servers should refresh their status without reopening the picker")
  advance_ticks(34)
  assert(catalog_reads == 2, "status refreshes must not overlap")
  pending_refresh({ { name = "starting-server", enabled = true, status = "connected" } })
  mcp_picker = picker._state_for_test()
  mcp_page = picker_state.page(mcp_picker.state, mcp_picker.spec)
  assert(mcp_page.option_list[1].label == "✓ starting-server", "refresh should replace starting status")
  mcp_picker.spec.action_list[2].callback({ option = mcp_page.option_list[1] })
  assert(pending_tools, "expanding a connected server must request details separately from status")
  pending_refresh = nil
  advance_until(function() return pending_refresh ~= nil end,
    "connected servers must keep refreshing without returning to starting")
  mcp_picker = picker._state_for_test()
  mcp_page = picker_state.page(mcp_picker.state, mcp_picker.spec)
  assert(mcp_page.option_list[1].label == "✓ starting-server", "pending refresh must preserve connected status")
  pending_refresh({ { name = "starting-server", enabled = true, status = "failed", status_detail = "connection closed" } })
  mcp_picker = picker._state_for_test()
  mcp_page = picker_state.page(mcp_picker.state, mcp_picker.spec)
  assert(mcp_page.option_list[1].detail:find("connection closed", 1, true),
    "the open picker must observe later connection failures")
  assert(mcp_page.option_list[1].columns[5] == "failed: connection closed",
    "the Status column must explain why a server failed")
  pending_tools({ { name = "starting-server", status = "connected", tools = { { name = "obsolete" } } } })
  assert(not vim.iter(picker._state_for_test().frame.lines):any(function(line)
    return line:find("obsolete", 1, true) ~= nil
  end), "a tool reply after disconnect must not restore stale details")
  pending_refresh = nil
  advance_until(function() return pending_refresh ~= nil end, "failed rows must remain refreshable")
  pending_refresh({ { name = "starting-server", enabled = true, status = "unavailable",
    status_detail = "missing environment variable FIXTURE_KEY", transport = "stdio" } })
  mcp_picker = picker._state_for_test()
  mcp_page = picker_state.page(mcp_picker.state, mcp_picker.spec)
  assert(mcp_page.option_list[1].columns[5] == "status unavailable: missing environment variable FIXTURE_KEY",
    "the Status column must retain the unavailable reason")
  advance_ticks(1)
  mcp_picker = picker._state_for_test()
  mcp_page = picker_state.page(mcp_picker.state, mcp_picker.spec)
  MiniTest.expect.equality(mcp_page.option_list[1].label, "◓ starting-server")
  assert(vim.iter(picker._state_for_test().frame.lines):any(function(line)
    return line:find("missing environment variable FIXTURE_KEY", 1, true) ~= nil
  end), "expanded MCP details must preserve the full failure reason")
  picker.close(false)
  catalog_reads = 0
  pending_refresh = nil
  provider_picker.open_mcp({ host = host })
  advance_until(function() return pending_refresh ~= nil end, "second picker should poll")
  picker.close(false)
  local old_refresh = pending_refresh
  mock_client.respond({
    ["session.active.provider.mcp.list"] = function(_, callback)
      callback({ { name = "replacement", enabled = true, status = "connected" } })
    end,
  })
  provider_picker.open_mcp({ host = host })
  old_refresh({ { name = "obsolete", enabled = true, status = "loading" } })
  mcp_picker = picker._state_for_test()
  mcp_page = picker_state.page(mcp_picker.state, mcp_picker.spec)
  assert(mcp_page.option_list[1].id == "replacement", "closed picker responses must not replace a newer picker")
  picker.close(false)
  mutation = nil
  local fail_refresh = false
  mock_client.respond({
    ["settings.mcp.set_enabled"] = function(_, callback)
      fail_refresh = true
      callback({ name = "server", enabled = true })
    end,
    ["session.active.provider.mcp.list"] = function(_, callback)
      if fail_refresh then
        callback(nil, "simulated refresh failure")
      else
        callback({ { name = "server", enabled = false, status = "disabled" } })
      end
    end,
  })
  provider_picker.open_mcp({ host = host, on_mutation = function(result) mutation = result end })
  mcp_picker = picker._state_for_test()
  mcp_page = picker_state.page(mcp_picker.state, mcp_picker.spec)
  mcp_picker.spec.action_list[1].callback({ option = mcp_page.option_list[1] })
  assert(mutation and mutation.enabled,
    "successful mutation must reach its observer even if status refresh fails")
  picker.close(false)
end

T["future_resource_default_preserves_live_selection"] = function()
  require("forge").setup()
  local equal = MiniTest.expect.equality
  local controller = require("forge.views.harness.controller")
  local picker = require("forge.views.picker")
  local state = require("forge.session").harness
  local workspace = vim.fn.getcwd()
  state.session = { id = "open-antigravity", provider = "antigravity", workspace = workspace }
  state.transcript_win = vim.api.nvim_get_current_win()
  state.capability = { catalog = { skill = true, mcp = true }, integration = { limitations = {
    { id = "skill_mutation", support = "unsupported" }, { id = "mcp_mutation", support = "unsupported" },
  } } }
  local requests = mock_client.respond({
    ["session.active.provider.skill.list"] = { { name = "guide", enabled = true, resource_id = "skill:guide", scope = "workspace" } },
    ["session.active.provider.mcp.list"] = { { name = "tool", enabled = true, status = "connected", resource_id = "mcp:tool", scope = "global" } },
    ["settings.skill.set_enabled"] = { state = "saved" },
    ["settings.mcp.set_enabled"] = { state = "saved" },
  })

  for _, source in ipairs({
    { open = controller.open_skill_picker, kind = "skill", name = "guide", scope = "workspace" },
    { open = controller.open_mcp_picker, kind = "mcp", name = "tool", scope = "global" },
  }) do
    source.open()
    local view = assert(picker._state_for_test())
    local page = view.spec.page_list[1]
    local actions = assert(view.spec.action_list)
    equal(vim.iter(actions):any(function(action) return action.key == "<Space>" end), false)
    local disable = assert(vim.iter(actions):find(function(action) return action.key == "d" end))
    disable.callback({ option = page.option_list[1] })
    local request = requests[#requests].spec
    equal(request.method, "settings." .. source.kind .. ".set_enabled")
    equal(request.session_id, nil)
    equal(request.params, { name = source.name, resource_id = source.kind .. ":" .. source.name,
      workspace = workspace, scope = source.scope, enabled = false })
    equal(picker._state_for_test().spec.page_list[1].option_list[1].value.enabled, true)
    picker.close(false)
  end
end

return T
