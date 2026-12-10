local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function fixture()
  local state = require("forge.session").harness
  state.session = { id = "source-session", provider = "claude", workspace = "workspace" }
  local picker = require("forge.views.picker")
  local spec
  stub(picker, "open", function(next_spec) spec = next_spec end)
  stub(picker, "update", function(next_spec) spec = next_spec end)
  stub(picker, "is_open", function(owner) return spec ~= nil and spec.owner == owner end)
  stub(picker, "close", function() spec = nil end)
  local requests = mock_client.record()
  local function option(label)
    for _, candidate in ipairs(spec.page_list[1].option_list) do
      if candidate.label == label then return candidate end
    end
    error("missing context row " .. label)
  end
  return {
    state = state,
    requests = requests,
    option = option,
    open = function() require("forge.views.harness.context").open(state, {}) end,
    close = picker.close,
    spec = function() return spec end,
    page = function() return spec.page_list[1] end,
    expand = function(label) spec.action_list[1].callback({ option = option(label) }) end,
  }
end

local function snapshot(overrides)
  return vim.tbl_extend("force", {
    session_id = "source-session",
    inspected_at_ms = 1780000000000,
    notices = {},
    reads = {},
    resources = {},
  }, overrides)
end

local function breakdown(used, categories)
  return { usage = { used = used, size = 200000, reserved = 0 }, categories = categories }
end

local function category(section, tokens, entries)
  return { section = section, label = section, kind = "used", tokens = tokens, entries = entries or {} }
end

local function tool(name, tokens, presence)
  return {
    source = { kind = "mcp_tool", server = "github", name = name },
    label = name, tokens = tokens, presence = presence, entries = {},
  }
end

T["renders_share_from_the_same_window_report"] = function()
  local view = fixture()
  local measured = {
    category("conversation", 24000),
    category("mcp_tools", 1300, { {
      source = { kind = "mcp_server", name = "github" },
      label = "github", tokens = 1300, presence = "attributed",
      entries = { tool("search_code", 1300, "loaded"), tool("read", 80, "unknown") },
    } }),
    {
      section = "mcp_tools", label = "Deferred MCP tools", kind = "deferred", tokens = 300,
      entries = { {
        source = { kind = "mcp_server", name = "github" },
        label = "github", tokens = 300, presence = "deferred",
        entries = { tool("list_issues", 300, "deferred") },
      } },
    },
  }
  view.open()
  eq(view.requests[1].spec.session_id, "source-session")
  eq(view.requests[1].spec.method, "session.active.provider.context.get")
  eq(view.requests[1].spec.params, { kind = "snapshot" })
  view.requests[1].callback(snapshot({ breakdown = breakdown(34800, measured), last_usage = { used = 100, size = 200 } }))
  eq(view.page().title, "Context")
  local frame = require("forge.views.picker.layout").build(view.page(), 1, 100)
  eq({ frame.lines[1], frame.lines[2] }, {
    "  Claude Code · 34,800 / 200,000 tokens · 17.4% full", "",
  })
  eq(view.option("Conversation").columns[3], "69.0%")
  view.expand("Tool definitions")
  view.expand("MCP tools")
  view.expand("github")
  eq(view.option("search_code").columns[3], "3.7%")
  eq(view.option("list_issues").columns[3], "")
  eq(view.option("read").columns[3], "")

  view.open()
  view.requests[2].callback(snapshot({ breakdown = breakdown(0, { category("conversation", 0) }) }))
  eq(view.option("Conversation").columns[2], "0")
  eq(view.option("Conversation").columns[3], "")

  view.state.session.provider = "copilot"
  view.open()
  view.requests[3].callback(snapshot({ breakdown = breakdown(50000, { {
    section = "skills", label = "Skills", kind = "unknown", tokens = 0,
    entries = {
      { source = { kind = "skill" }, label = "rust", tokens = 1200, presence = "attributed", entries = {} },
    },
  } }) }))
  eq(view.option("Skills").columns[2], "")
  view.expand("Skills")
  eq(view.option("rust").columns[3], "2.4%")
end

T["labels_fallback_usage_and_read_evidence"] = function()
  local view = fixture()
  local opened
  stub(require("forge.views.harness.source_actions"), "open_file", function(workspace, source)
    opened = { workspace, source.path }
  end)
  for index, provider in ipairs({ "claude", "copilot", "codex", "antigravity" }) do
    view.state.session.provider = provider
    view.open()
    view.requests[index].callback(snapshot({
      breakdown = vim.NIL,
      last_usage = { used = 28600, size = 128000 },
      reads = {
        { kind = "instruction", label = "AGENTS.md", path = "AGENTS.md", exchange_ordinal = 2, turn_id = "a" },
        { kind = "skill", label = "rust", path = "rust/SKILL.md", exchange_ordinal = 3, turn_id = "b" },
      },
      resources = {
        { kind = "skill", label = "rust", path = "rust/SKILL.md", presence = "available" },
        { kind = "mcp_server", label = "github", presence = "selected", status = vim.NIL },
      },
    }))
    local labels = vim.tbl_map(function(option) return option.label end, view.page().option_list)
    eq(labels, { "Last reported usage", "Conversation", "System", "Tool definitions", "Skills" })
    eq(view.page().column_headers, { "Context", "Tokens", "Share", "Evidence" })
    eq(view.option("Conversation").columns[4], "Not reported")
    view.expand("System")
    eq(view.option("AGENTS.md").columns[4], "Observed load · Exchange 2 · Turn a")
    view.expand("Skills")
    eq(view.option("rust").columns[4], "Observed read · Exchange 3 · Turn b · Available")
    view.expand("Tool definitions")
    view.expand("MCP tools")
    eq(view.option("github").columns[4], "Selected")
  end
  view.spec().on_confirm({ option = view.option("AGENTS.md") })
  wait_until(function() return opened ~= nil end, "Context source did not open")
  eq(opened, { "workspace", "AGENTS.md" })
  view.open()
  view.requests[5].callback(snapshot({ breakdown = vim.NIL, last_usage = vim.NIL }))
  eq(view.page().option_list[1].label, "No usage reported yet")
end

T["expands_mcp_catalog_without_changing_share"] = function()
  local view = fixture()
  local target = { binding = "binding-1", resource_revision = 2 }
  local resource = { kind = "mcp_server", label = "github", status = "connected", can_list_tools = true }
  for _, measured in ipairs({ false, true }) do
    view.state.session.provider = measured and "copilot" or "codex"
    view.open()
    view.requests[#view.requests].callback(snapshot({
      catalog = target,
      resources = { resource },
      breakdown = measured and breakdown(50000, { category("mcp_tools", 7000, { {
        source = { kind = "mcp_server", name = "github" },
        label = "github", tokens = 7000, presence = "attributed", entries = {},
      } }) }) or vim.NIL,
    }))
    view.expand("Tool definitions")
    view.expand("MCP tools")
    view.expand("github")
    local request = view.requests[#view.requests]
    eq(request.spec.params, { kind = "mcp_server", target = target, name = "github" })
    request.callback({ name = "github", tools = { "search_code" }, estimated_schema_tokens = 6900, notice = vim.NIL })
    local columns = view.option("github").columns
    eq({ columns[2], columns[3], columns[4] }, measured
      and { "7,000", "14.0%", "In context · Connected" } or { "~6,900", "", "Connected · Schema estimate" })
    eq(view.option("search_code").columns[4], "Available")
    local count = #view.requests
    view.expand("github")
    view.expand("github")
    eq(#view.requests, count)
    eq(view.option("search_code").columns[3], "")
  end
end

T["ignores_replies_for_a_retired_picker"] = function()
  local view = fixture()
  view.open()
  view.open()
  local current = view.spec()
  view.requests[1].callback(snapshot({}))
  eq(view.spec(), current)
  view.requests[2].callback(snapshot({
    catalog = { binding = "binding-1", resource_revision = 2 },
    resources = { { kind = "mcp_server", label = "github", presence = "selected", can_list_tools = true } },
  }))
  view.expand("Tool definitions")
  view.expand("MCP tools")
  view.expand("github")
  current = view.spec()
  view.state.session.id = "next-session"
  view.requests[3].callback({ name = "github", tools = { "search_code" } })
  eq(view.spec(), current)
  view.close()
  view.requests[3].callback(nil, "late failure")
  eq(view.spec(), nil)
end

return T
