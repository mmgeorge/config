local client = require("forge.client")
local picker = require("forge.views.picker")
local session = require("forge.session")
local source_actions = require("forge.views.harness.source_actions")

local M = {}

---@class ForgeContextRow
---@field id string
---@field label string
---@field children ForgeContextRow[]
---@field tokens integer?
---@field included boolean?
---@field evidence string[]?
---@field path string?
---@field source_kind string?
---@field server_name string?
---@field tool_name string?
---@field can_list_tools boolean?
---@field estimate integer?

---@class ForgeContextView
---@field session_id string
---@field owner string
---@field snapshot table?
---@field expanded table<string, boolean>
---@field server_details table<string, table>
---@field provider_name string
---@field host table
---@field current fun(): boolean
---@field open_source fun(path: string)
---@field fold fun(view: ForgeContextView, row: ForgeContextRow)

local snapshot_method = "session.active.provider.context.get"
local provider_label = { claude = "Claude Code", codex = "Codex", copilot = "Copilot", antigravity = "Antigravity" }
local category_evidence = { deferred = "Deferred", reserved = "Reserved", free = "Free", unknown = "Unknown inclusion" }
local entry_evidence = { attributed = "In context", loaded = "Loaded", deferred = "Deferred", listing_included = "Listing included" }
local status_evidence = {
  connected = "Connected", loading = "Connecting", needs_authentication = "Needs authentication",
  failed = "Failed", unavailable = "Unavailable", disabled = "Disabled",
}

local next_owner = 0

local function compact(text)
  return (text:gsub("%s+", " "))
end

local function token_count(tokens)
  local digits = ("%d"):format(tokens):reverse():gsub("(%d%d%d)", "%1,")
  return (digits:reverse():gsub("^,", ""))
end

---@param view ForgeContextView
---@param summary string
---@param options table[]
---@return ForgePickerSpec
local function picker_spec(view, summary, options)
  return {
    owner = view.owner,
    host = view.host,
    page_list = { {
      id = "context",
      title = "Context",
      subtitle = summary,
      option_list = options,
      column_headers = { "Context", "Tokens", "Share", "Evidence" },
      wrap_column = 4,
      confirm_description = "Open the selected source file",
    } },
    action_list = { {
      id = "context_fold",
      command = "next_field",
      label = "fold",
      show_hint = true,
      desc = "Expand or collapse context evidence",
      callback = function(selection)
        local row = selection.option and selection.option.value
        if row and view.current() then view.fold(view, row) end
      end,
    } },
    on_confirm = function(selection)
      local row = selection.option and selection.option.value
      if not row or not row.path or not view.current() then return false end
      view.open_source(row.path)
    end,
  }
end

---@return ForgeContextRow
local function row(id, label)
  return { id = id, label = label, children = {} }
end

---@param target ForgeContextRow
local function add_evidence(target, evidence)
  if not evidence then return end
  target.evidence = target.evidence or {}
  if not vim.tbl_contains(target.evidence, evidence) then target.evidence[#target.evidence + 1] = evidence end
end

---@param target ForgeContextRow
---@return ForgeContextRow
local function append(target, id, label)
  local child = row(target.id .. "/" .. id, label)
  target.children[#target.children + 1] = child
  return child
end

---@param root ForgeContextRow
---@param match fun(candidate: ForgeContextRow): boolean
---@return ForgeContextRow?
local function find(root, match)
  if match(root) then return root end
  for _, child in ipairs(root.children) do
    local result = find(child, match)
    if result then return result end
  end
end

---@param root ForgeContextRow
---@return ForgeContextRow?
local function match_source(root, kind, path, label, unique_label)
  if type(path) == "string" then
    local exact = find(root, function(candidate) return candidate.source_kind == kind and candidate.path == path end)
    if exact then return exact end
  end
  if kind ~= "skill" or not unique_label then return nil end
  local candidate, ambiguous
  find(root, function(current)
    if current.source_kind == kind and current.label == label then
      if candidate then ambiguous = true end
      candidate = current
    end
    return false
  end)
  if not ambiguous and candidate and (not candidate.path or type(path) ~= "string") then return candidate end
end

---@param target ForgeContextRow
local function add_entries(target, entries, included)
  for _, entry in ipairs(entries) do
    local child = append(target, "entry:" .. (#target.children + 1), entry.label)
    child.source_kind = entry.source.kind
    if child.source_kind == "mcp_server" then child.server_name = entry.source.name end
    if child.source_kind == "mcp_tool" then child.tool_name = entry.source.name end
    if type(entry.path) == "string" then child.path = entry.path end
    if type(entry.tokens) == "number" then child.tokens = entry.tokens end
    child.included = included and entry.presence ~= "unknown" and entry.presence ~= "deferred"
    add_evidence(child, entry_evidence[entry.presence])
    add_entries(child, entry.entries, included and entry.presence ~= "deferred")
  end
end

---@param target ForgeContextRow
local function add_category(target, category)
  target.tokens = category.tokens
  target.included = category.kind == "used"
  add_evidence(target, category_evidence[category.kind])
  add_entries(target, category.entries, category.kind == "used" or category.kind == "unknown")
end

---@param target ForgeContextRow
local function add_deferred_servers(target, entries)
  for _, entry in ipairs(entries) do
    local name = entry.source.name
    local server = find(target, function(candidate) return candidate.server_name == name end)
    if not server then
      server = append(target, "server:" .. name, entry.label)
      server.server_name = name
      add_evidence(server, "Deferred")
    end
    add_entries(server, entry.entries, false)
  end
end

---@param parent ForgeContextRow
---@param left ForgeContextRow
---@param right ForgeContextRow
local function derive_total(parent, left, right)
  if parent.tokens == nil and #parent.children == 2
    and left.included and right.included and left.tokens and right.tokens then
    parent.tokens = left.tokens + right.tokens
    parent.included = true
  end
end

---@param target ForgeContextRow
local function merge_server_details(target, detail)
  if not detail then return end
  if detail.loading then add_evidence(target, "Loading tools…") return end
  if type(detail.notice) == "string" then add_evidence(target, compact(detail.notice)) end
  if target.tokens == nil and type(detail.estimated_schema_tokens) == "number" then
    target.estimate = detail.estimated_schema_tokens
    add_evidence(target, "Schema estimate")
  end
  for _, name in ipairs(detail.tools or {}) do
    local tool = find(target, function(candidate) return candidate.tool_name == name end)
    if not tool then
      tool = append(target, "catalog:" .. name, name)
      tool.tool_name = name
      add_evidence(tool, "Available")
    end
  end
end

---@param view ForgeContextView
---@return ForgeContextRow[]
local function context_sections(view)
  local snapshot = assert(view.snapshot)
  local conversation = row("conversation", "Conversation")
  local system = row("system", "System")
  local tools = row("tool_definitions", "Tool definitions")
  local skills = row("skills", "Skills")
  local roots = { conversation, system, tools, skills }
  local system_prompt = append(system, "system_prompt", "Base system prompt")
  local instructions = append(system, "custom_instructions", "Custom instructions")
  local system_tools = append(tools, "system_tools", "System tools")
  local mcp = append(tools, "mcp_tools", "MCP tools")
  local sections = {
    conversation = conversation, system = system, tool_definitions = tools, skills = skills,
    system_prompt = system_prompt, custom_instructions = instructions, system_tools = system_tools, mcp_tools = mcp,
  }
  local breakdown = snapshot.breakdown
  if type(breakdown) == "table" then
    local deferred_servers = {}
    for index, category in ipairs(breakdown.categories) do
      local target = sections[category.section]
      if category.section == "mcp_tools" and category.kind == "deferred" and #category.entries > 0 then
        vim.list_extend(deferred_servers, category.entries)
        goto continue
      elseif category.section == "system" and category.label ~= "System" then
        target = append(system, "category:" .. index, category.label)
      elseif not target then
        target = row("other:" .. index, category.label)
        roots[#roots + 1] = target
      elseif target.tokens ~= nil then
        target = append(target, "category:" .. index, category.label)
      end
      if category.kind == "unknown" and category.tokens == 0
        and (category.section == "skills" or category.label == "Native attribution") and #category.entries > 0 then
        -- Copilot reports individual source counts in these groups without a subtotal.
        add_entries(target, category.entries, true)
      else
        add_category(target, category)
      end
      ::continue::
    end
    add_deferred_servers(mcp, deferred_servers)
  end
  derive_total(system, system_prompt, instructions)
  derive_total(tools, system_tools, mcp)
  local skill_read_count = {}
  for _, read in ipairs(snapshot.reads or {}) do
    if read.kind == "skill" then skill_read_count[read.label] = (skill_read_count[read.label] or 0) + 1 end
  end
  local skill_resource_count = {}
  for _, resource in ipairs(snapshot.resources or {}) do
    if resource.kind == "skill" then
      skill_resource_count[resource.label] = (skill_resource_count[resource.label] or 0) + 1
    end
  end
  for index, read in ipairs(snapshot.reads or {}) do
    local root = read.kind == "skill" and skills or system
    local target = match_source(root, read.kind, read.path, read.label,
      skill_read_count[read.label] == 1 and (skill_resource_count[read.label] or 0) <= 1)
    if not target then
      local parent = root == system and instructions.tokens ~= nil and instructions or root
      target = append(parent, "read:" .. index, read.label)
      target.source_kind = read.kind
    end
    target.path = read.path
    local evidence = read.kind == "instruction" and "Observed load"
      or target.tokens ~= nil and "Body read" or "Observed read"
    add_evidence(target, evidence)
    add_evidence(target, ("Exchange %d · Turn %s"):format(read.exchange_ordinal, read.turn_id))
  end
  for index, resource in ipairs(snapshot.resources or {}) do
    if resource.kind == "mcp_server" then
      local server = find(tools, function(candidate) return candidate.server_name == resource.label end)
        or append(mcp, "server:" .. resource.label, resource.label)
      server.server_name = resource.label
      if not server.path and type(resource.path) == "string" then server.path = resource.path end
      server.can_list_tools = type(snapshot.catalog) == "table" and resource.can_list_tools
        and not find(server, function(candidate) return candidate.tool_name ~= nil end)
      add_evidence(server, status_evidence[resource.status] or (resource.presence == "selected" and "Selected" or "Available"))
      merge_server_details(server, view.server_details[resource.label])
    elseif resource.kind == "skill" then
      local skill = match_source(skills, "skill", resource.path, resource.label,
        skill_resource_count[resource.label] == 1 and (skill_read_count[resource.label] or 0) <= 1)
        or append(skills, "resource:" .. index, resource.label)
      skill.source_kind = "skill"
      if not skill.path and type(resource.path) == "string" then skill.path = resource.path end
      add_evidence(skill, resource.presence == "selected" and "Selected" or "Available")
    end
  end
  for _, root in ipairs({ conversation, system, tools, skills, system_prompt, instructions, system_tools, mcp }) do
    if root.tokens == nil then add_evidence(root, "Not reported") end
  end
  for _, root in ipairs({ system, tools }) do
    root.children = vim.tbl_filter(function(child)
      return child.tokens ~= nil or child.source_kind ~= nil or #child.children > 0
    end, root.children)
  end
  return roots
end

---@param tokens integer?
---@param used integer?
---@param included boolean?
---@return string?
local function token_share(tokens, used, included)
  if not included or tokens == nil or not used or used == 0 then return nil end
  return ("%.1f%%"):format(100 * tokens / used)
end

---@param rows table[]
---@param node ForgeContextRow
---@param view ForgeContextView
local function append_visible(rows, node, view, depth, used)
  local expanded = view.expanded[node.id]
  local foldable = #node.children > 0 or node.can_list_tools
  local marker = foldable and (expanded and "▾ " or "▸ ") or "  "
  rows[#rows + 1] = {
    id = node.id,
    label = node.label,
    value = node,
    columns = {
      string.rep("  ", depth) .. marker .. compact(node.label),
      node.tokens ~= nil and token_count(node.tokens) or node.estimate and ("~" .. token_count(node.estimate)) or "",
      token_share(node.tokens, used, node.included) or "",
      table.concat(node.evidence or {}, " · "),
    },
  }
  if expanded then
    for _, child in ipairs(node.children) do append_visible(rows, child, view, depth + 1, used) end
  end
end

---Build the shared picker's read-only rows and fold actions from snapshot evidence.
---@param view ForgeContextView
---@return ForgePickerSpec
local function render_snapshot(view)
  local snapshot = assert(view.snapshot)
  local breakdown = type(snapshot.breakdown) == "table" and snapshot.breakdown or nil
  local usage = breakdown and breakdown.usage or type(snapshot.last_usage) == "table" and snapshot.last_usage
  local summary = view.provider_name
  if usage and usage.size > 0 then
    summary = summary .. (" · %s / %s tokens · %.1f%% full"):format(
      token_count(usage.used), token_count(usage.size), 100 * usage.used / usage.size)
  end
  local status = breakdown and ("Provider report · " .. os.date("%H:%M", math.floor(snapshot.inspected_at_ms / 1000)))
    or usage and "Last reported usage" or "No usage reported yet"
  local options = { { id = "report", label = status } }
  for index, notice in ipairs(snapshot.notices or {}) do
    options[#options + 1] = { id = "notice:" .. index, label = compact(notice), wrap_label = true }
  end
  for _, section in ipairs(context_sections(view)) do
    append_visible(options, section, view, 0, breakdown and breakdown.usage.used)
  end
  return picker_spec(view, summary, options)
end

---Read one expanded server's catalog without replacing its measured contribution.
---@param view ForgeContextView
---@param name string
local function load_server_details(view, name)
  local snapshot = assert(view.snapshot)
  local catalog = snapshot.catalog
  if type(catalog) ~= "table" or view.server_details[name] then
    picker.update(render_snapshot(view))
    return
  end
  local pending = { loading = true }
  view.server_details[name] = pending
  picker.update(render_snapshot(view))
  client.request({
    method = snapshot_method,
    session_id = view.session_id,
    params = { kind = "mcp_server", target = catalog, name = name },
  }, function(reply, failure)
    if not view.current() or view.server_details[name] ~= pending then return end
    if failure then
      view.server_details[name] = { notice = failure }
    elseif type(reply) == "table" and reply.name == name then
      view.server_details[name] = reply
    else
      return
    end
    picker.update(render_snapshot(view))
  end)
end

---Toggle an evidence group and inspect a live server on its first expansion.
---@param view ForgeContextView
---@param row ForgeContextRow
local function toggle_group(view, row)
  if #row.children == 0 and not row.can_list_tools then return end
  view.expanded[row.id] = not view.expanded[row.id]
  if row.can_list_tools and view.expanded[row.id] and row.server_name then
    load_server_details(view, row.server_name)
  else
    picker.update(render_snapshot(view))
  end
end

---Open the context snapshot for the composer that received the command.
---@param state ForgeHarnessPresentationState
---@param host table
function M.open(state, host)
  local target = state.session
  if not target then return end
  local session_id, provider, epoch = target.id, target.provider, state.runtime_epoch
  local generation = client.host_get_generation()
  next_owner = next_owner + 1
  local owner = "harness-context:" .. next_owner
  local function matches_session()
    return session.selected_harness() == state and state.session ~= nil and state.session.id == session_id
      and state.session.provider == provider and state.runtime_epoch == epoch
      and client.host_get_generation() == generation
  end
  ---@type ForgeContextView
  local view = {
    session_id = session_id,
    owner = owner,
    host = host,
    provider_name = target.provider_label or provider_label[provider] or provider or "Provider",
    expanded = {},
    fold = toggle_group,
    server_details = {},
    current = function() return matches_session() and picker.is_open(owner) end,
    open_source = function(path)
      vim.schedule(function()
        if matches_session() then source_actions.open_file(target.workspace, { path = path }) end
      end)
    end,
  }
  picker.open(picker_spec(view, view.provider_name, { { label = "Collecting context…" } }))
  client.request({ session_id = session_id, method = snapshot_method, params = { kind = "snapshot" } }, function(reply, failure)
    if not view.current() then return end
    if failure then
      picker.update(picker_spec(view, view.provider_name, {
        { label = "Context unavailable", columns = { "Context unavailable", "", "", compact(failure) } },
      }))
    elseif type(reply) == "table" and reply.session_id == session_id then
      view.snapshot = reply
      picker.update(render_snapshot(view))
    end
  end)
end

return M
