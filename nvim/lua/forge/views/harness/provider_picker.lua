local control_keys = require("forge.shared.command_specs").controls
local rpc = require("forge.rpc")
local notifications = require("forge.infra.notifications")
local picker = require("forge.views.picker")
local provider_catalog = require("forge.views.harness.provider_catalog")

local M = {}
local owner = "harness-provider-catalog"
local mcp_generation = 0
local skills_generation = 0
local instructions_generation = 0

---@class ForgeInstructionSource
---@field id string
---@field path string
---@field file_name string
---@field scope "user"|"workspace"
---@field apply_to string[]
---@field excluded boolean

---@class ForgeInstructionPickerOptions
---@field host? {window_list: integer[], control_win: integer, transcript_win: integer?}
---@field session_id string
---@field is_current fun(): boolean
---@field open_source fun(path: string)

---@alias ForgeResourceScope "global"|"workspace"

---@param scope ForgeResourceScope?
---@return string
local function source_label(scope)
  return ({ global = "Global", workspace = "Workspace" })[scope] or "Provider"
end

---@param path string?
---@return string[]
local function source_details(path)
  return type(path) == "string" and path ~= "" and { "└ Source: " .. path } or {}
end

---@param value integer?
---@param estimated boolean?
---@return string
local function token_label(value, estimated)
  if value == nil then return "—" end
  local label
  if value >= 1000 then
    label = string.format("%.1fk", value / 1000):gsub("%.0k$", "k")
  else
    label = tostring(value)
  end
  return (estimated and "~" or "") .. label .. " tokens"
end

---@param definition table
---@return string?
local function mcp_error(definition)
  if not definition.enabled then return end
  local label
  if definition.status == "needs_authentication" then
    label = "authentication required"
  elseif definition.status == "failed" then
    label = "failed"
  else
    return
  end
  if definition.status_detail and definition.status_detail ~= "" then
    return label .. ": " .. definition.status_detail
  end
  return label
end

---Offer explicit future defaults without changing the observed live selection.
local function resource_actions(options, kind, toggle, details, on_saved)
  if not options.future_defaults then return { toggle, details } end
  local action_list = { details }
  for _, enabled in ipairs({ true, false }) do
    local verb = enabled and "Enable" or "Disable"
    action_list[#action_list + 1] = {
      id = enabled and "enable-future-default" or "disable-future-default",
      key = enabled and "e" or "d",
      desc = verb .. " for future sessions",
      callback = function(context)
        local resource = context.option and context.option.value
        if not resource or (options.is_current and not options.is_current()) then return end
        if not resource.resource_id or (resource.scope ~= "global" and resource.scope ~= "workspace") then
          notifications.error("This resource has no editable global or workspace default", "Harness resources")
          return
        end
        local provider = options.state.session.provider
        provider_catalog.set_resource_default(kind, provider, options.workspace, resource, enabled, function(_, failure)
          if failure then notifications.error(failure, "Harness resources") return end
          on_saved(verb .. "d " .. resource.name .. " for future sessions")
        end)
      end,
    }
  end
  return action_list
end

---Show discovered sources and edit saved exclusions without changing the open binding.
---@param options ForgeInstructionPickerOptions
function M.open_instructions(options)
  instructions_generation = instructions_generation + 1
  local owner = owner .. "-instructions-" .. instructions_generation
  ---@type ForgeInstructionSource[]
  local sources = {}
  local pending, saved, available = true, false, true
  local host_win = options.host and (options.host.transcript_win or options.host.window_list[1])
    or vim.api.nvim_get_current_win()
  local preview_win, preview_path
  local preview_height = 1
  local preview_revision = 0

  local function is_current()
    return picker.is_open(owner) and options.is_current()
  end

  local function hide_preview()
    if preview_win and vim.api.nvim_win_is_valid(preview_win) then vim.api.nvim_win_close(preview_win, true) end
    preview_win = nil
  end

  local function preview_config()
    return {
      relative = "win", win = host_win, row = 0, col = 0,
      width = vim.api.nvim_win_get_width(host_win),
      height = math.min(preview_height, vim.api.nvim_win_get_height(host_win)),
      style = "minimal", focusable = false, mouse = false, zindex = 60,
    }
  end

  ---@param context ForgePickerSelectionContext
  local function preview(context)
    if not is_current() or not vim.api.nvim_win_is_valid(host_win) then return end
    preview_height = context.preview_height
    local path = context.option and context.option.value.path
    if path == preview_path then
      if preview_win and vim.api.nvim_win_is_valid(preview_win) then
        vim.api.nvim_win_set_config(preview_win, preview_config())
      end
      return
    end
    preview_path = path
    preview_revision = preview_revision + 1
    local revision = preview_revision
    hide_preview()
    if not path then return end
    local source = require("forge.lsp.source")
    source.read(path, function(contents, failure)
      if not is_current() or revision ~= preview_revision or not vim.api.nvim_win_is_valid(host_win) then return end
      local buffer = vim.api.nvim_create_buf(false, true)
      vim.bo[buffer].bufhidden = "wipe"
      local lines = contents and source.rows(contents) or { "Cannot preview instruction: " .. (failure or path) }
      vim.api.nvim_buf_set_lines(buffer, 0, -1, false, lines)
      vim.bo[buffer].modifiable = false
      preview_win = vim.api.nvim_open_win(buffer, false, preview_config())
      vim.wo[preview_win].wrap = true
      vim.wo[preview_win].linebreak = true
    end)
  end

  local refresh
  local function spec()
    local option_list = {}
    for _, section in ipairs({ "User", "Workspace" }) do
      for _, source in ipairs(sources) do
        if (source.scope == "user") == (section == "User") then
          local file = (source.excluded and "○  " or "●  ") .. source.file_name
          option_list[#option_list + 1] = {
            id = source.id,
            section = section,
            label = file,
            columns = { file, #source.apply_to == 0 and "Always" or table.concat(source.apply_to, ", ") },
            value = source,
          }
        end
      end
    end
    return {
      owner = owner,
      host = options.host,
      page_list = { {
        id = "provider-instructions",
        title = "Instructions",
        subtitle = saved and "Changes apply when Copilot opens or resumes" or nil,
        column_headers = { "File", "Applies to" },
        flexible_column = 2,
        wrap_column = 2,
        option_list = option_list,
        empty_text = pending and "Loading instructions..." or (available and "Copilot reported no instruction sources."
          or "Instruction discovery is unavailable."),
      } },
      action_list = #sources > 0 and { {
        id = "toggle-instruction",
        command = "toggle_field",
        label = "toggle",
        desc = "Toggle the saved instruction exclusion",
        show_hint = true,
        callback = function(context)
          local source = context.option and context.option.value
          if not source or pending or not is_current() then return end
          pending = true
          rpc.active.provider_instructions_set(options.session_id, { id = source.id, excluded = not source.excluded }, function(result, failure)
            if not is_current() then return end
            pending = false
            if failure then
              notifications.error(failure, "Harness instructions")
              return
            end
            sources, saved = result, true
            refresh()
          end)
        end,
      } } or {},
      on_change = preview,
      on_close = hide_preview,
      on_confirm = function(result)
        local source = result.option and result.option.value
        if not source or not is_current() then return false end
        vim.schedule(function()
          if options.is_current() then options.open_source(source.path) end
        end)
      end,
    }
  end
  refresh = function() picker.update(spec()) end
  picker.open(spec())
  rpc.active.provider_instructions_list(options.session_id, {}, function(result, failure)
    if not is_current() then return end
    pending = false
    if failure then
      picker.close()
      notifications.error(failure, "Harness instructions")
      return
    end
    available = type(result) == "table"
    sources = available and result or {}
    refresh()
  end)
end

---@param options table
function M.open_skills(options)
  skills_generation = skills_generation + 1
  local owner = owner .. "-skills-" .. skills_generation
  local title = options.load and "Select Skill" or "Manage Skills"
  local load = options.load or function(completed) provider_catalog.skills(true, completed, options.state) end
  picker.open({ owner = owner, host = options.host, page_list = { {
    id = "provider-skills", title = title, option_list = {}, empty_text = "Loading skills...",
  } }, on_confirm = function() return false end })
  load(function(skill_list, request_error)
    if not picker.is_open(owner) or (options.is_current and not options.is_current()) then return end
    if request_error then
      picker.close()
      notifications.error(request_error, "Harness skills")
      return
    end
    local pending_by_id = {}
    local available = type(skill_list) == "table"
    local current_skill_list = available and vim.deepcopy(skill_list) or {}
    local expanded_by_id = {}
    local default_notice
    local function spec()
      local option_list = {}
      for _, skill in ipairs(current_skill_list) do
        if skill.user_invocable ~= false then
          option_list[#option_list + 1] = {
            id = skill.resource_id or skill.name,
            value = skill,
            label = (skill.enabled and "✓ " or "× ") .. skill.name,
            detail = skill.description,
            columns = { (skill.enabled and "✓ " or "× ") .. skill.name, source_label(skill.scope), skill.description or "" },
            child_line_list = expanded_by_id[skill.resource_id or skill.name] and source_details(skill.path) or nil,
          }
        end
      end
      return {
        owner = owner,
        host = options.host,
        page_list = {
          {
            id = "provider-skills",
            title = title,
            subtitle = next(pending_by_id) and "Changes pending" or default_notice,
            column_headers = { "Skill", "Source", "Description" },
            option_list = option_list,
            empty_text = available and "The provider advertised no user-invocable skills."
              or "Skill discovery is unavailable.",
          },
        },
        action_list = #option_list > 0 and not options.load and resource_actions(options, "skill", {
            id = "toggle-skill",
            key = control_keys.enable,
            desc = "Enable or disable provider skill",
            callback = function(context)
              local skill = context.option and context.option.value
              if not skill or (options.is_current and not options.is_current()) then return end
              local id = skill.resource_id or skill.name
              local change = {}
              pending_by_id[id] = change
              skill.enabled = not skill.enabled
              picker.update(spec())
              provider_catalog.set_skill_enabled(skill.name, skill.enabled, function(_, toggle_error)
                if pending_by_id[id] ~= change then return end
                pending_by_id[id] = nil
                if toggle_error then
                  skill.enabled = not skill.enabled
                  notifications.error(toggle_error, "Harness skills")
                end
                if not picker.is_open(owner) or (options.is_current and not options.is_current()) then return end
                if next(pending_by_id) then picker.update(spec()) return end
                provider_catalog.skills(true, function(refreshed, refresh_error)
                  if not picker.is_open(owner) or (options.is_current and not options.is_current()) then return end
                  if refresh_error then
                    notifications.error(refresh_error, "Harness skills")
                    picker.update(spec())
                    return
                  end
                  if next(pending_by_id) then return end
                  available = type(refreshed) == "table"
                  current_skill_list = available and vim.deepcopy(refreshed) or {}
                  if picker.is_open(owner) then picker.update(spec()) end
                end, options.state)
              end, skill.resource_id, skill.scope, options.state)
            end,
          }, {
            id = "toggle-source",
            key = control_keys.toggle_source,
            desc = "Fold skill source path",
            callback = function(context)
              local skill = context.option and context.option.value
              if not skill then return end
              local id = skill.resource_id or skill.name
              expanded_by_id[id] = not expanded_by_id[id]
              picker.update(spec())
            end,
          }, function(message)
            if not picker.is_open(owner) or (options.is_current and not options.is_current()) then return end
            default_notice = message
            picker.update(spec())
          end) or {},
        on_confirm = function(result)
          if options.is_current and not options.is_current() then return false end
          local skill = result.option and result.option.value
          if not skill then return false end
          if not skill.enabled then
            notifications.warn("Enable $" .. skill.name .. " before invoking it", "Harness skills")
            return false
          end
          options.on_insert("$" .. skill.name .. " ")
        end,
      }
    end
    picker.update(spec())
  end)
end

---@param options table
function M.open_mcp(options)
  mcp_generation = mcp_generation + 1
  local generation = mcp_generation
  local owner = owner .. "-mcp-" .. generation
  local function current()
    return generation == mcp_generation and picker.is_open(owner)
      and (not options.is_current or options.is_current())
  end

  local servers = {}
  local pending_by_id = {}
  local desired_by_id = {}
  local loading = true
  local failure
  local poll
  local refresh
  local render

  local function toggle(context)
    local server = context.option and context.option.value
    if not server or not current() then return end
    local id = server.resource_id or server.name
    if options.future_defaults and (not server.resource_id or (server.scope ~= "global" and server.scope ~= "workspace")) then
      notifications.error("This server has no editable global or workspace default", "Harness MCP")
      return
    end
    local enabled = not server.enabled
    desired_by_id[id] = enabled
    local change = {}
    pending_by_id[id] = change
    if options.on_mutation_start then options.on_mutation_start(server, enabled) end
    render()
    local function complete(result, toggle_error)
      if pending_by_id[id] ~= change then return end
      pending_by_id[id] = nil
      if toggle_error then
        desired_by_id[id] = nil
        if options.on_mutation_error then options.on_mutation_error(toggle_error) end
        notifications.error(toggle_error, "Harness MCP")
      elseif options.on_mutation then
        options.on_mutation(result or {})
      end
      if not current() then return end
      if next(pending_by_id) then render() else refresh() end
    end
    if options.future_defaults then
      provider_catalog.set_resource_default("mcp", options.state.session.provider, options.workspace, server, enabled, complete)
    else
      provider_catalog.set_mcp_enabled(server.name, enabled, complete, server.resource_id, server.scope, options.state)
    end
  end

  local function stop_poll()
    if poll and not poll:is_closing() then poll:stop() poll:close() end
  end

  render = function()
    local headers = { "Server", "Source", "Transport", "Tokens" }
    local rows = {}
    for _, server in ipairs(servers) do
      -- Keep the status dot on the last confirmed state while a second toggle
      -- acts on the user's most recent choice.
      local id = server.resource_id or server.name
      local desired = desired_by_id[id]
      local label = (server.enabled and "● " or "○ ") .. server.name
      local problem = mcp_error(server)
      if problem then headers[5] = "Status" end
      local transport = server.transport or "unknown"
      local tokens = token_label(server.token_count, server.token_estimated)
      rows[#rows + 1] = {
        id = id,
        value = desired == nil and server or vim.tbl_extend("force", server, { enabled = desired }),
        label = label,
        detail = table.concat({ transport, tokens, problem }, "  "),
        columns = { label, source_label(server.scope), transport, tokens, problem },
      }
    end
    local spec = {
      owner = owner,
      host = options.host,
      page_list = { {
        id = "provider-mcp",
        title = "Manage MCP Servers",
        subtitle = next(pending_by_id) and "Changes pending" or (options.future_defaults and "Applies on next open" or nil),
        column_headers = headers,
        option_list = rows,
        empty_text = loading and "Loading MCP servers..." or failure or "The provider advertised no MCP servers.",
      } },
      action_list = vim.iter(servers):any(function(server)
        return not options.future_defaults or server.resource_id ~= nil
          and (server.scope == "global" or server.scope == "workspace")
      end) and { { id = "toggle-mcp", key = control_keys.enable, desc = "Enable or disable MCP server", callback = toggle } } or {},
      on_confirm = function() return false end,
      on_close = stop_poll,
    }
    if loading then picker.open(spec) else picker.update(spec) end
  end

  local request_revision = 0
  local refreshing = false
  refresh = function()
    request_revision = request_revision + 1
    local revision = request_revision
    refreshing = true
    local function receive(rows, request_error)
      if revision ~= request_revision or not current() then return end
      refreshing = false
      if next(pending_by_id) then return end
      loading = false
      failure = request_error
      if failure then
        notifications.error(failure, "Harness MCP")
      elseif type(rows) ~= "table" then
        failure = "MCP server discovery is unavailable."
        servers = {}
      else
        servers = rows
        desired_by_id = {}
      end
      render()
      if failure or options.future_defaults or poll then return end
      poll = assert(vim.uv.new_timer())
      local interval = 2176
      poll:start(interval, interval, vim.schedule_wrap(function()
        if not current() then stop_poll() return end
        if not refreshing and not next(pending_by_id) then refresh() end
      end))
    end
    if options.future_defaults then
      provider_catalog.mcp_defaults(options.state.session.provider, options.workspace, receive)
    else
      provider_catalog.mcp(true, receive, options.state)
    end
  end
  render()
  refresh()
end

return M
