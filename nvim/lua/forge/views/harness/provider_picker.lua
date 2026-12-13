local notifications = require("forge.infra.notifications")
local client = require("forge.client")
local picker = require("forge.views.picker")
local provider_catalog = require("forge.views.harness.provider_catalog")
local spinner = require("forge.render.spinner")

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
---@return boolean
local function mcp_status_spins(definition)
  return definition.status == "loading" or (definition.enabled == true and definition.status == "unavailable")
end

---@param definition table
---@param loading_name string?
---@param animation_elapsed_ms integer
---@return string
local function mcp_icon(definition, loading_name, animation_elapsed_ms)
  if definition.name == loading_name or mcp_status_spins(definition) then
    return spinner.circle_frame_at(animation_elapsed_ms)
  end
  if not definition.enabled or definition.status == "disabled" then return "○" end
  if definition.status == "connected" then return "✓" end
  if definition.status == "needs_authentication" then return "!" end
  if definition.status == "failed" then return "×" end
  return "○"
end

---@param definition table
---@return string
local function mcp_status_label(definition)
  local label_by_status = {
    disabled = "disabled",
    loading = "starting",
    connected = "connected",
    needs_authentication = "authentication required",
    failed = "failed",
    unavailable = "status unavailable",
  }
  local label = label_by_status[definition.status] or definition.status or "status unavailable"
  if definition.status_detail and definition.status_detail ~= "" then
    label = label .. ": " .. definition.status_detail
  end
  return label
end

---@param definition table
---@param pending boolean
---@return string[]
local function mcp_detail_lines(definition, pending)
  local result = source_details(definition.source_path)
  if type(definition.status_detail) == "string" and definition.status_detail ~= "" then
    result[#result + 1] = "└ Status: " .. mcp_status_label(definition)
  end
  local tool_name_list = vim.tbl_map(function(tool) return tool.name end, definition.tools or {})
  if pending then
    result[#result + 1] = "└ Loading tools..."
  elseif #tool_name_list > 0 then
    result[#result + 1] = "└ Tools: " .. table.concat(tool_name_list, ", ")
  elseif definition.tool_error then
    result[#result + 1] = "└ Tools unavailable: " .. definition.tool_error
  else
    result[#result + 1] = "└ Tools: none advertised"
  end
  return result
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
        provider_catalog.set_resource_default(kind, options.workspace, resource, enabled, function(_, failure)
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
  local pending, saved = true, false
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
        empty_text = pending and "Loading instructions..." or "Copilot reported no instruction sources.",
      } },
      action_list = { {
        id = "toggle-instruction",
        command = "toggle_field",
        label = "toggle",
        desc = "Toggle the saved instruction exclusion",
        show_hint = true,
        callback = function(context)
          local source = context.option and context.option.value
          if not source or pending or not is_current() then return end
          pending = true
          client.request({
            session_id = options.session_id,
            method = "session.active.provider.instructions.set",
            params = { id = source.id, excluded = not source.excluded },
          }, function(result, failure)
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
      } },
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
  client.request({
    session_id = options.session_id,
    method = "session.active.provider.instructions.list",
    params = {},
  }, function(result, failure)
    if not is_current() then return end
    pending = false
    if failure then
      picker.close()
      notifications.error(failure, "Harness instructions")
      return
    end
    sources = result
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
    local current_skill_list = skill_list or {}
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
            empty_text = "The provider advertised no user-invocable skills.",
          },
        },
        action_list = not options.load and resource_actions(options, "skill", {
            id = "toggle-skill",
            key = "<Space>",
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
                  current_skill_list = refreshed or {}
                  if picker.is_open(owner) then picker.update(spec()) end
                end, options.state)
              end, skill.resource_id, skill.scope, options.state)
            end,
          }, {
            id = "toggle-source",
            key = "<Tab>",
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
          end),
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
  local pending_spec = {
    owner = owner,
    host = options.host,
    page_list = { {
      id = "provider-mcp",
      title = "Manage MCP Servers",
      column_headers = { "Server", "Source", "Transport", "Tokens", "Status" },
      option_list = {},
      empty_text = "Loading MCP servers...",
    } },
    on_confirm = function() return false end,
  }
  picker.open(pending_spec)
  provider_catalog.mcp(true, function(mcp_list, request_error)
    if generation ~= mcp_generation or not picker.is_open(owner) then return end
    if options.is_current and not options.is_current() then return end
    if request_error then
      pending_spec.page_list[1].empty_text = "MCP status unavailable: " .. request_error
      picker.update(pending_spec)
      notifications.error(request_error, "Harness MCP")
      return
    end
    local current_mcp_list = mcp_list or {}
    local expanded_by_id = {}
    local details_by_id = {}
    local loading_name = nil
    local animation_elapsed_ms = 0
    local release_animation
    local pending_by_id = {}
    local closed = false
    local refreshing = false
    -- Keep catalog polling independent of whether any visible row is spinning.
    local poll = assert(vim.uv.new_timer())
    local poll_interval = 2176
    local default_notice
    local build_spec
    local start_animation

    local function load_details(definition)
      local id = definition.resource_id or definition.name
      if definition.status ~= "connected" or not expanded_by_id[id] or details_by_id[id] then return end
      local detail = { pending = true }
      details_by_id[id] = detail
      provider_catalog.mcp_details(definition.name, function(rows, failure)
        if details_by_id[id] ~= detail or closed or not picker.is_open(owner)
          or (options.is_current and not options.is_current()) then return end
        detail.pending = false
        for _, row in ipairs(rows or {}) do
          if (row.resource_id or row.name) == id then
            detail.tools, detail.tool_error = row.tools, row.tool_error
            detail.token_count, detail.token_estimated = row.token_count, row.token_estimated
            break
          end
        end
        detail.tool_error = failure or detail.tool_error
        picker.update(build_spec())
      end, options.state)
    end

    local function stop_animation()
      if release_animation then release_animation() release_animation = nil end
      loading_name = nil
      animation_elapsed_ms = 0
    end

    local function refresh()
      if closed or refreshing or next(pending_by_id) or not picker.is_open(owner) then return end
      refreshing = true
      provider_catalog.mcp(true, function(refreshed, refresh_error)
        refreshing = false
        if closed or not picker.is_open(owner) or (options.is_current and not options.is_current()) then return end
        if next(pending_by_id) then return end
        if refresh_error then
          notifications.error(refresh_error, "Harness MCP")
          if picker.is_open(owner) then picker.update(build_spec()) end
          return
        end
        stop_animation()
        current_mcp_list = refreshed or {}
        local connected = {}
        for _, row in ipairs(current_mcp_list) do
          if row.status == "connected" then connected[row.resource_id or row.name] = true end
        end
        for id in pairs(details_by_id) do
          if not connected[id] then details_by_id[id] = nil end
        end
        for _, row in ipairs(current_mcp_list) do load_details(row) end
        start_animation(nil)
        if picker.is_open(owner) then picker.update(build_spec()) end
      end, options.state)
    end

    start_animation = function(name)
      if name then loading_name = name end
      if release_animation or not (loading_name or vim.iter(current_mcp_list):any(mcp_status_spins)) then return end
      animation_elapsed_ms = 0
      local started = vim.uv.now()
      release_animation = require("forge.infra.render_loop").every(spinner.circle_frame_interval_ms, function(now)
        if closed or not picker.is_open(owner) or (options.is_current and not options.is_current()) then
          stop_animation()
          return
        end
        local elapsed = now - started
        if spinner.circle_frame_at(elapsed) == spinner.circle_frame_at(animation_elapsed_ms) then return end
        animation_elapsed_ms = elapsed
        picker.update(build_spec())
      end, started)
    end

    build_spec = function()
      local option_list = {}
      for _, definition in ipairs(current_mcp_list) do
        local id = definition.resource_id or definition.name
        local details = details_by_id[id]
        local tokens = token_label(
          details and details.token_count or definition.token_count,
          details and details.token_estimated or definition.token_estimated
        )
        option_list[#option_list + 1] = {
          id = definition.resource_id or definition.name,
          value = definition,
          label = mcp_icon(definition, loading_name, animation_elapsed_ms) .. " " .. definition.name,
          detail = table.concat({
            definition.transport or "unknown",
            tokens,
            pending_by_id[definition.resource_id or definition.name] and "pending" or mcp_status_label(definition),
          }, "  "),
          columns = {
            mcp_icon(definition, loading_name, animation_elapsed_ms) .. " " .. definition.name,
            source_label(definition.scope),
            definition.transport or "unknown",
            tokens,
            pending_by_id[definition.resource_id or definition.name] and "pending" or mcp_status_label(definition),
          },
          child_line_list = expanded_by_id[id] and mcp_detail_lines(
            vim.tbl_extend("force", definition, details or {}), details and details.pending or false
          ) or nil,
        }
      end
      return {
        owner = owner,
        host = options.host,
        page_list = {
          {
            id = "provider-mcp",
            title = "Manage MCP Servers",
            subtitle = next(pending_by_id) and "Changes pending" or default_notice,
            column_headers = { "Server", "Source", "Transport", "Tokens", "Status" },
            option_list = option_list,
            empty_text = "The provider advertised no MCP servers.",
          },
        },
        action_list = resource_actions(options, "mcp", {
            id = "toggle-mcp",
            key = "<Space>",
            desc = "Enable or disable MCP server",
            callback = function(context)
              local definition = context.option and context.option.value
              if not definition or closed then return end
              if options.is_current and not options.is_current() then return end
              local id = definition.resource_id or definition.name
              details_by_id[id] = nil
              local change = {}
              pending_by_id[id] = change
              local enabled = not definition.enabled
              if options.on_mutation_start then options.on_mutation_start(definition, enabled) end
              definition.enabled, definition.status = enabled, "loading"
              start_animation(definition.name)
              picker.update(build_spec())
              provider_catalog.set_mcp_enabled(definition.name, enabled, function(result, toggle_error)
                if pending_by_id[id] ~= change then return end
                pending_by_id[id] = nil
                if toggle_error then
                  if options.on_mutation_error then options.on_mutation_error(toggle_error) end
                  notifications.error(toggle_error, "Harness MCP")
                elseif options.on_mutation then
                  options.on_mutation(result or {})
                end
                if closed or not picker.is_open(owner) or (options.is_current and not options.is_current()) then return end
                if next(pending_by_id) then picker.update(build_spec()) return end
                refresh()
              end, definition.resource_id, definition.scope, options.state)
            end,
          }, {
            id = "toggle-tools",
            key = "<Tab>",
            desc = "Fold MCP source and tools",
            callback = function(context)
              local definition = context.option and context.option.value
              if not definition then return end
              local id = definition.resource_id or definition.name
              expanded_by_id[id] = not expanded_by_id[id]
              if expanded_by_id[id] then load_details(definition) else details_by_id[id] = nil end
              picker.update(build_spec())
            end,
          }, function(message)
            if not picker.is_open(owner) or (options.is_current and not options.is_current()) then return end
            default_notice = message
            picker.update(build_spec())
          end),
        on_confirm = function() return false end,
        on_close = function()
          closed = true
          stop_animation()
          if not poll:is_closing() then poll:stop() poll:close() end
        end,
      }
    end
    picker.update(build_spec())
    start_animation(nil)
    poll:start(poll_interval, poll_interval, vim.schedule_wrap(function()
      if closed or poll:is_closing() then return end
      if not picker.is_open(owner) or (options.is_current and not options.is_current()) then
        poll:stop()
        poll:close()
        return
      end
      refresh()
    end))
  end, options.state)
end

return M
