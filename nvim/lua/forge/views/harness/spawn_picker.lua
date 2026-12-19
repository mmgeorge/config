local SpawnPicker = {}
local picker = require("forge.views.picker")
local notifications = require("forge.infra.notifications")

---@alias ForgeSpawnAccess "read"|"write"

---@class ForgeSpawnRequest
---@field profile string
---@field access? ForgeSpawnAccess
---@field text string
---@field draft? ForgePromptDraft
---@field selection? ForgePromptModelSelection

---@class ForgeSpawnPickerOptions
---@field host table
---@field profile? string
---@field access? ForgeSpawnAccess
---@field document { profiles: table<string, { enabled: boolean, description: string }>, default_profile?: string }
---@field sources? ForgeAgentSource[]
---@field session? ForgeHarnessPresentationState
---@field on_spawn fun(request: ForgeSpawnRequest, complete?: fun(error?: string)): boolean? Return true while awaiting host acknowledgement.
---@field on_close? fun()

--- Match the host's last enabled definition for names shared by workspace and user sources.
---@param sources? ForgeAgentSource[]
---@param name string
---@return ForgeAgentModelSettings
local function effective_settings(sources, name)
  if not sources then return {} end
  for index = #sources, 1, -1 do
    local source = sources[index]
    if source.enabled and source.name == name then
      local settings = {}
      for key, value in pairs(source.effective) do
        if type(value) == "string" then settings[key] = value end
      end
      return settings
    end
  end
  return {}
end

--- Select a native agent and access mode before composing a new child's assignment.
---@param options ForgeSpawnPickerOptions
---@return boolean
function SpawnPicker.open(options)
  local profile = options.profile
  local function show(spec)
    spec.owner, spec.host, spec.on_close = "spawn", options.host, options.on_close
    if picker.is_open("spawn") then picker.update(spec) else picker.open(spec) end
  end
  ---@param access? ForgeSpawnAccess
  local function task(access)
    local selected_profile = assert(profile)
    local settings = effective_settings(options.sources, selected_profile)
    local session = options.session and options.session.session
    local parent = not settings.model and session or nil
    local target = session and {
      kind = "profile",
      profile = selected_profile,
      provider = session.provider,
      workspace = session and session.workspace or vim.fn.getcwd(),
      session = options.session,
      selection = {
        model = settings.model or parent and (parent.resolved_model or parent.model) or "default",
        effort = settings.effort or parent and parent.effort or "default",
        service_tier = settings.service_tier or parent and parent.service_tier or "default",
        context_window = settings.context_window or parent and parent.context_window,
      },
    }
    local sending = false
    show({
      initial_input_kind = "other",
      page_list = { {
        id = "spawn-task", title = "Assignment for " .. selected_profile,
        column_headers = { "Assignment", "Details" }, allow_input = true, input_height = 5, prompt_target = target,
        option_list = { { id = "task", label = "Assignment", input_kind = "other",
          detail = "Use this agent’s effective settings for the assignment." } },
      } },
      on_confirm = function(result)
        if sending or result.text == nil then return false end
        local draft = result.draft
        if not draft or not target then
          options.on_spawn({ profile = selected_profile, access = access, text = result.text })
          return
        end
        sending = true
        local editor = require("forge.shared.prompt").get(target.window and vim.api.nvim_win_get_buf(target.window))
        local pending = options.on_spawn({ profile = selected_profile, access = access, text = draft.text, draft = draft,
          selection = target.selection_changed and target.selection or nil }, function(failure)
          sending = false
          if not failure and editor and require("forge.shared.prompt").current(editor) and picker.is_open("spawn") then
            picker.close(false, "user")
          end
        end)
        if pending then return false end
        sending = false
      end,
    })
  end
  local function select_access()
    if options.access then task(options.access) return end
    show({
      page_list = { {
        id = "spawn-access", title = "Subagent access", column_headers = { "Access", "Details" },
        option_list = {
          { id = "inherit", label = "Agent default", detail = "Use the selected agent's access setting." },
          { id = "read", label = "Read", detail = "Run this subagent with write access off.", value = "read" },
          { id = "write", label = "Write", detail = "Require write access from the session and agent.", value = "write" },
        },
      } },
      on_confirm = function(result) task(result.option.value) return false end,
    })
  end
  if profile then
    local selected = options.document.profiles[profile]
    if not selected or not selected.enabled then
      notifications.warn("Unknown or disabled subagent " .. profile, "Harness agent")
      return false
    end
    select_access()
    return true
  end
  local entries = {}
  for name, entry in pairs(options.document.profiles) do
    if entry.enabled then entries[#entries + 1] = { id = name, label = name, value = name, detail = entry.description } end
  end
  table.sort(entries, function(left, right) return left.label < right.label end)
  local selected_index = 1
  for index, entry in ipairs(entries) do
    if entry.value == options.document.default_profile then selected_index = index end
  end
  show({
    page_list = { { id = "spawn-profile", title = "Spawn Agent", column_headers = { "Agent", "Purpose" },
      option_list = entries, selected_index = selected_index, empty_text = "No enabled native agents." } },
    on_confirm = function(result)
      if not result.option then return false end
      profile = result.option.value
      select_access()
      return false
    end,
  })
  return true
end

return SpawnPicker
