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
---@field document { profiles: table<string, { enabled: boolean, description: string, provider: string?, model: string?, reasoning_effort: string?, service_tier: string?, context_window: string? }>, default_profile: string }
---@field session? ForgeHarnessPresentationState
---@field on_spawn fun(request: ForgeSpawnRequest, complete?: fun(error?: string)): boolean? Return true while awaiting host acknowledgement.
---@field on_close? fun()

--- Select a profile and access mode before composing a fresh child's assignment.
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
    local entry = options.document.profiles[selected_profile]
    local session = options.session and options.session.session
    local provider = entry.provider
    if session and (not provider or provider == "inherit") then provider = session.provider end
    local parent = session and provider == session.provider and session or nil
    local model = entry.model
    if not model or model == "inherit" then model = parent and (parent.resolved_model or parent.model) or "default" end
    local inherits_model = parent and (model == parent.model or model == parent.resolved_model)
    local effort = entry.reasoning_effort
    if not effort or effort == "inherit" then effort = inherits_model and parent.effort or "default" end
    local speed = entry.service_tier
    if not speed or speed == "inherit" then speed = inherits_model and parent.service_tier or "default" end
    local target = session and {
      kind = "profile",
      profile = selected_profile,
      provider = provider,
      workspace = session and session.workspace or vim.fn.getcwd(),
      session = options.session,
      selection = {
        model = model, effort = effort, service_tier = speed, context_window = entry.context_window,
      },
    }
    local sending = false
    show({
      initial_input_kind = "other",
      page_list = { {
        id = "spawn-task", title = "Assignment for " .. selected_profile,
        column_headers = { "Assignment", "Details" }, allow_input = true, input_height = 5, prompt_target = target,
        option_list = { { id = "task", label = "Assignment", input_kind = "other",
          detail = "Fresh conversation using this profile's configured provider and model." } },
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
          { id = "inherit", label = "Profile default", detail = "Use the selected profile's access setting." },
          { id = "read", label = "Read", detail = "Run this subagent with write access off.", value = "read" },
          { id = "write", label = "Write", detail = "Require write access from the session and profile.", value = "write" },
        },
      } },
      on_confirm = function(result) task(result.option.value) return false end,
    })
  end
  if profile then
    local selected = options.document.profiles[profile]
    if not selected or not selected.enabled then
      notifications.warn("Unknown or disabled subagent profile: " .. profile, "Harness agent")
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
    page_list = { { id = "spawn-profile", title = "Spawn Agent", column_headers = { "Profile", "Purpose" },
      option_list = entries, selected_index = selected_index } },
    on_confirm = function(result)
      profile = result.option.value
      select_access()
      return false
    end,
  })
  return true
end

return SpawnPicker
