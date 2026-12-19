local Profiles = {}
local rpc = require("forge.rpc")
local client = require("forge.client")
local picker = require("forge.views.picker")
local model_options = require("forge.views.harness.model_options")
local notifications = require("forge.infra.notifications")

---@class ForgeAgentModelSettings
---@field model? string
---@field effort? string
---@field service_tier? string
---@field context_window? string

---@class ForgeAgentSource
---@field id string
---@field name string
---@field path? string
---@field scope "user"|"workspace"
---@field description string
---@field enabled boolean
---@field native_enabled boolean
---@field enabled_override? boolean
---@field provider string
---@field defaults ForgeAgentModelSettings
---@field effective ForgeAgentModelSettings
---@field model_override? ForgeAgentModelSettings

local owner = "subagent-profiles"
local request_generation = 0

local function open_source(source)
  if type(source.path) ~= "string" or source.path == "" then return end
  if picker.is_open(owner) then picker.close(false) end
  local opened, failure = pcall(vim.api.nvim_cmd, { cmd = "tabedit", args = { source.path } }, {})
  if not opened then notifications.error(failure, "Subagents") end
end

--- Show only definitions reported by the active provider, including agents without a file.
---@param state ForgeHarnessPresentationState
---@param host {window_list: integer[], control_win: integer}
---@param selected_name? string
function Profiles.open(state, host, selected_name)
  request_generation = request_generation + 1
  local request_id = request_generation
  local provider, session_id = state.session.provider, state.session.id
  local generation = client.host_get_generation()
  local function current()
    return request_id == request_generation and state.session and state.session.id == session_id
      and client.host_get_generation() == generation and state.session.provider == provider
  end

  rpc.agent_profile_get(session_id, { reported = true }, function(snapshot, failure)
    if not current() then return end
    if failure then notifications.error(failure, "Subagents") return end
    if not snapshot then return end
    local options, selected_index, has_source = {}, nil, false
    local available = snapshot.capabilities.discovery
    local problem = type(snapshot.error) == "string" and snapshot.error or nil
    for _, source in ipairs(snapshot.sources) do
      local name = source.name
      local label = name
      if type(source.enabled) == "boolean" then label = (source.enabled and "● " or "○ ") .. name end
      local model = type(source.defaults) == "table" and source.defaults.model
      local description = type(source.description) == "string" and source.description or ""
      local has_path = type(source.path) == "string" and source.path ~= ""
      has_source = has_source or has_path
      options[#options + 1] = {
        id = source.id, label = label, value = source,
        columns = { label, type(model) == "string" and model or "—", description },
      }
      if name == selected_name then
        if has_path then return open_source(source) end
        selected_index = #options
      end
    end
    if available and selected_name and not selected_index and not problem then
      notifications.error("The provider did not report subagent " .. selected_name, "Subagents")
      return
    end
    local function visit(context)
      if current() and context.option then open_source(context.option.value) end
      return false
    end
    picker.open({
      owner = owner, host = host,
      page_list = { {
        id = owner, title = "Subagents · " .. model_options.provider_label(provider),
        subtitle = #options > 0 and problem or nil,
        column_headers = { "Agent", "Model", "Description" }, flexible_column = 3, wrap_column = 3,
        option_list = options, selected_index = selected_index or 1,
        empty_text = problem or (available and "The provider reported no agents." or "Agent discovery is unavailable."),
      } },
      action_list = has_source and { {
        id = "open-source", key = ".", label = "open file", show_hint = "after_help",
        desc = "Open the reported agent source", callback = visit,
      } } or {},
      on_confirm = visit,
    })
  end)
end

return Profiles
