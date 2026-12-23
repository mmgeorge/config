local client = require("forge.client")
local config = require("forge.infra.config")
local session = require("forge.session")

local M = {}

---@param state table
---@param field "model"|"effort"|"service_tier"
---@return string
local function applied_setting(state, field)
  if field == "service_tier" then return (state.session and state.session.service_tier) or "default" end
  return (state.session and state.session[field]) or config.options.harness[field]
end

---List the model, thinking, and speed changes the host has not applied yet, in the order it
---applies them, each marked `waiting` when existing work holds it back. Changes apply in the order
---they were sent. One sent while a turn runs waits for that turn to stop and restart, and so does
---every change sent after it. A queued `/model` entry applies only at its hand-off, after every
---change already sent. An idle change applies within the host's own validation and is listed
---without `waiting`. A change sent for another session or to a host that has since been replaced
---no longer applies here.
---@param state table
---@return { change: table, waiting: boolean }[]
local function pending_configuration_list(state)
  local pending_list = {}
  for _, request in ipairs(state.configuration_requests or {}) do
    if request.session_id == (state.session and state.session.id)
      and request.generation == client.host_get_generation() then
      pending_list[#pending_list + 1] = { change = request.change, waiting = request.waiting == true }
    end
  end
  local preview = state.effort_preview
  if preview and state.session and preview.session_id == state.session.id
    and preview.provider == state.session.provider and preview.runtime_epoch == state.runtime_epoch
    and preview.generation == client.host_get_generation() then
    pending_list[#pending_list + 1] = { change = preview.change, waiting = true }
  end
  for _, group in ipairs({ state.pending_handoff, state.pending_submit, state.queue }) do
    for _, entry in ipairs(group or {}) do
      if type(entry.config) == "table" then pending_list[#pending_list + 1] = { change = entry.config, waiting = true } end
    end
  end
  return pending_list
end

---Get the model, thinking, and speed the session will use once every pending change applies, and
---whether any of them waits for existing work. A model change without a thinking level takes that
---model's default, as the host applies it.
---@param state table
---@return { model: string, effort: string?, service_tier: string, context_window: string?, waiting: boolean }
function M.selected_settings(state)
  local selected = {
    model = applied_setting(state, "model"),
    effort = applied_setting(state, "effort"),
    service_tier = applied_setting(state, "service_tier"),
    context_window = state.session and state.session.context_window,
    waiting = false,
  }
  local catalog = state.session and state.model_provider == state.session.provider and state.model_list or nil
  for _, pending in ipairs(pending_configuration_list(state)) do
    local change = pending.change
    if type(change.model) == "string" and change.model ~= selected.model then
      selected.model = change.model
      local options = require("forge.shared.prompt.model_options")
      local model = options.find(catalog, change.model)
      selected.effort = options.thinking(model, nil)
    end
    if type(change.effort) == "string" then selected.effort = change.effort end
    if type(change.service_tier) == "string" then selected.service_tier = change.service_tier end
    if change.context_window ~= nil then
      selected.context_window = type(change.context_window) == "string" and change.context_window or nil
    end
    selected.waiting = selected.waiting or pending.waiting
  end
  return selected
end

---Get the model catalog loaded for the session's own provider, or nil while none is loaded.
---@param state table
---@return table[]?
function M.loaded_model_catalog(state)
  if state.session and state.model_provider == state.session.provider and type(state.model_list) == "table" then
    return state.model_list
  end
end

---Parse model configuration separately from its optional queued prompt. With a catalog, the model
---is resolved by id or display label (see `model_options.resolve_command`); without one, the first
---word is taken as the model id, the next as its thinking level, and the host validates both.
---@param arguments string
---@return { model: string, effort: string? }? next_config
---@return string? prompt
---@return string? failure
function M.model_command(arguments)
  if arguments == "" then return nil end
  local models = M.loaded_model_catalog(session.harness)
  if models then return require("forge.shared.prompt.model_options").resolve_command(models, arguments, true) end
  local model, remainder = arguments:match("^(%S+)%s*(.*)$")
  local effort, prompt = remainder:match("^(%S+)%s*(.*)$")
  return { model = model, effort = effort }, prompt or ""
end

return M
