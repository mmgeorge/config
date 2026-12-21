--- Resolve and install keymaps and hints for Forge views.
--- Status, PR, and review command dispatch belongs to their native document owners.
---@class ForgeKeymapSetupModule
local M = {}

local config = require("forge.infra.config")
local keymaps = require("forge.shared.keymaps")
local mappings = require("keyhelp.mappings")

---@param group string
---@param command_id string
---@param overrides? table<string, ForgeKeymap>
---@return ForgeKeyBinding[]
function M.view_bindings_for(group, command_id, overrides)
  local options = config.options or config.defaults
  local keys = overrides and overrides[command_id]
  if keys == nil then keys = (options.keymaps[group] or {})[command_id] end
  if keys == nil then keys = (config.defaults.keymaps[group] or {})[command_id] end
  if not keys then return {} end
  if type(keys) == "string" then return { { keys } } end
  if keys.nowait ~= nil then return { keys } end
  local bindings = {}
  for index, key in ipairs(keys) do
    bindings[index] = type(key) == "string" and { key } or key
  end
  return bindings
end

---@param group string
---@param command_id string
---@param overrides? table<string, ForgeKeymap>
---@return string[]
function M.view_keys_for(group, command_id, overrides)
  local keys = {}
  for index, binding in ipairs(M.view_bindings_for(group, command_id, overrides)) do
    keys[index] = binding[1]
  end
  return keys
end

---Only the configured Enter binding or its replacement opens diff context.
---Other open aliases retain their navigation behavior.
---@param group string
---@param command string
---@param overrides? table
---@return string?
function M.gap_open_key(group, command, overrides)
  local replacement
  for _, key in ipairs(M.view_keys_for(group, command, overrides)) do
    if vim.keycode(key) == vim.keycode("<CR>") then return key end
    if not replacement and key ~= "." and key ~= "o" then replacement = key end
  end
  return replacement
end

---@class ForgeCommandMapping
---@field key string
---@field mode string
---@field callback function
---@field prior table
---@field command string
---@field active boolean
---@field nowait boolean
---@field desc string

---@class ForgeCommandBindings
---@field binding {spec: ForgeStatusCommandSpec, keys: string[]}[]
---@field mapping ForgeCommandMapping[]

local function collect_mappings(group, specs, handlers, options)
  local owner = { binding = {}, mapping = {} }
  for _, spec in ipairs(specs) do
    local handle = handlers[spec.id]
    if handle and (not options.view or not spec.views or spec.views[options.view]) then
      local modes = type(spec.modes) == "table" and spec.modes or { spec.modes or "n" }
      local keys = {}
      for _, binding in ipairs(M.view_bindings_for(spec.keymap or group, spec.id, options.keymaps)) do
        local key = binding[1]
        keys[#keys + 1] = key
        local callback = options.pass_key and function() handle(key) end or handle
        mappings.label(callback, spec.label)
        for _, mode in ipairs(modes) do
          owner.mapping[#owner.mapping + 1] = { key = key, mode = mode, callback = callback, command = spec.id,
            active = true, desc = spec.desc, nowait = binding.nowait ~= false }
        end
      end
      if #keys > 0 then owner.binding[#owner.binding + 1] = { spec = spec, keys = keys } end
    end
  end
  return owner
end

local function local_prefixes(commands)
  local prefixes = {}
  for _, mapping in ipairs(commands) do
    local mode = mapping.mode
    prefixes[mode] = prefixes[mode] or {}
    local sequence = vim.keycode(mapping.key)
    for i = 1, #sequence - 1 do prefixes[mode][sequence:sub(1, i)] = true end
  end
  return prefixes
end

---Install configured commands and retain mapping ownership for editable document lifecycles.
---@param buf integer
---@param group string
---@param specs ForgeStatusCommandSpec[]
---@param handlers table<string, function>
---@param options? {view?: string, keymaps?: table, pass_key?: boolean}
---@return ForgeCommandBindings
function M.bind_commands(buf, group, specs, handlers, options)
  local owner = collect_mappings(group, specs, handlers, options or {})
  local prefixes = local_prefixes(owner.mapping)
  vim.api.nvim_buf_call(buf, function()
    for _, mapping in ipairs(owner.mapping) do
      local mode, key = mapping.mode, mapping.key
      mapping.prior = vim.fn.maparg(key, mode, false, true)
      mapping.nowait = mapping.nowait and not prefixes[mode][vim.keycode(key)]
      vim.keymap.set(mode, key, mapping.callback, { buffer = buf, silent = true, nowait = mapping.nowait,
        desc = mapping.desc })
    end
  end)
  return owner
end

--- Install registered commands with optional per-command context.keymaps overrides.
---@param buf integer
---@param group string
---@param command_set ForgeViewCommandSet
---@param context? table
function M.setup_view_keymaps(buf, group, command_set, context)
  context = context or {}
  local spec_by_id = keymaps.view_spec_by_id[group] or {}
  local specs, handlers = {}, {}
  for _, command_id in ipairs(command_set.order or {}) do
    local action, spec = command_set.action_by_id[command_id], spec_by_id[command_id]
    if action and spec and (action.bind_while_disabled or not action.enabled or action.enabled(context)) then
      local description = context.descriptions and context.descriptions[command_id]
      specs[#specs + 1] = description and vim.tbl_extend("force", spec, { desc = description, label = description }) or spec
      local primary = spec.gap_open and M.gap_open_key(group, command_id, context.keymaps)
      handlers[command_id] = function(key)
        local event = context
        if primary then event = vim.tbl_extend("force", context, { primary = key == primary }) end
        require("forge.shared.view_command_set").dispatch(command_set, command_id, event)
      end
    end
  end
  M.bind_commands(buf, group, specs, handlers, { keymaps = context.keymaps, pass_key = true })
end

---Resolve hints from the same registered command specifications and configured keys as bindings.
---@param group string
---@param command_set ForgeViewCommandSet
---@param context? table
---@param surface string
---@return {id: string, key: string, label: string}[]
function M.view_hint_entries(group, command_set, context, surface)
  context = context or {}
  local spec_by_id = keymaps.view_spec_by_id[group] or {}
  local segments = {}
  for _, command_id in ipairs(command_set.order or {}) do
    local action = command_set.action_by_id[command_id]
    local spec = spec_by_id[command_id]
    local hint = spec and spec.hints and spec.hints[surface]
    if action and spec and hint and (not action.enabled or action.enabled(context)) then
      local key = M.view_keys_for(spec.keymap or group, command_id, context.keymaps)[1]
      local label = key and hint(context)
      if label then segments[#segments + 1] = { id = command_id, key = key, label = label } end
    end
  end
  return segments
end

-- Both commit editors expose the same commands with different completion callbacks.
function M.bind_commit(buf, action, submit, abort, regenerate)
  local keys = keymaps.controls
  local function bind(modes, key, callback, desc)
    vim.keymap.set(modes, key, callback, { buffer = buf, nowait = true, silent = true, desc = desc })
  end
  local modes = { "n", "i" }
  local regen = action == "amend" and "regenerate commit" or "regenerate staged"
  bind(modes, keys.commit, submit, action)
  bind(modes, keys.abort_commit, abort, "Abort commit")
  bind("n", keys.close, abort, "Abort commit")
  bind(modes, keys.regenerate, regenerate, regen)
  local function hint(key, label)
    return "%#Comment#" .. key:gsub("%%", "%%%%") .. "%* " .. label
  end
  return " " .. table.concat({ hint(keys.commit, action), hint(keys.abort_commit, "abort"),
    hint(keys.regenerate, regen) }, "   ") .. " "
end

return M
