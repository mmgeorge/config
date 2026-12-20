--- Owns keymaps, hints and winbars for native Forge views.
--- Status, PR, and review command dispatch belongs to their native document owners.
---@class ForgeKeymapsModule
local M = {}

local config = require("forge.infra.config")
local command_specs = require("forge.shared.command_specs")
local mappings = require("keyhelp.mappings")

---@type { text: string, group: string }
M.winbar_separator = { text = " · ", group = "ForgeStatusHint" }

---@param group string
---@param command_id string
---@param overrides? table<string, string|string[]|boolean>
---@return string[]
function M.view_keys_for(group, command_id, overrides)
  local options = config.options or config.defaults
  local configured_keymaps = options.keymaps and options.keymaps[group] or {}
  local key = configured_keymaps[command_id]
  if key == nil then key = (config.defaults.keymaps[group] or {})[command_id] end
  if overrides and overrides[command_id] ~= nil then key = overrides[command_id] end
  if key == false or key == nil then return {} end
  if type(key) == "table" then return vim.deepcopy(key) end
  return { key }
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

---@class ForgeCommandBinding
---@field spec ForgeStatusCommandSpec
---@field keys string[]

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
---@field binding ForgeCommandBinding[]
---@field mapping ForgeCommandMapping[]

---Install configured commands and retain mapping ownership for editable document lifecycles.
---@param buf integer
---@param group string
---@param specs ForgeStatusCommandSpec[]
---@param handlers table<string, function>
---@param options? {view?: string, keymaps?: table, pass_key?: boolean}
---@return ForgeCommandBindings bindings
function M.bind_commands(buf, group, specs, handlers, options)
  options = options or {}
  local owner = { binding = {}, mapping = {} }
  for _, spec in ipairs(specs) do
    if handlers[spec.id] and (not options.view or not spec.views or spec.views[options.view]) then
      local keys = M.view_keys_for(spec.keymap or group, spec.id, options.keymaps)
      if #keys > 0 then
        owner.binding[#owner.binding + 1] = { spec = spec, keys = keys }
      end
    end
  end
  -- A complete local action wins immediately unless it starts another
  -- command. Apply the same rule to all buffers and to user overrides.
  local prefixes = {}
  for mode, roots in pairs(mappings.triggers) do
    prefixes[mode] = {}
    for _, root in ipairs(roots) do prefixes[mode][vim.keycode(root)] = true end
  end
  for _, binding in ipairs(owner.binding) do
    local modes = binding.spec.modes
    for _, mode in ipairs(type(modes) == "table" and modes or { modes or "n" }) do
      prefixes[mode] = prefixes[mode] or {}
      for _, key in ipairs(binding.keys) do
        local sequence = vim.keycode(key)
        for i = 1, #sequence - 1 do prefixes[mode][sequence:sub(1, i)] = true end
      end
    end
  end
  for _, binding in ipairs(owner.binding) do
    local spec = binding.spec
    local modes = type(spec.modes) == "table" and spec.modes or { spec.modes or "n" }
    for _, key in ipairs(binding.keys) do
      for _, mode in ipairs(modes) do
        local prior = vim.api.nvim_buf_call(buf, function() return vim.fn.maparg(key, mode, false, true) end)
        local handle = handlers[spec.id]
        local mapping = { key = key, mode = mode, callback = options.pass_key and function() handle(key) end or handle, prior = prior,
          command = spec.id, active = true, desc = spec.desc,
          nowait = not prefixes[mode][vim.keycode(key)] }
        owner.mapping[#owner.mapping + 1] = mapping
        mappings.label(mapping.callback, spec.label)
        vim.keymap.set(mode, key, mapping.callback, { buffer = buf, silent = true, nowait = mapping.nowait,
          desc = spec.desc })
      end
    end
  end
  return owner
end

--- Install registered commands with optional per-command context.keymaps overrides.
---@param buf integer
---@param group string
---@param command_set ForgeViewCommandSet
---@param context? table
function M.setup_view_keymaps(buf, group, command_set, context)
  context = context or {}
  local spec_by_id = command_specs.view_spec_by_id[group] or {}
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
  local spec_by_id = command_specs.view_spec_by_id[group] or {}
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

---@class ForgeWinbarSegment
---@field text string
---@field group string

local function highlight(text, group)
  if text == "" then return "" end
  return ("%%#%s#%s%%*"):format(group, (text:gsub("%%", "%%%%")))
end

---@param segments ForgeWinbarSegment[]
---@return string, integer
local function render_segments(segments)
  local text, rendered = {}, {}
  for _, segment in ipairs(segments) do
    text[#text + 1] = segment.text
    rendered[#rendered + 1] = highlight(segment.text, segment.group)
  end
  return table.concat(rendered), vim.fn.strdisplaywidth(table.concat(text))
end

---Render the title and view status.
---@param width integer
---@param title string
---@param status? string|ForgeWinbarSegment[]
---@param right_status? ForgeWinbarSegment[]
---@param narrow_title? string
---@return string
function M.render_view_winbar(width, title, status, right_status, narrow_title)
  local status_segments = type(status) == "table" and status
    or { { text = status or "", group = title == "" and "ForgeStatusLabel" or "ForgeStatusHint" } }
  local rendered_status, status_width = render_segments(status_segments)
  local right, right_width = render_segments(right_status or {})
  local title_width = vim.fn.strdisplaywidth(title)
  local left = title == "" and rendered_status or highlight(title, "ForgeStatusLabel")
  local center = title == "" and "" or rendered_status
  if title_width + status_width + right_width + 7 <= width then
    return left .. "%=" .. center .. "%=" .. right
  end
  if narrow_title and title_width + right_width + 1 > width then
    left = highlight(narrow_title, "ForgeStatusLabel")
  end
  if center ~= "" then left = left .. "  " .. center end
  return "%<" .. left .. (right ~= "" and "%=" .. right or "")
end

---@param win integer
---@param title string
---@param status? string|ForgeWinbarSegment[]
---@param right_status? ForgeWinbarSegment[]
function M.apply_view_winbar(win, title, status, right_status)
  if not (win and vim.api.nvim_win_is_valid(win)) then return end
  local value = M.render_view_winbar(vim.api.nvim_win_get_width(win), title, status, right_status)
  -- Assigning an equal value still schedules a redraw of the window's status area.
  if vim.wo[win].winbar ~= value then vim.wo[win].winbar = value end
end

-- Both commit editors expose the same commands with different completion callbacks.
function M.bind_commit(buf, action, submit, abort, regenerate)
  local keys = command_specs.controls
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
