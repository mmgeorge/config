--- Owns keymaps, hints, winbars, and help for native Forge views.
--- Status, PR, and review command dispatch belongs to their native document owners.
---@class ForgeKeymapsModule
local M = {}

local config = require("forge.infra.config")
local popup_window = require("forge.infra.popup_window")
local command_specs = require("forge.shared.command_specs")

---@type { text: string, group: string }
M.winbar_separator = { text = " · ", group = "ForgeStatusHint" }

---@param key string
---@param bindings string[]
---@return boolean
function M.is_prefix(key, bindings)
  local prefix = vim.api.nvim_replace_termcodes(key, true, true, true)
  for _, binding in ipairs(bindings) do
    local candidate = vim.api.nvim_replace_termcodes(binding, true, true, true)
    if #candidate > #prefix and candidate:sub(1, #prefix) == prefix then return true end
  end
  return false
end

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
---@field desc string
---@field nowait boolean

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
  local normal_keys = {}
  for _, spec in ipairs(specs) do
    if handlers[spec.id] and (not options.view or not spec.views or spec.views[options.view]) then
      local keys = M.view_keys_for(spec.keymap or group, spec.id, options.keymaps)
      if #keys > 0 then
        owner.binding[#owner.binding + 1] = { spec = spec, keys = keys }
        local modes = spec.modes
        if type(modes) == "string" then modes = { modes } end
        modes = modes or { "n" }
        if vim.tbl_contains(modes, "n") then vim.list_extend(normal_keys, keys) end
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
          command = spec.id, active = true, desc = spec.desc, nowait = mode == "n" and not M.is_prefix(key, normal_keys) }
        owner.mapping[#owner.mapping + 1] = mapping
        vim.keymap.set(mode, key, mapping.callback, { buffer = buf, silent = true,
          nowait = mapping.nowait, desc = spec.desc })
      end
    end
  end
  local clue = package.loaded["mini.clue"]
  if clue and clue.ensure_buf_triggers then clue.ensure_buf_triggers(buf) end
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
      specs[#specs + 1] = spec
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

---Render the title and view status with the configured help shortcut on the right.
---@param width integer
---@param title string
---@param help? ForgeCommandBinding
---@param status? string|ForgeWinbarSegment[]
---@param right_status? ForgeWinbarSegment[]
---@param narrow_title? string
---@return string
function M.render_view_winbar(width, title, help, status, right_status, narrow_title)
  local status_segments = type(status) == "table" and status
    or { { text = status or "", group = title == "" and "ForgeStatusLabel" or "ForgeStatusHint" } }
  local rendered_status, status_width = render_segments(status_segments)
  local right, right_width = render_segments(right_status or {})
  local key = help and help.keys[1]
  if key then
    local label = " " .. help.spec.label
    if right ~= "" then
      right = right .. highlight(M.winbar_separator.text, M.winbar_separator.group)
      right_width = right_width + vim.fn.strdisplaywidth(M.winbar_separator.text)
    end
    right = right .. highlight(key, "ForgeStatusHintKey") .. highlight(label, "ForgeStatusHint")
    right_width = right_width + vim.fn.strdisplaywidth(key .. label)
  end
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

---@param group string
---@param command_set ForgeViewCommandSet
---@param command_id string
---@param context table
---@return ForgeCommandBinding?
local function view_binding(group, command_set, command_id, context)
  local action = command_set.action_by_id[command_id]
  local spec = (command_specs.view_spec_by_id[group] or {})[command_id]
  if not action or not spec or (action.enabled and not action.enabled(context)) then return end
  local keys = M.view_keys_for(spec.keymap or group, command_id, context.keymaps)
  if #keys > 0 then return { keys = keys, spec = spec } end
end

---@param win integer
---@param title string
---@param group string
---@param command_set ForgeViewCommandSet
---@param status? string|ForgeWinbarSegment[]
---@param right_status? ForgeWinbarSegment[]
function M.apply_view_winbar(win, title, group, command_set, status, right_status)
  if not (win and vim.api.nvim_win_is_valid(win)) then return end
  local help = view_binding(group, command_set, "help", {})
  local value = M.render_view_winbar(vim.api.nvim_win_get_width(win), title, help, status, right_status)
  -- Assigning an equal value still schedules a redraw of the window's status area.
  if vim.wo[win].winbar ~= value then vim.wo[win].winbar = value end
end

---@param group string
---@param command_set ForgeViewCommandSet
---@param title string
---@param context? table
function M.show_view_help(group, command_set, title, context)
  context = context or {}
  local bindings = {}
  for _, command_id in ipairs(command_set.order or {}) do
    local binding = view_binding(group, command_set, command_id, context)
    if binding then bindings[#bindings + 1] = binding end
  end
  M.show_bindings_help(bindings, title)
end

---Show registered bindings with the shared Forge help layout.
---@param bindings {keys: string[], spec: {desc: string}}[]
---@param title string
---@param options? {zindex?: integer, wrap?: boolean}
---@return integer
function M.show_bindings_help(bindings, title, options)
  options = options or {}
  local lines, key_width, width = {}, 0, 1
  for _, binding in ipairs(bindings) do
    key_width = math.max(key_width, vim.fn.strdisplaywidth(table.concat(binding.keys, ", ")))
  end
  for _, binding in ipairs(bindings) do
    local keys = table.concat(binding.keys, ", ")
    local padding = string.rep(" ", key_width - vim.fn.strdisplaywidth(keys) + 2)
    lines[#lines + 1] = "  " .. keys .. padding .. binding.spec.desc
    width = math.max(width, vim.fn.strdisplaywidth(lines[#lines]) + 2)
  end
  local buf, win = popup_window.open({ title = title, relative = "editor",
    width = math.max(1, math.min(width, vim.o.columns - 4)), height = math.max(1, math.min(#lines, vim.o.lines - 4)),
    filetype = "ForgeHelp", zindex = options.zindex, wrap = options.wrap })
  vim.api.nvim_buf_set_lines(buf, 0, -1, true, lines)
  vim.bo[buf].modifiable = false
  vim.keymap.set("n", "q", function() popup_window.close(win) end,
    { buffer = buf, silent = true, nowait = true, desc = "Close help" })
  return win
end

return M
