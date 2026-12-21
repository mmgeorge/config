local plugin_root = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h:h")
local builtins = dofile(vim.fs.joinpath(plugin_root, "codegen", "builtins.lua"))
local M = {}

-- The mapping callback owns its short label. Replacing or removing the
-- mapping cannot leave stale metadata on the same key in a reused buffer.
local labels = setmetatable({}, { __mode = "k" })
local triggers = setmetatable({}, { __mode = "k" })
function M.trigger(callback, key)
  triggers[callback] = key
  return callback
end

function M.trigger_key(callback)
  return triggers[callback]
end

function M.label(callback, label)
  labels[callback] = label
end

M.layouts = {
  qwerty = { "qwertyuiop", "asdfghjkl;", "zxcvbnm,./" },
  dvorak = { "',.pyfgcrl", "aoeuidhtns", ";qjkxbmwvz" },
  colemak = { "qwfpgjluy;", "arstdhneio", "zxcvbkm,./" },
  apt3 = { "wgdfbqluoy", "rsthkjneai", "cmpvxz;,./" },
}

function M.layout(name)
  local rows = type(name) == "table" and name or M.layouts[name]
  assert(rows and #rows == 3, "Keyhelp needs three keyboard rows")
  local seen = {}
  for _, row in ipairs(rows) do
    assert(vim.fn.strchars(row) == 10, "Keyhelp needs ten keys per row")
    for _, key in ipairs(vim.fn.split(row, "\\zs")) do
      assert(not seen[key], "Duplicate layout key " .. key)
      seen[key] = true
    end
  end
  return rows
end

local shifted = {}
local plain, upper = "1234567890-=[]\\;',./`", "!@#$%^&*()_+{}|:\"<>?~"
for i = 1, #plain do shifted[plain:sub(i,i)] = upper:sub(i,i) end

function M.key(key, layer, shift)
  if shift then key = shifted[key] or vim.fn.toupper(key) end
  if layer == "Ctrl" or layer == "Meta" then
    local mod = layer == "Ctrl" and "C-" or "M-"
    if shift and key:match("%u") then mod = mod .. "S-" end
    return vim.keycode("<" .. mod .. key .. ">")
  end
  return key
end

local function builtin_name(mode, rhs)
  local command = rhs:gsub("<[cC]%-(%l)>", function(key) return "<C-" .. key:upper() .. ">" end)
  local catalog = builtins[mode]
  local entry = catalog[command]
  if entry then return entry.name end
  if mode ~= "n" and mode ~= "x" then return end

  local count, action = command:match("^([1-9]%d*)(%D.*)$")
  if not count then return end
  -- An explicit count replaces the default half-page scroll distance.
  if action == "<C-U>" then return "Scroll Up " .. count end
  if action == "<C-D>" then return "Scroll Down " .. count end
  -- The Visual index lists differences from Normal mode.
  local counted = "{count}" .. action
  entry = catalog[counted] or catalog[action] or builtins.n[counted] or builtins.n[action]
  if entry then return entry.name .. " " .. count end
end

local function description(map, mode)
  if map.rhs == "" or (map.rhs and map.rhs:lower() == "<nop>") then return nil end
  if map.desc then return map.desc end
  if not map.rhs then return "Mapped" end
  if map.noremap == 1 and map.expr == 0 then
    return builtin_name(mode, map.rhs) or map.rhs
  end
  return map.rhs
end

-- Keep raw termcodes for matching. One key may span several bytes.
function M.collect(buf, mode, action_labels)
  local result = {}
  for scope, list in ipairs({ vim.api.nvim_get_keymap(mode), vim.api.nvim_buf_get_keymap(buf, mode) }) do
    for _, map in ipairs(list) do
      local lhs = map.lhsraw or vim.keycode(map.lhs)
      if not triggers[map.callback] and not map.lhs:lower():match("^<plug>") and not map.lhs:lower():match("^<snr>") then
        local desc = description(map, mode)
        local entry = desc and {
          desc = desc,
          label = labels[map.callback] or (action_labels and action_labels[map.desc]),
          local_map = scope == 2,
          nowait = map.nowait == 1,
          lhs = vim.keycode(map.lhs),
        }
        result[lhs] = entry
        if map.lhsrawalt then result[map.lhsrawalt] = entry end
      end
    end
  end
  return result
end

function M.first_key(rest)
  local first = vim.fn.keytrans(rest):match("^<[^>]+>")
  if first then
    local key = vim.keycode(first)
    if vim.startswith(rest, key) then return key end
  end
  return vim.fn.strcharpart(rest, 0, 1)
end

local function layout_keys(rows)
  local base, roots = {}, {}
  for _, row in ipairs(rows) do
    for _, key in ipairs(vim.fn.split(row, "\\zs")) do
      for _, shift in ipairs({ false, true }) do
        base[M.key(key, "Base", shift)] = true
        roots[M.key(key, "Ctrl", shift)] = true
        roots[M.key(key, "Meta", shift)] = true
      end
    end
  end
  return base, roots
end

-- Only the first key can use a modifier layer. Chords continue on the base grid.
local function on_grid(sequence, base, roots, leader)
  local rest = sequence
  if leader then
    rest = rest:sub(#leader + 1)
  else
    local key = M.first_key(rest)
    if roots[key] then rest = rest:sub(#key + 1) end
  end
  while rest ~= "" do
    local key = M.first_key(rest)
    if not base[key] then return false end
    rest = rest:sub(#key + 1)
  end
  return true
end

local function leader_prefix(sequence, leader, local_leader)
  if leader ~= local_leader and #sequence > #local_leader and vim.startswith(sequence, local_leader) then
    return "Local", local_leader
  end
  if #sequence > #leader and vim.startswith(sequence, leader) then return "Leader", leader end
end

function M.split_layout(maps, rows)
  local base, roots = layout_keys(rows)
  local global_prefix, local_prefix = vim.keycode("<Leader>"), vim.keycode("<LocalLeader>")
  local grid, local_grid, remaining = {}, {}, {}
  for sequence, entry in pairs(maps) do
    local layer, leader = leader_prefix(sequence, global_prefix, local_prefix)
    -- Both raw encodings of a mapping share an entry. Prefer the grid for either.
    if on_grid(sequence, base, roots, leader) then
      local target = layer == "Local" and local_grid or grid
      target[sequence] = entry
      remaining[entry] = false
    elseif remaining[entry] == nil then
      remaining[entry] = sequence
    end
  end
  local special = {}
  for entry, sequence in pairs(remaining) do
    if sequence then
      local layer, leader = leader_prefix(sequence, global_prefix, local_prefix)
      local name = leader and layer .. " " .. vim.fn.keytrans(sequence:sub(#leader + 1)) or vim.fn.keytrans(sequence)
      if layer == "Local" then special.local_leader = true end
      special[#special+1] = { key = name:gsub("^<([^>]+)>$", "%1"), label = entry.label or entry.desc, sequence = sequence }
    end
  end
  table.sort(special, function(a, b) return a.key < b.key end)
  return grid, special, local_grid
end

function M.children(maps, prefix)
  local choices = {}
  for seq, entry in pairs(maps) do
    if #seq > #prefix and vim.startswith(seq, prefix) then
      local rest = seq:sub(#prefix + 1)
      local key = M.first_key(rest)
      local item = choices[key] or {}
      choices[key] = item
      if key == rest then
        item.desc, item.label, item.immediate = entry.desc, entry.label, entry.nowait and entry.local_map
      else
        item.more = true
      end
    end
  end
  for _, item in pairs(choices) do
    if item.immediate then item.more = nil end
  end
  return choices
end

return M
