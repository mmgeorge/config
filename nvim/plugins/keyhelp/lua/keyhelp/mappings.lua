local plugin_root = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h:h")
local builtins = dofile(vim.fs.joinpath(plugin_root, "codegen", "builtins.lua"))
local M = {}
-- Reserve these roots even if their global descendants load after a local map.
M.triggers = { n = { "<Leader>", "o" }, x = { "<Leader>" } }

-- The mapping callback owns its short label. Replacing or removing the
-- mapping cannot leave stale metadata on the same key in a reused buffer.
local labels = setmetatable({}, { __mode = "k" })
local triggers = setmetatable({}, { __mode = "k" })
function M.trigger(callback)
  triggers[callback] = true
  return callback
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

local function description(map, mode)
  if (map.rhs and map.rhs:lower() == "<nop>") or triggers[map.callback] then return nil end
  if map.desc then return map.desc end
  if not map.rhs then return "Mapped" end
  if map.noremap == 1 and map.expr == 0 then
    local command = map.rhs:gsub("<[cC]%-(%l)>", function(key) return "<C-" .. key:upper() .. ">" end)
    local entry = builtins[mode][command]
    if entry then return entry.name end
  end
  return map.rhs
end

-- Keep raw termcodes for matching. One key may span several bytes.
function M.collect(buf, mode)
  local result = {}
  for scope, list in ipairs({ vim.api.nvim_get_keymap(mode), vim.api.nvim_buf_get_keymap(buf, mode) }) do
    for _, map in ipairs(list) do
      local lhs = map.lhsraw or vim.keycode(map.lhs)
      if not map.lhs:lower():match("^<plug>") and not map.lhs:lower():match("^<snr>") then
        local desc = description(map, mode)
        local entry = desc and { desc = desc, label = labels[map.callback], local_map = scope == 2, nowait = map.nowait == 1 }
        result[lhs] = entry
        if map.lhsrawalt then result[map.lhsrawalt] = entry end
      end
    end
  end
  return result
end

function M.children(maps, prefix)
  local choices = {}
  for seq, entry in pairs(maps) do
    if #seq > #prefix and vim.startswith(seq, prefix) then
      local rest = seq:sub(#prefix + 1)
      local first = vim.fn.keytrans(rest):match("^<[^>]+>")
      local key = first and vim.keycode(first) or vim.fn.strcharpart(rest, 0, 1)
      if not vim.startswith(rest, key) then key = vim.fn.strcharpart(rest, 0, 1) end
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
