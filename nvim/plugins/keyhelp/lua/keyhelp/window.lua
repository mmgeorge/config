local api = vim.api
local mappings = require("keyhelp.mappings")
local M = {}
local ns = api.nvim_create_namespace("keyhelp")
local layers = { "Base", "Leader", "Ctrl", "Meta" }

local function fit(text, width)
  text = text:gsub("%s+", " ")
  local size = vim.fn.strdisplaywidth(text)
  if size <= width then return text .. string.rep(" ", width - size) end
  text = vim.fn.strcharpart(text, 0, width - 1)
  while vim.fn.strdisplaywidth(text) >= width do text = vim.fn.strcharpart(text, 0, vim.fn.strchars(text) - 1) end
  return text .. "…" .. string.rep(" ", width - 1 - vim.fn.strdisplaywidth(text))
end

local function layer_prefix(view)
  return view.layer == 2 and (vim.g.mapleader or "\\") or ""
end

local function header(view, width)
  local mode = " " .. view.mode .. " "
  local available = width - #mode
  local tabs = " " .. table.concat(layers, "  ") .. " "
  local title = { { mode, "FloatTitle" } }
  if #tabs > available then
    local active = vim.trim(fit(layers[view.layer], available))
    title[#title+1] = { string.rep("─", available - vim.fn.strdisplaywidth(active)), "FloatBorder" }
    title[#title+1] = { active, "Visual" }
    return title
  end
  title[#title+1] = { string.rep("─", available - #tabs), "FloatBorder" }
  for i, name in ipairs(layers) do
    title[#title+1] = { " " .. name .. " ", view.layer == i and "Visual" or "Comment" }
  end
  return title
end

local function draw(view)
  local layer = layers[view.layer]
  local prefix = layer_prefix(view) .. view.path
  local modifier = view.path == "" and layer or "Base"
  local choices = mappings.children(view.maps, prefix)
  local width = math.min(48, vim.o.columns - 2)
  if width < 12 or vim.o.lines < 6 then return end
  local cell = math.floor(width / 2)
  local lines, marks, used = {}, {}, {}
  local function append(value, group)
    local col = #lines[#lines]
    lines[#lines] = lines[#lines] .. value
    if group then marks[#marks+1] = { #lines-1, col, col+#value, group } end
  end
  if view.shift or view.path ~= "" then
    lines[1] = ""
    if view.shift then append(" ⇧", "Special") end
    if view.path ~= "" then append(" › " .. vim.fn.keytrans(view.path), "Title") end
  end
  local function divider()
    lines[#lines+1] = ""
    append(string.rep("─", width), "WinSeparator")
  end
  local function label(item)
    if not item then return "" end
    return item.label or item.desc or "Prefix"
  end
  local function append_action(text, space, more)
    append(fit(text, space - 1))
    append(more and "›" or " ", more and "Comment" or nil)
  end
  view.keys = {}
  for _, row in ipairs(view.rows) do
    if #lines > 0 then divider() end
    for i = 0, 4 do
      lines[#lines+1] = ""
      for _, pos in ipairs({ i, i+5 }) do
        local base = vim.fn.strcharpart(row, pos, 1)
        local name = mappings.key(base, "Base", view.shift)
        local key = mappings.key(base, modifier, view.shift)
        local item = choices[key]
        used[mappings.key(base, modifier, not view.shift)] = true
        used[key], view.keys[base], view.keys[name] = true, key, key
        append(" " .. name .. " ", item and "Special" or "Comment")
        append_action(label(item), cell - 3, item and item.more)
      end
    end
  end
  local extras = {}
  for key, item in pairs(choices) do
    local name = vim.fn.keytrans(key)
    local mod = name:match("^<([CM])%-")
    local belongs = (modifier == "Ctrl" and mod == "C") or (modifier == "Meta" and mod == "M")
      or (modifier == "Base" and not mod) or modifier == "Leader" or view.path ~= ""
    if belongs and not used[key] and (key ~= (vim.g.mapleader or "\\") or item.desc or prefix ~= "") then
      extras[#extras+1] = { text = name:gsub("^<(.*)>$", "%1") .. " " .. label(item), more = item.more }
    end
  end
  table.sort(extras, function(a, b) return a.text < b.text end)
  if #extras > 0 then
    divider()
    local count = math.ceil(#extras / 4)
    view.pages = count
    view.page = (view.page - 1) % count + 1
    for i = (view.page-1)*4+1, math.min(#extras, view.page*4), 2 do
      lines[#lines+1] = ""
      for pos = i, i+1 do
        local extra = extras[pos]
        if extra and extra.more then
          append_action(" " .. extra.text, cell, true)
        else
          append(fit(extra and " " .. extra.text or "", cell))
        end
      end
    end
  else
    view.pages = 1
  end
  local shortcuts = view.pages > 1 and "PgDn " .. view.page .. "/" .. view.pages .. "  Esc" or "Esc close"
  local footer = view.detail or ("› Chord  Tab layer  F2 shift  " .. shortcuts)
  local config = { relative = "editor", anchor = "SE", row = vim.o.lines - vim.o.cmdheight,
    col = vim.o.columns, width = width, height = math.min(#lines, vim.o.lines - vim.o.cmdheight - 2),
    border = "rounded", style = "minimal", zindex = 240, focusable = not view.auto,
    title = header(view, width), footer = view.auto and "" or vim.trim(fit(footer, width)) }
  vim.bo[view.buf].modifiable = true
  api.nvim_buf_set_lines(view.buf, 0, -1, false, lines)
  vim.bo[view.buf].modifiable = false
  api.nvim_buf_clear_namespace(view.buf, ns, 0, -1)
  for _, mark in ipairs(marks) do
    api.nvim_buf_set_extmark(view.buf, ns, mark[1], mark[2], { end_col = mark[3], hl_group = mark[4] })
  end
  if view.win then
    api.nvim_win_set_config(view.win, config)
  else
    config.noautocmd = true
    view.win = api.nvim_open_win(view.buf, not view.auto, config)
    vim.wo[view.win].wrap = false
  end
  api.nvim_win_set_cursor(view.win, { 1, 0 })
end

function M.close(view)
  if view and view.win and api.nvim_win_is_valid(view.win) then api.nvim_win_close(view.win, true) end
end

function M.open(opts)
  local view = { buf = api.nvim_create_buf(false, true), rows = opts.rows, maps = opts.maps,
    auto = opts.auto, shift = opts.shift, layer = opts.layer or 1, path = opts.path or "", page = 1, mode = opts.mode, history = {} }
  vim.bo[view.buf].bufhidden = "wipe"
  vim.bo[view.buf].filetype = "Keyhelp"
  draw(view)
  if not view.win then api.nvim_buf_delete(view.buf, { force = true }) return end
  if view.auto then return view end
  local function map(key, action)
    vim.keymap.set("n", key, function()
      view.detail = nil
      action()
      if api.nvim_win_is_valid(view.win) then draw(view) end
    end, { buffer = view.buf, nowait = true, silent = true })
  end
  local function cycle(step)
    view.layer = (view.layer - 1 + step) % #layers + 1
    view.path, view.history, view.page = "", {}, 1
  end
  for base in pairs(view.keys) do
    local function inspect(shifted)
      local key = view.keys[base]
      if shifted and not view.shift then
        key = mappings.key(base, view.path == "" and layers[view.layer] or "Base", true)
      end
      local prefix = layer_prefix(view) .. view.path
      local item = mappings.children(view.maps, prefix)[key]
      if item and item.more then
        table.insert(view.history, view.path)
        view.path, view.page = view.path .. key, 1
      end
      view.detail = item and item.desc
    end
    map(base, inspect)
    local shifted = mappings.key(base, "Base", true)
    if shifted ~= base then map(shifted, function() inspect(true) end) end
  end
  map("<Tab>", function() cycle(1) end)
  map("<S-Tab>", function() cycle(-1) end)
  map("<F2>", function() view.shift = not view.shift end)
  map("<BS>", function() view.path = table.remove(view.history) or "" end)
  map("<PageDown>", function() view.page = view.page + 1 end)
  map("<PageUp>", function() view.page = view.page - 1 end)
  for _, key in ipairs({ "?", "<Esc>" }) do map(key, function() M.close(view) end) end
  local cleanup = api.nvim_create_autocmd("WinClosed", { pattern = tostring(opts.source), once = true,
    callback = function() M.close(view) end })
  api.nvim_create_autocmd("BufWipeout", { buffer = view.buf, once = true,
    callback = function() pcall(api.nvim_del_autocmd, cleanup) end })
  return view
end

return M
