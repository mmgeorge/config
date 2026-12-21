local api = vim.api
local mappings = require("keyhelp.mappings")
local M = {}
local ns = api.nvim_create_namespace("keyhelp")
local layers = { "Base", "Leader", "Ctrl", "Meta", "Spc" }
local modes = { n = "Normal", i = "Insert", x = "Visual", o = "Op-Pend" }
local next_mode = { n = "i", i = "x", x = "o", o = "n" }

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
  local mode = " " .. modes[view.mode] .. " "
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

local function keyboard(view, width)
  local layer = layers[view.layer]
  local prefix = layer_prefix(view) .. view.path
  local modifier = view.path == "" and layer or "Base"
  local choices = mappings.children(view.maps, prefix)
  local cell = math.floor(width / 2)
  local lines, marks = {}, {}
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
        view.keys[base], view.keys[name] = key, key
        append(" " .. name .. " ", item and "Special" or "Comment")
        append_action(label(item), cell - 3, item and item.more)
      end
    end
  end
  return lines, marks
end

local function special_keys(view, width, height)
  local lines = {}
  local cell = math.floor(width / 2)
  local per_page = 2 * math.min(height, 17)
  local pages = math.max(1, math.ceil(#view.special / per_page))
  view.page = (view.page - 1) % pages + 1
  local first = (view.page - 1) * per_page + 1
  for i = first, math.min(first + per_page - 1, #view.special), 2 do
    lines[#lines+1] = fit(" " .. view.special[i], cell) .. fit(" " .. (view.special[i+1] or ""), cell)
  end
  if #lines == 0 then lines[1] = " No special keys" end
  return lines, {}
end

local function draw(view)
  local width = math.min(40, vim.o.columns - 2)
  local height = vim.o.lines - vim.o.cmdheight - 2
  if width < 12 or vim.o.lines < 6 then return end
  local render = layers[view.layer] == "Spc" and special_keys or keyboard
  local lines, marks = render(view, width, height)
  local config = { relative = "editor", anchor = "SE", row = vim.o.lines - vim.o.cmdheight,
    col = vim.o.columns, width = width, height = math.min(#lines, height),
    border = "rounded", style = "minimal", zindex = 240, focusable = not view.auto,
    title = header(view, width) }
  if not view.auto then config.footer = " Tab Mode    ← → Layer " end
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
  local maps, special = mappings.split_layout(opts.maps, opts.rows)
  local view = { buf = api.nvim_create_buf(false, true), rows = opts.rows, maps = maps, special = special,
    auto = opts.auto, shift = opts.shift, layer = opts.layer or 1, path = opts.path or "", page = 1, mode = opts.mode, history = {} }
  vim.bo[view.buf].bufhidden = "wipe"
  vim.bo[view.buf].filetype = "Keyhelp"
  draw(view)
  if not view.win then api.nvim_buf_delete(view.buf, { force = true }) return end
  if view.auto then return view end
  local function map(key, action)
    vim.keymap.set("n", key, function()
      action()
      if api.nvim_win_is_valid(view.win) then draw(view) end
    end, { buffer = view.buf, nowait = true, silent = true })
  end
  local function select_layer(layer)
    view.layer = layer
    view.path, view.history, view.page = "", {}, 1
  end
  for base in pairs(view.keys) do
    local function follow_prefix(shifted)
      if layers[view.layer] == "Spc" then return end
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
    end
    map(base, follow_prefix)
    local shifted = mappings.key(base, "Base", true)
    if shifted ~= base then map(shifted, function() follow_prefix(true) end) end
  end
  map("<Tab>", function()
    view.mode = next_mode[view.mode]
    local bindings = mappings.collect(opts.source_buf, view.mode, opts.labels)
    view.maps, view.special = mappings.split_layout(bindings, view.rows)
    select_layer(view.layer)
  end)
  map("<Left>", function() select_layer((view.layer - 2) % #layers + 1) end)
  map("<Right>", function() select_layer(view.layer % #layers + 1) end)
  map("<Space>", function() select_layer(2) end)
  map("<F2>", function()
    if layers[view.layer] ~= "Spc" then view.shift = not view.shift end
  end)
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
