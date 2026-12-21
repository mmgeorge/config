local api = vim.api
local mappings = require("keyhelp.mappings")
local M = {}
local ns = api.nvim_create_namespace("keyhelp")
local modes = { n = "Normal", i = "Insert", x = "Visual", o = "Op-Pend" }
local next_mode = { n = "i", i = "x", x = "o", o = "n" }
local bottom_border = { "─", "─", "─", " ", " ", " ", " ", " " }

local function fit(text, width)
  text = text:gsub("%s+", " ")
  local size = vim.fn.strdisplaywidth(text)
  if size <= width then return text .. string.rep(" ", width - size) end
  text = vim.fn.strcharpart(text, 0, width - 1)
  while vim.fn.strdisplaywidth(text) >= width do text = vim.fn.strcharpart(text, 0, vim.fn.strchars(text) - 1) end
  return text .. "…" .. string.rep(" ", width - 1 - vim.fn.strdisplaywidth(text))
end

local function layer_prefix(view)
  if view.layer == "Leader" then return vim.keycode("<Leader>") end
  if view.layer == "Local" then return vim.keycode("<LocalLeader>") end
  return ""
end

local function layer_maps(view)
  if view.layer == "Local" then return view.local_maps end
  return view.maps
end

local function load_layers(view, bindings)
  view.maps, view.special, view.local_maps = mappings.split_layout(bindings, view.rows)
  local layers = { "Base", "Leader" }
  if next(view.local_maps) or view.special.local_leader then layers[#layers+1] = "Local" end
  layers[#layers+1] = "Ctrl"
  layers[#layers+1] = "Meta"
  if #view.special > 0 then layers[#layers+1] = "Spc" end
  view.layers = layers
  if not vim.tbl_contains(layers, view.layer) then view.layer = "Base" end
end

local function append_chord(title, view, available)
  local path = view.path
  local shift = view.shift and view.layer ~= "Spc" and "⇧ " or ""
  local remaining = available - #view.layer - vim.fn.strdisplaywidth(shift)
  while path ~= "" do
    local key = mappings.first_key(path)
    local name = vim.fn.keytrans(key) .. " "
    local size = 2 + vim.fn.strdisplaywidth(name)
    if size > remaining then
      if remaining >= 2 then title[#title+1] = { "… ", "KeyhelpHint" } end
      break
    end
    title[#title+1] = { "› ", "KeyhelpHint" }
    title[#title+1] = { name, "KeyhelpKey" }
    remaining = remaining - size
    path = path:sub(#key + 1)
  end
  if shift ~= "" and available >= #view.layer + vim.fn.strdisplaywidth(shift) then
    title[#title+1] = { shift, "KeyhelpKey" }
  end
end

local function header(view, width)
  local bottom = view.dock == "bottom"
  local mode = (bottom and "  " or " ") .. modes[view.mode] .. " "
  local selected = bottom and "KeyhelpSelected" or "Visual"
  local hint = bottom and "KeyhelpHint" or "Comment"
  local available = width - #mode
  local spaced_width = #table.concat(view.layers, "  ") + 2
  local spacing = spaced_width <= available and "  " or " "
  local padding = spacing == "  " and " " or ""
  local tabs = table.concat(view.layers, spacing)
  local tab_width = #tabs + 2 * #padding
  local title = { { mode, bottom and "KeyhelpSection" or "FloatTitle" } }
  if bottom then
    append_chord(title, view, available)
    for i = 2, #title do available = available - vim.fn.strdisplaywidth(title[i][1]) end
  end
  if tab_width > available then
    local active = vim.trim(fit(view.layer, available))
    title[#title+1] = { string.rep("─", available - vim.fn.strdisplaywidth(active)), "FloatBorder" }
    title[#title+1] = { active, selected }
    return title
  end
  if available > tab_width then
    title[#title+1] = { string.rep("─", available - tab_width), "FloatBorder" }
  end
  for i, name in ipairs(view.layers) do
    local leading = i == 1 and padding or spacing
    local trailing = i == #view.layers and padding or ""
    title[#title+1] = { leading .. name .. trailing, view.layer == name and selected or hint }
  end
  return title
end

local function column_widths(dock, width)
  if dock == "bottom-right" then
    local cell = math.floor(width / 2)
    return { cell, width - cell }
  end
  local cell = math.floor(width / 3)
  local extra = width % 3
  return { cell + math.min(extra, 1), cell + math.max(extra - 1, 0), cell }
end

local function keyboard(view, widths)
  local bottom = view.dock == "bottom"
  local hint = bottom and "KeyhelpHint" or "Comment"
  local key_group = bottom and "KeyhelpKey" or "Special"
  local layer = view.layer
  local prefix = layer_prefix(view) .. view.path
  local modifier = view.path == "" and layer or "Base"
  local choices = mappings.children(layer_maps(view), prefix)
  local lines, marks = {}, {}
  local function append(value, group)
    local col = #lines[#lines]
    lines[#lines] = lines[#lines] .. value
    if group then marks[#marks+1] = { #lines-1, col, col+#value, group } end
  end
  if not bottom and (view.shift or view.path ~= "") then
    lines[1] = ""
    if view.shift then append(" ⇧", key_group) end
    if view.path ~= "" then append(" › " .. vim.fn.keytrans(view.path), "Title") end
  end
  local function divider()
    if #lines == 0 then return end
    lines[#lines+1] = ""
    if not bottom then append(string.rep("─", widths[1] + widths[2]), "WinSeparator") end
  end
  local function label(item)
    if not item then return "" end
    return item.label or item.desc or "Prefix"
  end
  local function append_key(row, pos, column)
    local base = vim.fn.strcharpart(row, pos, 1)
    local name = mappings.key(base, "Base", view.shift)
    local key = mappings.key(base, modifier, view.shift)
    local item = choices[key]
    view.keys[base], view.keys[name] = key, key
    local padding = bottom and widths[column] >= 7 and "  " or " "
    append(padding .. name .. padding, item and key_group or hint)
    append(fit(label(item), widths[column] - 2 * #padding - 2))
    append(item and item.more and "›" or " ", item and item.more and hint or nil)
  end
  view.keys = {}
  if view.dock == "bottom" then
    for pos = 0, 9 do
      if pos == 0 or pos == 5 then divider() end
      lines[#lines+1] = ""
      for column, row in ipairs(view.rows) do append_key(row, pos, column) end
    end
  else
    for _, row in ipairs(view.rows) do
      divider()
      for pos = 0, 4 do
        lines[#lines+1] = ""
        append_key(row, pos, 1)
        append_key(row, pos + 5, 2)
      end
    end
  end
  return lines, marks
end

local function special_keys(view, widths, height, entries)
  local lines, marks = {}, {}
  local bottom = view.dock == "bottom"
  local per_page = #widths * math.min(height, view.dock == "bottom" and 11 or 17)
  local pages = math.max(1, math.ceil(#entries / per_page))
  local page = (view.page - 1) % pages + 1
  if not view.auto then view.page = page end
  local first = (page - 1) * per_page + 1
  for i = first, math.min(first + per_page - 1, #entries), #widths do
    local line = ""
    for column, width in ipairs(widths) do
      local item = entries[i+column-1]
      if bottom and item then
        local size = math.min(width - 2, vim.fn.strdisplaywidth(item.key))
        local key = fit(item.key, size)
        marks[#marks+1] = { #lines, #line + 2, #line + 2 + #key, "KeyhelpKey" }
        line = line .. "  " .. key
        local remaining = width - size - 2
        if remaining > 2 then
          line = line .. "  " .. fit(item.label, remaining - 2)
        else
          line = line .. string.rep(" ", remaining)
        end
      else
        line = line .. fit(item and " " .. item.key .. " " .. item.label or "", width)
      end
    end
    lines[#lines+1] = line
  end
  if #lines == 0 then lines[1] = " No special keys" end
  return lines, marks
end

local function render_body(view, widths, height)
  if view.layer == "Spc" then return special_keys(view, widths, height, view.special) end
  if not view.auto then return keyboard(view, widths) end
  local prefix = layer_prefix(view) .. view.path
  local extra = {}
  for _, item in ipairs(view.special) do
    if #item.sequence > #prefix and vim.startswith(item.sequence, prefix) then extra[#extra+1] = item end
  end
  if #extra > 0 and not next(mappings.children(layer_maps(view), prefix)) then
    return special_keys(view, widths, height, extra)
  end
  local lines, marks = keyboard(view, widths)
  if #extra > 0 and height > #lines then
    local more_lines, more_marks = special_keys(view, widths, height - #lines, extra)
    for _, mark in ipairs(more_marks) do
      mark[1] = mark[1] + #lines
      marks[#marks+1] = mark
    end
    vim.list_extend(lines, more_lines)
  end
  return lines, marks
end

local function draw(view)
  local width = vim.o.columns - 2
  if view.dock == "bottom-right" then width = math.min(40, width) end
  local height = vim.o.lines - vim.o.cmdheight - 2
  if width < (view.dock == "bottom" and 17 or 12) or height < 1 then return end
  local bottom = view.dock == "bottom"
  local lines, marks = render_body(view, column_widths(view.dock, width), bottom and math.max(1, height - 2) or height)
  if bottom and height >= #lines + 2 then
    table.insert(lines, 1, "")
    lines[#lines+1] = ""
    for _, mark in ipairs(marks) do mark[1] = mark[1] + 1 end
  end
  local config = { relative = "editor", anchor = "SE", row = vim.o.lines - vim.o.cmdheight,
    col = vim.o.columns, width = width, height = math.min(#lines, height),
    border = bottom and bottom_border or "rounded", style = "minimal", zindex = 240, focusable = not view.auto,
    title = header(view, width) }
  if not view.auto then
    local footer = " Tab Mode    ← → Layer "
    config.footer = bottom and { { footer, "KeyhelpHint" } } or footer
  end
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
  local view = { buf = api.nvim_create_buf(false, true), rows = opts.rows, dock = opts.dock,
    auto = opts.auto, shift = opts.shift, layer = opts.layer or "Base", path = opts.path or "", page = 1,
    mode = opts.mode, history = {} }
  load_layers(view, opts.maps)
  vim.bo[view.buf].bufhidden = "wipe"
  vim.bo[view.buf].filetype = "Keyhelp"
  draw(view)
  if not view.win then api.nvim_buf_delete(view.buf, { force = true }) return end
  local resize = api.nvim_create_autocmd("VimResized", { callback = function() draw(view) end })
  api.nvim_create_autocmd("BufWipeout", { buffer = view.buf, once = true,
    callback = function() api.nvim_del_autocmd(resize) end })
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
  local function cycle_layer(step)
    local index = vim.fn.index(view.layers, view.layer)
    select_layer(view.layers[(index + step) % #view.layers + 1])
  end
  for base in pairs(view.keys) do
    local function follow_prefix(shifted)
      if view.layer == "Spc" then return end
      local key = view.keys[base]
      if shifted and not view.shift then
        key = mappings.key(base, view.path == "" and view.layer or "Base", true)
      end
      local prefix = layer_prefix(view) .. view.path
      local item = mappings.children(layer_maps(view), prefix)[key]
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
    load_layers(view, bindings)
    select_layer(view.layer)
  end)
  map("<Left>", function() cycle_layer(-1) end)
  map("<Right>", function() cycle_layer(1) end)
  map("<Space>", function() select_layer("Leader") end)
  map("<F2>", function()
    if view.layer ~= "Spc" then view.shift = not view.shift end
  end)
  local function go_back()
    view.path = table.remove(view.history) or ""
  end
  map("<BS>", go_back)
  map("<Esc>", function()
    if #view.history == 0 then return M.close(view) end
    go_back()
  end)
  map("<PageDown>", function() view.page = view.page + 1 end)
  map("<PageUp>", function() view.page = view.page - 1 end)
  map("?", function() M.close(view) end)
  local cleanup = api.nvim_create_autocmd("WinClosed", { pattern = tostring(opts.source), once = true,
    callback = function() M.close(view) end })
  api.nvim_create_autocmd("BufWipeout", { buffer = view.buf, once = true,
    callback = function() pcall(api.nvim_del_autocmd, cleanup) end })
  return view
end

return M
