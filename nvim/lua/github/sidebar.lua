-- The main document owns every edit and its native coordinates. The split
-- projects the same fields without creating a second editable document.
local M = {}
local namespace = vim.api.nvim_create_namespace("GithubSidebar")
local keymaps = require("forge.shared.keymaps")
local specs = require("forge.shared.command_specs")

local function visible(window, buffer)
  return window and vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == buffer
end

local function restore(side)
  if vim.api.nvim_buf_is_loaded(side.source) then
    vim.api.nvim_buf_clear_namespace(side.source, namespace, 0, -1)
  end
  if vim.api.nvim_win_is_valid(side.main) and vim.wo[side.main].fillchars == side.fillchars then
    vim.wo[side.main].fillchars = side.previous_fillchars
  end
end

function M.close(document)
  local side = document.sidebar
  if not side then return end
  document.sidebar = nil
  restore(side)
  if visible(side.window, side.buffer) then vim.api.nvim_win_close(side.window, true) end
end

local function open(document, width)
  local main = document.window
  local buffer = vim.api.nvim_create_buf(false, true)
  local side = { source = document.replica.buffer, buffer = buffer, fields = {}, main = main }
  local options = vim.bo[buffer]
  options.buftype, options.bufhidden, options.filetype = "acwrite", "wipe", "ForgeGithubSidebar"
  options.modifiable = false
  vim.api.nvim_buf_set_name(buffer, "GithubSidebar://" .. buffer)
  local window = vim.api.nvim_open_win(buffer, false, { split = "right", win = main, width = width })
  side.window = window
  document.sidebar = side
  side.previous_fillchars = vim.wo[main].fillchars
  vim.api.nvim_win_call(main, function() vim.opt_local.fillchars:append({ vert = " " }) end)
  side.fillchars = vim.wo[main].fillchars
  local view = vim.wo[window]
  view.number, view.relativenumber, view.signcolumn, view.foldcolumn = false, false, "no", "0"
  view.winfixbuf, view.winfixwidth, view.wrap, view.linebreak = true, true, true, true
  view.statuscolumn, view.foldenable = "", false
  local actions = document.field_actions
  local function in_main(action)
    return function()
      if visible(main, side.source) then
        vim.api.nvim_set_current_win(main)
        action()
      end
    end
  end
  local function save()
    if visible(main, side.source) then vim.api.nvim_win_call(main, actions.sync) end
  end
  vim.api.nvim_create_autocmd("BufWriteCmd", { buffer = buffer, callback = save })
  vim.api.nvim_create_autocmd("BufWipeout", { buffer = buffer, callback = function()
    if document.sidebar == side then
      document.sidebar = nil
      restore(side)
    end
  end })
  keymaps.bind_commands(buffer, "github", specs.view_specs.github, {
    choose = function() require("github.field_editor").pick(document) end,
    next_field = actions.next_field, previous_field = actions.previous_field,
    sync = not document.mode and save or nil, refresh = in_main(actions.refresh), close = in_main(actions.close),
    browse = in_main(actions.browse), review = actions.review and in_main(actions.review), help = actions.help,
  })
  if document.mode then
    keymaps.bind_commands(buffer, "review", specs.specs, { sync = save }, { view = "pr" })
  end
  return side
end

function M.field(id)
  local region = id:match("^region:(.+)$")
  local label = id:match("^overview:(.+)$") or id:match("^issue:(.+)$") or region
  if label == "metadata" then label = "Repo" end
  return { label = label and label:gsub("^%l", string.upper) or "", region = region }
end

function M.width(width)
  local target = math.min(24, math.floor(width / 5))
  return width - target - 1 >= 60 and target or 0
end

local function render(side, header, state)
  local rows, fields = {}, {}
  local source = vim.api.nvim_buf_get_lines(side.source, 0, #header, false)
  for index, item in ipairs(header) do
    if index > 1 then
      local anchor = state and item.region and state.native.anchor[item.region]
      local column = anchor and anchor.start.column or item.column or 0
      local text = (source[index] or ""):sub(column + 1)
      local label = item.label
      if #rows > 0 then rows[#rows + 1] = "" end
      local field = { row = #rows + 1, source = index - 1, region = item.region, project = item.project,
        dirty = item.dirty or anchor and state.region[item.region].pending ~= nil }
      rows[#rows + 1] = label
      fields[#rows] = field
      rows[#rows + 1] = text ~= "" and text or "None"
      fields[#rows] = field
    end
  end
  if not vim.deep_equal(side.rows, rows) or not vim.deep_equal(side.fields, fields) then
    local buffer = side.buffer
    local cursor = vim.api.nvim_win_get_cursor(side.window)
    local previous = side.fields[cursor[1]]
    side.fields, side.rows = fields, rows
    vim.bo[buffer].modifiable = true
    vim.api.nvim_buf_set_lines(buffer, 0, -1, false, rows)
    vim.bo[buffer].modifiable, vim.bo[buffer].modified = false, false
    vim.api.nvim_buf_clear_namespace(buffer, namespace, 0, -1)
    for line, field in pairs(fields) do
      if field.row == line then
        vim.api.nvim_buf_set_extmark(buffer, namespace, line - 1, 0, {
          end_col = #rows[line], hl_group = field.dirty and "DiagnosticWarn" or "Title",
        })
        if previous and (field.project and field.project == previous.project
          or field.region and field.region == previous.region) then
          cursor[1] = line + cursor[1] - previous.row
        end
      end
    end
    cursor[1] = math.max(1, math.min(cursor[1], #rows))
    vim.api.nvim_win_set_cursor(side.window, cursor)
  end
  vim.api.nvim_buf_clear_namespace(side.source, namespace, 0, -1)
  side.last = #source
  for row = 1, side.last - 1 do
    vim.api.nvim_buf_set_extmark(side.source, namespace, row, 0, { conceal_lines = "" })
  end
end

-- Picker snapshots have no editable document or project requests.
function M.preview(window, replica)
  local side = { window = window, buffer = vim.api.nvim_win_get_buf(window), source = replica.buffer, fields = {} }
  local header = {}
  for index = 0, replica.sequence:count() - 1 do
    local node = replica.sequence:at(index)
    local item = M.field(node.id)
    if item.label == "" or item.region == "body" then break end
    local region = (node.entry.metadata.editable_region or {})[1]
    item.column = region and region.range.start.column
    header[#header + 1] = item
    if item.label == "Activity" then break end
  end
  render(side, header, nil)
end

function M.refresh(document)
  local main, side = document.window, document.sidebar
  if not document.active or document.hidden or document.mode == "batched" or not document.header
    or not document.field_actions or not visible(main, document.replica.buffer) then return M.close(document) end
  if side and (side.main ~= main or not visible(side.window, side.buffer)) then
    M.close(document)
    side = nil
  end
  local width = vim.api.nvim_win_get_width(main) + (side and vim.api.nvim_win_get_width(side.window) + 1 or 0)
  -- Smaller windows keep the fields inline so the thread stays readable.
  local target = document.mode == "overview" and math.max(1, math.min(24, math.floor(width / 5))) or M.width(width)
  if target == 0 then return M.close(document) end
  side = side or open(document, target)
  vim.wo[side.window].winbar = vim.wo[main].winbar ~= "" and "%#Normal# " or ""
  if vim.api.nvim_win_get_width(side.window) ~= target then vim.api.nvim_win_set_width(side.window, target) end
  render(side, document.header, document.replica.editable)
end

function M.schedule(document)
  if document.sidebar_pending then return end
  document.sidebar_pending = true
  vim.schedule(function()
    document.sidebar_pending = nil
    M.refresh(document)
  end)
end

function M.attach(document, group)
  local buffer = document.replica.buffer
  vim.api.nvim_create_autocmd({ "WinResized", "VimResized" }, {
    group = group, callback = function() M.schedule(document) end,
  })
  vim.api.nvim_create_autocmd({ "BufWinEnter", "BufWinLeave" }, {
    group = group, buffer = buffer, callback = function() M.schedule(document) end,
  })
  vim.api.nvim_create_autocmd("CursorMoved", { group = group, buffer = buffer, callback = function()
    local side = document.sidebar
    if not side or not side.last or vim.api.nvim_get_current_win() ~= side.main then return end
    local line = vim.fn.line(".")
    if line > 1 and line <= side.last then
      line = side.previous and side.previous > side.last and 1 or math.min(side.last + 1, vim.api.nvim_buf_line_count(buffer))
      vim.api.nvim_win_set_cursor(side.main, { line, 0 })
    end
    side.previous = line
  end })
end

return M
