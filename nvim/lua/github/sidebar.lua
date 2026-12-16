-- The main document owns every edit and its native coordinates. The split
-- projects the same fields without creating a second editable document.
local M = {}
local namespace = vim.api.nvim_create_namespace("GithubSidebar")
local keymaps = require("forge.shared.keymaps")
local specs = require("forge.shared.command_specs")

local function visible(window, buffer)
  return window and vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == buffer
end

local function hidden(header, line, split)
  return line > 1 and header[line] and (split or header[line].hidden)
end

-- Retain source coordinates and the PR author used by the reviewer picker.
local function conceal(buffer, header, split)
  if not vim.api.nvim_buf_is_loaded(buffer) then return end
  vim.api.nvim_buf_clear_namespace(buffer, namespace, 0, -1)
  if not header then return end
  for line = 2, math.min(#header, vim.api.nvim_buf_line_count(buffer)) do
    if hidden(header, line, split) then
      vim.api.nvim_buf_set_extmark(buffer, namespace, line - 1, 0, { conceal_lines = "" })
    end
  end
end

local function restore(document, side)
  conceal(side.source, document.header, false)
  if vim.api.nvim_win_is_valid(side.main) and vim.wo[side.main].fillchars == side.fillchars then
    vim.wo[side.main].fillchars = side.previous_fillchars
  end
end

function M.close(document)
  local side = document.sidebar
  if not side then return end
  document.sidebar = nil
  restore(document, side)
  if visible(side.window, side.buffer) then vim.api.nvim_win_close(side.window, true) end
end

local function configure(window)
  local view = vim.wo[window]
  view.number, view.relativenumber, view.signcolumn, view.foldcolumn = false, false, "no", "0"
  view.wrap, view.linebreak = true, true
  view.statuscolumn, view.foldenable = "", false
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
  configure(window)
  vim.wo[window].winfixbuf, vim.wo[window].winfixwidth = true, true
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
      restore(document, side)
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
  if id == "issue:metadata" or id == "issue:author" or id == "overview:Repo" or id == "overview:Author" then
    return { hidden = true }
  end
  local region = id:match("^region:(.+)$")
  local label = id:match("^overview:(.+)$") or id:match("^issue:(.+)$") or region
  return { label = label and label:gsub("^%l", string.upper) or "", region = region }
end

function M.width(width)
  local target = math.min(24, math.floor(width / 5))
  return width - target - 1 >= 60 and target or 0
end

local function render(side, header, state, unsynced)
  local rows, fields = {}, {}
  local source = vim.api.nvim_buf_get_lines(side.source, 0, #header, false)
  for index, item in ipairs(header) do
    if index > 1 and not item.hidden then
      local anchor = state and item.region and state.native.anchor[item.region]
      local column = anchor and anchor.start.column or item.column or 0
      local text = (source[index] or ""):sub(column + 1)
      local label = item.label
      if #rows > 0 then rows[#rows + 1] = "" end
      local field = { row = #rows + 1, source = index - 1, region = item.region, project = item.project,
        dirty = item.dirty or unsynced and unsynced[item.region] or anchor and state.region[item.region].pending ~= nil }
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
          virt_text = field.dirty and { { " *", "DiagnosticWarn" } } or nil,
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
  conceal(side.source, header, true)
end

---The picker owns the float and reuses it across selections.
function M.preview(document, window)
  configure(window)
  local buffer = vim.api.nvim_win_get_buf(window)
  vim.bo[buffer].filetype = "ForgeGithubSidebarPreview"
  document.preview_sidebar = { window = window, buffer = buffer, source = document.replica.buffer, fields = {} }
end

function M.refresh(document)
  local main, side = document.window, document.sidebar
  if document.preview_sidebar then
    side = document.preview_sidebar
    if document.active and visible(main, side.source) and visible(side.window, side.buffer) then
      render(side, document.header or {}, nil)
    end
    return
  end
  if not document.active or document.hidden or not visible(main, document.replica.buffer) then return M.close(document) end
  if side and (side.main ~= main or not visible(side.window, side.buffer)) then
    M.close(document)
    side = nil
  end
  local width = vim.api.nvim_win_get_width(main) + (side and vim.api.nvim_win_get_width(side.window) + 1 or 0)
  -- Smaller windows keep the fields inline so the thread stays readable.
  local target = document.field_actions and document.header and document.mode ~= "batched" and M.width(width) or 0
  if target == 0 then
    if side then return M.close(document) end
    return conceal(document.replica.buffer, document.header, false)
  end
  side = side or open(document, target)
  vim.wo[side.window].winbar = vim.wo[main].winbar ~= "" and "%#Normal# " or ""
  if vim.api.nvim_win_get_width(side.window) ~= target then vim.api.nvim_win_set_width(side.window, target) end
  render(side, document.header, document.replica.editable, document.unsynced)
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
  local previous
  vim.api.nvim_create_autocmd("CursorMoved", { group = group, buffer = buffer, callback = function()
    local header = document.header
    if not header or vim.api.nvim_get_current_win() ~= document.window then return end
    local line = vim.fn.line(".")
    local split = document.sidebar ~= nil
    if hidden(header, line, split) then
      local direction = previous and previous > line and -1 or 1
      repeat line = line + direction until not hidden(header, line, split)
      line = math.min(line, vim.api.nvim_buf_line_count(buffer))
      vim.api.nvim_win_set_cursor(document.window, { line, 0 })
    end
    previous = line
  end })
end

return M
