local M = {}
local notifications = require("forge.infra.notifications")
local session = require("forge.session")
local namespace = vim.api.nvim_create_namespace("ForgeSelectionMenu")
local press, drag, release, move = vim.keycode("<LeftMouse>"), vim.keycode("<LeftDrag>"),
  vim.keycode("<LeftRelease>"), vim.keycode("<MouseMove>")
local quote, explain = " Quote ", " Explain "

---@class ForgeSelectionMenu
---@field window integer
---@field buffer integer
---@field row integer
---@field column integer
---@field width integer
---@field source integer
---@field anchor integer[]
---@field cursor integer[]
---@field destination string
---@field transcript boolean
---@field track_mouse boolean
---@field hover? string
---@field pressed? string

---@type ForgeSelectionMenu?
local menu
local dragging = false

local function clear()
  local current = menu
  if not current then return end
  menu = nil
  if not current.track_mouse then vim.o.mousemoveevent = false end
end

local function close()
  local current = menu
  if not current then return end
  clear()
  if vim.api.nvim_win_is_valid(current.window) then vim.api.nvim_win_close(current.window, true) end
end

---@return string? destination
---@return boolean transcript
local function target()
  local state = session.selected_harness()
  if state.transcript_buf == vim.api.nvim_get_current_buf() then
    return state.session and state.session.id, true
  end
  if vim.bo.buftype == "" then return session.active_session_id(), false end
  return nil, false
end

---@param current ForgeSelectionMenu
local function unchanged(current)
  local destination, transcript = target()
  return destination == current.destination and transcript == current.transcript
    and current.source == vim.api.nvim_get_current_win() and vim.fn.mode() == "v"
    and vim.deep_equal(current.anchor, vim.fn.getpos("v")) and vim.deep_equal(current.cursor, vim.fn.getpos("."))
end

---@param current ForgeSelectionMenu
---@param action string
local function activate(current, action)
  if not unchanged(current) then return end
  local controller = require("forge.views.harness.controller")
  local editor = require("forge.views.harness.editor_prompt")
  if action == "quote" then
    if current.transcript then controller.quote_selection() else editor.prefill() end
    return
  end

  local state = current.transcript and session.selected_harness() or session.harness_by_id[current.destination]
  if not state or not state.session or state.session.id ~= current.destination then return end
  local document = require("forge.document_commands")
  local lines, source
  if current.transcript then
    lines = document.selection_lines(state.presentation and state.presentation.transcript)
  else
    lines, source = editor.selection(vim.api.nvim_get_current_buf())
  end
  local question = { "Explain the following selection in context.", "" }
  vim.list_extend(question, source or {})
  vim.list_extend(question, document.quote_lines(lines))
  vim.cmd("normal! " .. vim.keycode("<Esc>"))
  controller.with_state(state, function()
    controller.fork_session(nil, { aside_prompt = { text = table.concat(question, "\n"), attachments = {} } })
  end)
end

local function show()
  if menu or vim.fn.mode() ~= "v" then return end
  local destination, transcript = target()
  if not destination then return end
  local state = transcript and session.selected_harness() or session.harness_by_id[destination]
  local aside = state and require("forge.views.harness.session_fork").supported(state.capability)
  local label = aside and quote .. explain or quote
  local width = vim.fn.strdisplaywidth(label)
  if width + 2 > vim.o.columns then return end

  local window = vim.api.nvim_get_current_win()
  local anchor, cursor = vim.fn.getpos("v"), vim.fn.getpos(".")
  local start = vim.fn.screenpos(window, anchor[2], anchor[3])
  local finish = vim.fn.screenpos(window, cursor[2], cursor[3])
  if finish.row == 0 then return end
  if start.row == 0 then start = finish end
  -- Float coordinates include the border and start at zero. Mouse positions start at one.
  local row = math.min(start.row, finish.row) - 4
  if row < 0 then row = math.max(start.row, finish.row) end
  -- A selection spanning the screen leaves no free side. Keep the release end visible.
  if row + 3 > vim.o.lines - vim.o.cmdheight then
    row = finish.row > 3 and finish.row - 4 or finish.row
  end
  local center = math.floor((start.col + finish.col) / 2)
  local column = math.max(0, math.min(vim.o.columns - width - 2, center - 2 - math.floor(width / 2)))
  local buffer = vim.api.nvim_create_buf(false, true)
  vim.bo[buffer].bufhidden = "wipe"
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { label })
  vim.bo[buffer].modifiable = false
  local float = vim.api.nvim_open_win(buffer, false, {
    relative = "editor", row = row, col = column, height = 1, width = width,
    style = "minimal", border = "rounded", focusable = false, mouse = false, noautocmd = true,
  })
  vim.wo[float].winhighlight = ""
  menu = { window = float, buffer = buffer, row = row + 2, column = column + 2, width = width,
    source = window, anchor = anchor, cursor = cursor, destination = destination, transcript = transcript,
    track_mouse = vim.o.mousemoveevent }
  vim.o.mousemoveevent = true
end

---@param current ForgeSelectionMenu
---@return string?
local function button(current)
  local pointer = vim.fn.getmousepos()
  local offset = pointer.screencol - current.column
  if pointer.screenrow ~= current.row or offset < 0 or offset >= current.width then return end
  if offset < #quote then return "quote" end
  return "explain"
end

---@param current ForgeSelectionMenu
---@param action? string
local function highlight(current, action)
  if current.hover == action then return end
  current.hover = action
  vim.api.nvim_buf_clear_namespace(current.buffer, namespace, 0, -1)
  if not action then return end
  local first = action == "quote" and 1 or #quote + 1
  local length = (action == "quote" and #quote or #explain) - 2
  vim.api.nvim_buf_set_extmark(current.buffer, namespace, 0, first,
    { end_col = first + length, hl_group = "ForgeSelectionHover" })
end

-- Let Neovim finish the selection first. Consume only clicks on our buttons so
-- the underlying buffer never receives a press that would reset the selection.
---@param key string
---@param typed string
local function on_key(key, typed)
  -- A redraw can run Normal commands while a drag or button click is in progress.
  if typed == "" and key ~= move then return end
  local current = menu
  if current then
    if key == move or key == drag and current.pressed then
      highlight(current, button(current))
      return ""
    elseif key == press then
      current.pressed = button(current)
      if current.pressed then return "" end
    elseif key == release and current.pressed then
      local action = current.pressed
      local accepted = action == button(current)
      vim.schedule(function()
        if menu ~= current then return end
        close()
        if accepted then
          local ok, failure = pcall(activate, current, action)
          if not ok then notifications.error(tostring(failure), "Forge selection") end
        end
      end)
      return ""
    end
    vim.schedule(function() if menu == current then close() end end)
  end
  if key == release and dragging then vim.schedule(show) end
  dragging = key == drag
end

function M.setup()
  close()
  dragging = false
  vim.on_key(on_key, namespace)
  local group = vim.api.nvim_create_augroup("ForgeSelectionMenu", { clear = true })
  vim.api.nvim_create_autocmd({ "BufLeave", "WinLeave", "WinScrolled", "VimResized", "ModeChanged" },
    { group = group, callback = close })
  vim.api.nvim_create_autocmd("WinClosed", { group = group, callback = function(event)
    if menu and tonumber(event.match) == menu.window then clear() end
  end })
  vim.api.nvim_create_autocmd("CursorMoved", { group = group, callback = function()
    if menu and not unchanged(menu) then close() end
  end })
end

return M
