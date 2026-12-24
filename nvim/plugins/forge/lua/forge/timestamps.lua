local M = {}
local datetime = require("forge.integrations.datetime")

---Include the virtual line above the first prompt when opening at the top.
---@param window integer
function M.show_first(window)
  vim.api.nvim_win_call(window, function()
    local view = vim.fn.winsaveview()
    if view.topline == 1 and view.skipcol == 0 and view.topfill == 0 then
      vim.fn.winrestview({ topfill = 1 })
    end
  end)
end

---Restore the initial virtual line after the replica restores its saved viewport.
---@param session table
function M.refresh_first_timestamp(session)
  if not session.show_first_timestamp then return end
  session.show_first_timestamp = nil
  for _, window in ipairs(vim.fn.win_findbuf(session.buffer)) do M.show_first(window) end
end

local function place(session, row, label, handle)
  return vim.api.nvim_buf_set_extmark(session.buffer, session.namespace, row, 0, {
    id = handle,
    virt_lines = label and { { { label, "ForgeHarnessTimestamp" } } } or nil,
    virt_lines_above = true,
    virt_lines_leftcol = true,
  })
end

local function refresh(session)
  local now = datetime.now()
  for _, stamp in pairs(session.timestamps) do
    local label = session.show_exchange_timestamps and datetime.exchange_time(stamp.opened, now) or nil
    if label ~= stamp.label then
      local position = vim.api.nvim_buf_get_extmark_by_id(session.buffer, session.namespace, stamp.handle, {})
      if position[1] then
        place(session, position[1], label, stamp.handle)
        if position[1] == 0 and not stamp.label and label then session.show_first_timestamp = true end
        stamp.label = label
      end
    end
  end
end

local function watch(session)
  if session.show_exchange_timestamps and not session.stop_timestamps then
    session.stop_timestamps = require("forge.infra.render_loop").every(60000, function()
      if not next(session.timestamps) or not vim.api.nvim_buf_is_valid(session.buffer) then
        session.stop_timestamps()
        session.stop_timestamps = nil
      elseif not session.applying then
        refresh(session)
      end
    end)
  end
end

---Toggle existing marks in place, retaining the anchors as the transcript changes.
---@param session table
---@param enabled boolean
function M.set_visible(session, enabled)
  if session.show_exchange_timestamps == enabled then return end
  session.show_exchange_timestamps = enabled
  if not enabled and session.stop_timestamps then
    session.stop_timestamps()
    session.stop_timestamps = nil
  end
  if not session.timestamps or not next(session.timestamps) or not vim.api.nvim_buf_is_valid(session.buffer) then return end
  refresh(session)
  M.refresh_first_timestamp(session)
  watch(session)
end

---Keep age updates independent of host traffic and transcript revisions.
---@param session table
---@param id string
---@param row integer
---@param opened integer
---@return integer
function M.install(session, id, row, opened)
  local label = session.show_exchange_timestamps and datetime.exchange_time(opened, datetime.now()) or nil
  local handle = place(session, row, label)
  session.timestamps = session.timestamps or {}
  session.timestamps[id] = { handle = handle, opened = opened, label = label }
  if row == 0 and label then session.show_first_timestamp = true end
  watch(session)
  return handle
end

return M
