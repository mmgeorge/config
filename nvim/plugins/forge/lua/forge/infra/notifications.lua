---@class ForgeNotificationsModule
---@field error fun(message: string, title?: string)
---@field warn fun(message: string, title?: string)
---@field info fun(message: string, title?: string, id?: string)
---@field withdraw fun(id: string)
---@field progress fun(id: string, title: string, message: fun(elapsed_seconds: integer): string): ForgeProgressNotice
local M = {}

---@class ForgeProgressNotice
---@field finish fun(message?: string, level?: integer) Stop animation and optionally replace the notice. Repeated calls have no effect.

--- Keeps one notification visible until its owner finishes the operation.
---@param id string Notification identity, unique among active operations.
---@param title string
---@param message fun(elapsed_seconds: integer): string Current status, evaluated on each animation frame.
---@return ForgeProgressNotice notice The caller must finish this notice on every terminal path.
function M.progress(id, title, message)
  local frames = require("forge.infra.spinner_frames")
  local started, interval = vim.uv.now(), 120
  local active = true
  local function render(now)
    if not active then return end
    local elapsed = now - started
    vim.notify(message(math.floor(elapsed / 1000)), vim.log.levels.INFO, {
      id = id, title = title, timeout = false,
      icon = frames.at(elapsed, interval),
    })
  end
  render(started)
  local stop = require("forge.infra.render_loop").every(interval, render, started)
  local notice = {}
  function notice.finish(text, level)
    if not active then return end
    active = false
    stop()
    if text then
      vim.notify(text, level or vim.log.levels.INFO, {
        id = id, title = title, timeout = level == vim.log.levels.ERROR and 8000 or 3000,
        icon = level == vim.log.levels.ERROR and "✗" or "✓",
      })
    end
  end
  return notice
end

---@param message string
---@param title? string
function M.error(message, title)
  vim.notify(message, vim.log.levels.ERROR, { title = title or "Diff Review" })
end

---@param message string
---@param title? string
function M.warn(message, title)
  vim.notify(message, vim.log.levels.WARN, { title = title or "Diff Review" })
end

---@param message string
---@param title? string
---@param id? string Identity that lets the owner replace or withdraw the notice while it shows.
function M.info(message, title, id)
  vim.notify(message, vim.log.levels.INFO, { title = title or "Diff Review", id = id })
end

---Hide the notice shown with `id` before its timeout, once what it announced no longer holds.
---
---`vim.notify` has no withdrawal of its own, so this reaches the notifier that shows the notice:
---Snacks hides it at once, and any other notifier lets it expire at its timeout.
---@param id string
function M.withdraw(id)
  local notifier = package.loaded["snacks.notifier"]
  if type(notifier) == "table" and type(notifier.hide) == "function" then pcall(notifier.hide, id) end
end

return M
