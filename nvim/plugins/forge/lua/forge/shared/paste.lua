---Send all phases of a terminal paste to the buffer that accepted the first.
local M = {}
local subscribers = {}
local active
local installed = false

---@alias ForgePasteHandler fun(lines: string[], phase: integer, paste: function): boolean?
---@param name string
---@param accepts fun(buffer: integer): boolean
---@param handle ForgePasteHandler
function M.register(name, accepts, handle)
  subscribers[name] = { accepts = accepts, handle = handle }
  if installed then return end
  installed = true
  local previous = vim.paste
  ---@diagnostic disable-next-line: duplicate-set-field
  vim.paste = function(lines, phase)
    if phase == 1 or phase == -1 then
      active = nil
      if vim.fn.getcmdtype() == "" then
        for _, subscriber in pairs(subscribers) do
          if subscriber.accepts(vim.api.nvim_get_current_buf()) then
            active = subscriber.handle
            break
          end
        end
      end
    end
    local handler = active
    if phase == 3 or phase == -1 then active = nil end
    if handler then return handler(lines, phase, previous) end
    return previous(lines, phase)
  end
end

return M
