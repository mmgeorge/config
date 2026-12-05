local M = {}

local attempted_changetick = {}
local synced_changetick = {}
local language_signature_by_buf = {}
local warned = {}

---@param key string
---@param message string
---@param level integer
---@param title string?
local function notify_once(key, message, level, title)
  if warned[key] then return end
  warned[key] = true
  vim.notify(message, level, { title = title or "Markdown" })
end

---@param buf integer
---@return boolean
function M.is_file_backed_markdown(buf)
  if vim.bo[buf].buftype ~= "" or not require("forge.native_syntax").global_parser_allowed(buf) then return false end
  local name = vim.api.nvim_buf_get_name(buf)
  return not name:find("://", 1, true) and name:match("%.[mM][dD]$") ~= nil
end

---@param buf integer
---@return boolean
local function otter_active(buf)
  local ok, keeper = pcall(require, "otter.keeper")
  return ok and type(keeper) == "table" and type(keeper.rafts) == "table" and keeper.rafts[buf] ~= nil
end

---@param language string
---@return string
function M.language(language)
  language = tostring(language or ""):lower():gsub("[^%w_+-].*$", "")
  local aliases = {
    js = "javascript",
    jsx = "javascriptreact",
    py = "python",
    rs = "rust",
    sh = "bash",
    shell = "bash",
    ts = "typescript",
    tsx = "typescriptreact",
    yml = "yaml",
  }
  return aliases[language] or language
end

---@param buf integer
---@return string
local function fenced_language_signature(buf)
  local languages = {}
  local seen = {}
  for _, line in ipairs(vim.api.nvim_buf_get_lines(buf, 0, -1, false)) do
    local language = line:match("^%s*```%s*([^%s`{]+)")
    language = M.language(language)
    if language ~= "" and not seen[language] then
      seen[language] = true
      languages[#languages + 1] = language
    end
  end
  table.sort(languages)
  return table.concat(languages, ",")
end

---@param buf integer
---@param otter table
local function deactivate_otter(buf, otter)
  if type(otter.deactivate) ~= "function" then return end
  pcall(function()
    vim.api.nvim_buf_call(buf, function()
      otter.deactivate(false, false)
    end)
  end)
end

---@param buf integer
---@param otter table
---@return boolean
local function sync_otter(buf, otter)
  local tick = vim.api.nvim_buf_get_changedtick(buf)
  if synced_changetick[buf] == tick then return true end
  if type(otter.sync_raft) ~= "function" then return true end
  local ok, err = pcall(otter.sync_raft, buf)
  if ok then
    synced_changetick[buf] = tick
    return true
  end
  notify_once("sync", "Markdown code sync failed: " .. tostring(err), vim.log.levels.WARN)
  return false
end

---@param buf integer
---@param opts? { languages?: string[], completion?: boolean, diagnostics?: boolean, tsquery?: string, notify_title?: string }
---@return boolean
function M.activate(buf, opts)
  opts = opts or {}
  if not (buf and vim.api.nvim_buf_is_valid(buf)) then return false end
  if vim.bo[buf].filetype ~= "markdown" or not M.is_file_backed_markdown(buf) then return false end

  local ok, otter = pcall(require, "otter")
  if not ok or type(otter) ~= "table" then return false end
  if type(otter.activate) ~= "function" then
    notify_once("api", "otter.nvim is installed but does not expose activate()", vim.log.levels.WARN, opts.notify_title)
    return false
  end

  local signature = fenced_language_signature(buf)
  if otter_active(buf) then
    if signature ~= "" and language_signature_by_buf[buf] ~= nil and language_signature_by_buf[buf] ~= signature then
      deactivate_otter(buf, otter)
    else
      return sync_otter(buf, otter)
    end
  end

  local tick = vim.api.nvim_buf_get_changedtick(buf)
  if attempted_changetick[buf] == tick then return false end
  attempted_changetick[buf] = tick

  local activated = false
  local activate_ok, err = pcall(function()
    vim.api.nvim_buf_call(buf, function()
      otter.activate(opts.languages, opts.completion ~= false, opts.diagnostics ~= false, opts.tsquery)
    end)
    activated = otter_active(buf)
  end)
  if not activate_ok then
    notify_once("activate", "Markdown code activation failed: " .. tostring(err), vim.log.levels.WARN, opts.notify_title)
    return false
  end
  if activated then
    attempted_changetick[buf] = nil
    synced_changetick[buf] = tick
    language_signature_by_buf[buf] = signature
  end
  return activated
end

---@param buf integer
function M.detach(buf)
  attempted_changetick[buf] = nil
  synced_changetick[buf] = nil
  language_signature_by_buf[buf] = nil
end

function M._reset_for_test()
  attempted_changetick = {}
  synced_changetick = {}
  language_signature_by_buf = {}
  warned = {}
end

return M
