local search = require("forge.views.harness.completion.file_search")
local launch_root = vim.fs.normalize(vim.fn.getcwd(-1))

---@class ForgeFileCompletionSource
---@field skip string
---@field menu_limit? integer
---@field index? ForgePathIndex
---@field context_id? number
---@field cancel? fun()
---@field recent table<string, string[]>
local FileSource = {}
FileSource.__index = FileSource

---@param opts? { walker_skip?: string[], menu_limit?: integer }
---@return ForgeFileCompletionSource
function FileSource.new(opts)
  opts = opts or {}
  local skip = { ".git", "node_modules" }
  vim.list_extend(skip, opts.walker_skip or {})
  return setmetatable({ skip = table.concat(skip, ","), recent = {}, menu_limit = opts.menu_limit }, FileSource)
end

function FileSource:get_trigger_characters()
  return { "@", "/" }
end

function FileSource:enabled()
  local prefix = vim.api.nvim_get_current_line():sub(1, vim.api.nvim_win_get_cursor(0)[2])
  return prefix:match("@[^%s@]*$") ~= nil
end

local function preferred_paths(root, recent)
  local paths = vim.list_slice(recent or {})
  for _, buffer in ipairs(vim.api.nvim_list_bufs()) do
    if vim.bo[buffer].buflisted then
      local name = vim.api.nvim_buf_get_name(buffer)
      local path = name ~= "" and vim.fs.relpath(root, name)
      if path then paths[#paths + 1] = path end
    end
  end
  return table.concat(paths, "\0")
end

---@param context { cursor: integer[], line: string, bufnr: integer, id: number }
---@param callback fun(response: blink.cmp.CompletionResponse)
function FileSource:get_completions(context, callback)
  if self.cancel then self.cancel() end
  local row, column = context.cursor[1] - 1, context.cursor[2]
  local start, query = context.line:sub(1, column):match(".*()@([^%s@]*)$")
  local function finish(items)
    callback({ items = items, is_incomplete_backward = true, is_incomplete_forward = true })
  end
  if not start then finish({}) return end
  query = query:gsub("\\", "/")
  local limit = self.menu_limit or require("blink.cmp.config").completion.list.max_items
  local index = self.index
  if not index or self.context_id ~= context.id then
    if index and index.stop then index.stop() end
    index = { root = launch_root }
    self.index, self.context_id = index, context.id
  end

  local cancelled, stop_filter = false, nil
  local function cancel()
    if cancelled then return end
    cancelled = true
    if stop_filter then stop_filter() end
  end
  self.cancel = cancel
  local function current()
    return not cancelled and context.bufnr == vim.api.nvim_get_current_buf()
  end
  local function fail(message)
    vim.notify("Forge @ completion: " .. message, vim.log.levels.ERROR)
    finish({})
  end
  local function ready(paths, failure)
    if not current() then return end
    if not paths then fail(failure) return end
    stop_filter = search.filter(index, query, function(matches, filter_failure)
      if not current() then return end
      if not matches then fail(filter_failure) return end
      local preferred = query == "" and preferred_paths(launch_root, self.recent[launch_root]) or ""
      search.page(matches, query, preferred, limit, function(page)
        if not current() then return end
        local items = {}
        for path in page:gmatch("[^%z]+") do
          local label = "@" .. path
          local folder = path:sub(-1) == "/"
          items[#items + 1] = {
            label = label,
            sortText = ("%010d"):format(#items + 1),
            data = { root = launch_root, path = path },
            detail = folder and "Directory" or "File",
            kind = folder and vim.lsp.protocol.CompletionItemKind.Folder or vim.lsp.protocol.CompletionItemKind.File,
            textEdit = { newText = label, range = {
              start = { line = row, character = start - 1 }, ["end"] = { line = row, character = column },
            } },
          }
        end
        finish(items)
      end)
    end)
  end
  if index.paths then
    ready(index.paths)
  else
    index.ready = ready
    if not index.stop then search.walk(index, self.skip) end
  end
  return cancel
end

---@param item { data: { root: string, path: string } }
---@param callback fun()
---@param default_implementation fun()
function FileSource:execute(_, item, callback, default_implementation)
  default_implementation()
  local root, path = item.data.root, item.data.path
  local recent = self.recent[root] or {}
  self.recent[root] = recent
  for i = 1, #recent do
    if recent[i] == path then table.remove(recent, i) break end
  end
  table.insert(recent, 1, path)
  callback()
end

return FileSource
