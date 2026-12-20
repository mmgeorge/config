local search = require("forge.views.harness.completion.file_search")
local launch_root = vim.fs.normalize(vim.fn.getcwd(-1))

---@class ForgeFileCompletionSource
---@field skip string[]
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
  return setmetatable({ skip = skip, recent = {}, menu_limit = opts.menu_limit }, FileSource)
end

function FileSource:get_trigger_characters()
  return { "@", "/" }
end

function FileSource:enabled()
  if not require("forge.shared.prompt").get(vim.api.nvim_get_current_buf()) then return false end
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

---@param query string
---@return { root: string, prefix: string, query: string, shallow: boolean }?
local function search_scope(root, query, skip)
  local depth = 0
  while query:sub(depth * 3 + 1, depth * 3 + 3) == "../" do
    root = vim.fs.dirname(root) or root
    depth = depth + 1
  end
  if depth == 0 then return { root = root, prefix = "", query = query, shallow = false } end

  local prefix = query:match("^.*/")
  local directory = prefix:sub(depth * 3 + 1, -2)
  for name in directory:gmatch("[^/]+") do
    if vim.tbl_contains(skip, name) then return nil end
  end
  if directory ~= "" then root = vim.fs.joinpath(root, directory) end
  return { root = root, prefix = prefix, query = query:sub(#prefix + 1), shallow = true }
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
  local prompt = require("forge.shared.prompt")
  local editor = prompt.get(context.bufnr)
  local owns_prompt = editor and prompt.capture_owner(editor)
  local scope = search_scope(editor and prompt.workspace(editor) or launch_root, (query:gsub("\\", "/")), self.skip)
  if not scope then finish({}) return end
  local limit = self.menu_limit or require("blink.cmp.config").completion.list.max_items
  local index = self.index
  if not index or self.context_id ~= context.id or index.root ~= scope.root or index.shallow ~= scope.shallow then
    if index and index.stop then index.stop() end
    index = { root = scope.root, shallow = scope.shallow }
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
    return not cancelled and context.bufnr == vim.api.nvim_get_current_buf() and (not owns_prompt or owns_prompt())
  end
  local function fail(message)
    vim.notify("Forge @ completion: " .. message, vim.log.levels.ERROR)
    finish({})
  end
  local function ready(paths, failure)
    if not current() then return end
    if not paths then fail(failure) return end
    stop_filter = search.filter(index, scope.query, function(matches, filter_failure)
      if not current() then return end
      if not matches then fail(filter_failure) return end
      local preferred = scope.query == "" and preferred_paths(scope.root, self.recent[scope.root]) or ""
      search.page(matches, scope.query, preferred, limit, function(page)
        if not current() then return end
        local items = {}
        for path in page:gmatch("[^%z]+") do
          local label = "@" .. scope.prefix .. path
          local folder = path:sub(-1) == "/"
          items[#items + 1] = {
            label = label,
            sortText = ("%010d"):format(#items + 1),
            data = { root = scope.root, path = path },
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
    if not index.stop then
      if scope.shallow then search.scan(index, self.skip) else search.walk(index, self.skip) end
    end
  end
  return cancel
end

---@param context { bufnr: integer }
---@param item { data: { root: string, path: string }, textEdit: ForgeCompletionEdit }
---@param callback fun()
---@param default_implementation fun()
function FileSource:execute(context, item, callback, default_implementation)
  default_implementation()
  require("forge.shared.accepted_completion").mark(context.bufnr, item.textEdit)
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
