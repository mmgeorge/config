local M = {}
local environment = { FZF_DEFAULT_COMMAND = "", FZF_DEFAULT_OPTS = "", FZF_DEFAULT_OPTS_FILE = "" }

---@class ForgePathIndex
---@field root string
---@field shallow boolean
---@field paths? string NUL-separated paths relative to root
---@field ready? fun(paths: string?, failure: string?)
---@field stop? fun()
---@field query? string
---@field matches? string All matches, not just the visible menu page

---@param index ForgePathIndex
---@param paths string?
---@param failure? string
local function publish(index, paths, failure)
  index.stop = nil
  index.paths = paths
  local ready = index.ready
  index.ready = nil
  if ready then ready(paths, failure) end
end

---Read only direct children of an explicitly navigated directory.
---@param index ForgePathIndex
---@param skip string[]
function M.scan(index, skip)
  local stopped = false
  local request, failure = vim.uv.fs_scandir(index.root, vim.schedule_wrap(function(err, directory)
    if stopped then return end
    if err then
      if err:match("^ENOENT:") or err:match("^ENOTDIR:") then
        publish(index, "")
      else
        publish(index, nil, err)
      end
      return
    end
    local paths = {}
    while true do
      local name, kind = vim.uv.fs_scandir_next(directory)
      if not name then break end
      if kind == "directory" then
        if not vim.tbl_contains(skip, name) then paths[#paths + 1] = name .. "/" end
      elseif kind == "file" or kind == "link" then
        paths[#paths + 1] = name
      end
    end
    publish(index, table.concat(paths, "\0"))
  end))
  if not request then
    publish(index, nil, failure)
    return
  end
  index.stop = function()
    stopped = true
    index.ready = nil
    vim.uv.cancel(request)
  end
end

---@param index ForgePathIndex
---@param skip string[]
function M.walk(index, skip)
  local script = vim.api.nvim_get_runtime_file("tools/forge_completion_walk.nu", false)[1]
  local destination = vim.fn.tempname()
  local errors = {}
  local function finish(paths, failure)
    vim.uv.fs_unlink(destination)
    publish(index, paths, failure)
  end
  if not script or vim.fn.executable("fzf") ~= 1 or vim.fn.executable("nu") ~= 1 then
    finish(nil, "requires fzf, nu, and tools/forge_completion_walk.nu on the runtime path")
    return
  end
  local command = { "nu", "--no-config-file", vim.fn.fnamemodify(script, ":p"), destination, table.concat(skip, ",") }
  local ok, job = pcall(vim.fn.jobstart, command, {
    cwd = index.root, pty = true, env = environment, stdout_buffered = true,
    on_stdout = function(_, lines) errors = lines end,
    on_exit = function(_, code)
      if code ~= 0 and not (code == 1 and vim.trim(table.concat(errors, "\n")) == "") then
        finish(nil, ("walker exited %d: %s"):format(code, table.concat(errors, "\n")))
        return
      end
      -- Read the completed snapshot off the editor thread.
      local work = vim.uv.new_work(function(path)
        local file, failure = io.open(path, "rb")
        if not file then return nil, failure end
        local paths, read_failure = file:read("*a")
        file:close()
        if paths and package.config:sub(1, 1) == "\\" then paths = paths:gsub("\\", "/") end
        return paths, read_failure
      end, vim.schedule_wrap(finish))
      work:queue(destination)
    end,
  })
  if not ok or job <= 0 then
    finish(nil, "could not start fzf walker: " .. tostring(job))
    return
  end
  index.stop = function() pcall(vim.fn.jobstop, job) end
end

---Filter a snapshot or narrow a previous full result without walking again.
---@param index ForgePathIndex
---@param query string
---@param done fun(matches: string?, failure: string?)
---@return fun() cancel
function M.filter(index, query, done)
  if query == "" then done(index.paths) return function() end end
  if index.query == query and index.matches then done(index.matches) return function() end end
  local input = index.paths
  if index.query and vim.startswith(query, index.query) then input = index.matches end
  local cancelled = false
  local ok, process = pcall(vim.system, {
    "fzf", "--read0", "--print0", "--no-extended", "--ignore-case", "--scheme=path", "--filter=" .. query,
  }, { cwd = index.root, stdin = input, env = environment, stdout = true, stderr = true }, vim.schedule_wrap(function(result)
    if cancelled then return end
    if result.code ~= 0 and result.code ~= 1 then
      done(nil, ("fzf exited %d: %s"):format(result.code, result.stderr or ""))
      return
    end
    index.query, index.matches = query, result.stdout or ""
    done(index.matches)
  end))
  if not ok then done(nil, tostring(process)) end
  return function()
    cancelled = true
    if ok and not process:is_closing() then process:kill(15) end
  end
end

---Select one Blink page. Only contextual queries need to inspect matches beyond it.
---@param matches string
---@param query string
---@param preferred string
---@param limit integer
---@param done fun(page: string)
function M.page(matches, query, preferred, limit, done)
  local function select_page(paths, token, favorites, count)
    local order, found, first, rest = {}, {}, {}, {}
    for path in favorites:gmatch("[^%z]+") do
      if found[path] == nil then order[#order + 1], found[path] = path, false end
    end
    local suffix = token:sub(-1) == "/" and "/" .. token:lower() or nil
    for path in paths:gmatch("[^%z]+") do
      if found[path] ~= nil then
        found[path] = true
      else
        local parent = suffix and path:match("^(.*)/[^/]+/?$")
        if parent and ("/" .. parent:lower() .. "/"):sub(-#suffix) == suffix then
          first[#first + 1] = path
          if #first == count then break end
        elseif #rest < count then
          rest[#rest + 1] = path
          if #rest == count and not suffix and #order == 0 then break end
        end
      end
    end
    for _, path in ipairs(order) do
      if found[path] and #first < count then
        first[#first + 1], found[path] = path, false
      end
    end
    for i = 1, math.min(#rest, count - #first) do first[#first + 1] = rest[i] end
    return table.concat(first, "\0")
  end
  if preferred == "" and query:sub(-1) ~= "/" then
    done(select_page(matches, query, preferred, limit))
  else
    vim.uv.new_work(select_page, vim.schedule_wrap(done)):queue(matches, query, preferred, limit)
  end
end

return M
