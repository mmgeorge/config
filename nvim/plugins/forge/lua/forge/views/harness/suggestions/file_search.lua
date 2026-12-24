local M = {}
local cooperative = require("forge.cooperative")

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
  local executable = vim.fn.executable("fd") == 1 and "fd" or "fdfind"
  if vim.fn.executable(executable) ~= 1 then
    publish(index, nil, "requires fd or fdfind on PATH")
    return
  end
  local command = { executable, "--hidden", "--no-ignore", "--color=never", "--print0", "--strip-cwd-prefix" }
  if vim.fn.has("win32") == 1 then command[#command + 1] = "--path-separator=/" end
  for _, name in ipairs(skip) do
    -- fd reads ignore globs. Escape name characters and restrict the exclusion to directories.
    command[#command + 1] = "--exclude=" .. name:gsub("([\\%[%]*?!#])", "\\%1") .. "/"
  end
  local stopped = false
  local ok, process = pcall(vim.system, command, { cwd = index.root, stdout = true, stderr = true },
    vim.schedule_wrap(function(result)
      if stopped then return end
      if result.code ~= 0 then
        publish(index, nil, ("%s exited %d: %s"):format(executable, result.code, result.stderr or ""))
        return
      end
      publish(index, result.stdout or "")
    end))
  if not ok then
    publish(index, nil, tostring(process))
    return
  end
  index.stop = function()
    stopped = true
    index.ready = nil
    if not process:is_closing() then process:kill(15) end
  end
end

local function lower_path(path)
  if path:find("[\128-\255]") then return vim.fn.tolower(path) end
  return path:lower()
end

---Filter a snapshot or narrow a previous full result without walking again.
---@param index ForgePathIndex
---@param query string
---@param done fun(matches: string?, failure: string?)
---@return fun() cancel
function M.filter(index, query, done)
  if query == "" then done(index.paths) return function() end end
  if index.query == query and index.matches then done(index.matches) return function() end end
  local input = index.paths or ""
  if index.matches and index.query and vim.startswith(query, index.query) then input = index.matches end
  local cancelled = false
  cooperative.run(function()
    local matcher = require("snacks.picker.core.matcher").new({ filename_bonus = true })
    -- Match literal path characters, including punctuation the picker treats as query syntax.
    local characters = vim.fn.split(lower_path(query), [[\zs]])
    local paths_by_score = {}
    for path in input:gmatch("[^%z]+") do
      local folded = lower_path(path)
      local score = matcher:fuzzy(folded, #folded == #path and path or folded, characters)
      if score then
        local paths = paths_by_score[score] or {}
        paths_by_score[score] = paths
        paths[#paths + 1] = path
      end
      cooperative.checkpoint()
    end
    local scores = vim.tbl_keys(paths_by_score)
    table.sort(scores, function(left, right) return left > right end)
    local groups = {}
    for i, score in ipairs(scores) do
      groups[i] = table.concat(paths_by_score[score], "\0")
      cooperative.checkpoint()
    end
    return table.concat(groups, "\0")
  end, function() return not cancelled end, function(matches, failure)
    if cancelled then return end
    if matches then index.query, index.matches = query, matches end
    done(matches, failure)
  end)
  return function() cancelled = true end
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
