local github = require("forge.integrations.gh")
local notifications = require("forge.infra.notifications")
local render = require("forge.status_render")
local M = { fixed_column = { index = 5, width_ratio = 0.3 } }

---@alias ForgePullIndex table<string,ForgeOpenPull[]>
---@type table<string,{index?:ForgePullIndex, updated?:number, waiting?:table<function,boolean>}>
local cache = {}

---@param repository ForgeWorktreeList
---@param changed fun()
---@return fun()
function M.subscribe(repository, changed)
  local entry = cache[repository.root] or {}
  cache[repository.root] = entry
  if entry.updated and vim.uv.now() - entry.updated < 60000 then return function() end end
  if not entry.waiting then
    entry.waiting = {}
    vim.schedule(function()
      github.open_pulls_async(repository.source, function(pulls, failure)
        local waiting = entry.waiting
        entry.waiting = nil
        if not pulls then
          notifications.error(failure or "Could not load open pull requests", "ForgeStatus")
          return
        end
        local index = {}
        for _, pull in ipairs(pulls) do
          local name = pull.headRefName
          index[name] = index[name] or {}
          table.insert(index[name], pull)
        end
        entry.index, entry.updated = index, vim.uv.now()
        for callback in pairs(waiting) do callback() end
      end)
    end)
  end
  entry.waiting[changed] = true
  return function()
    if entry.waiting then entry.waiting[changed] = nil end
  end
end

---@param root string
---@param branch string?
---@param commit string
function M.lookup(root, branch, commit)
  local index = cache[root] and cache[root].index
  if not index then return nil end
  local best
  for _, pull in ipairs(index[branch] or {}) do
    if not pull.isCrossRepository or pull.headRefOid == commit then
      if not best or (pull.headRefOid == commit and best.headRefOid ~= commit)
        or ((pull.headRefOid == commit) == (best.headRefOid == commit) and pull.number > best.number) then
        best = pull
      end
    end
  end
  if not best then return { state = "none", text = "" } end
  return { state = "open", text = best.title, draft = best.isDraft }
end

---@param summary? {state:string,text:string,draft?:boolean}
function M.column(summary)
  if not summary or summary.state == "none" then return "", {} end
  local chunks = render.pr_chunks(summary)
  local title = chunks[1][1]
  if not summary.draft then return title, chunks end
  table.insert(chunks, 1, { "D ", "ForgePickerHint" })
  return "D " .. title, chunks
end

return M
