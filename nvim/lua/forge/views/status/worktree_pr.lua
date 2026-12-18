local github = require("forge.integrations.gh")
local notifications = require("forge.infra.notifications")
local M = { fixed_column = { index = 5, width_ratio = 0.3 } }

---@alias ForgePullIndex table<string,ForgeOpenPull[]>
---@alias ForgePullHistory {commit:string, match?:ForgePastPull, updated?:number, pending?:boolean}
---@alias ForgePullCache {index?:ForgePullIndex, updated?:number, pending?:boolean, history:table<string,ForgePullHistory>, listeners:table<function,boolean>}
---@type table<string,ForgePullCache>
local cache = {}

local function redraw(entry)
  for callback in pairs(entry.listeners) do callback() end
end

---@param repository ForgeWorktreeList
---@param entry ForgePullCache
local function refresh_history(repository, entry)
  local tips, requested = {}, {}
  local function collect(name, commit)
    if not name then return end
    local record = entry.history[name]
    if not record or record.commit ~= commit then
      record = { commit = commit }
      entry.history[name] = record
    end
    if record.pending or record.updated and vim.uv.now() - record.updated < 60000 then return end
    record.pending = true
    tips[name], requested[name] = commit, record
  end
  for _, checkout in ipairs(repository.checkouts) do collect(checkout.branch, checkout.commit) end
  for _, base in ipairs(repository.bases) do collect(base.reference:match("^refs/heads/(.+)$"), base.commit) end
  if not next(tips) then return end
  vim.schedule(function()
    github.past_pulls_async(repository.source, tips, function(matches, failure)
      for name, record in pairs(requested) do
        record.pending = nil
        if matches then record.match, record.updated = matches[name], vim.uv.now() end
      end
      if not matches then notifications.error(failure or "Could not load PR history", "ForgeStatus") return end
      redraw(entry)
    end)
  end)
end

---@param repository ForgeWorktreeList
---@param changed fun()
---@return fun()
function M.subscribe(repository, changed)
  local entry = cache[repository.root] or { history = {}, listeners = {} }
  cache[repository.root] = entry
  entry.listeners[changed] = true
  refresh_history(repository, entry)
  if not entry.pending and (not entry.updated or vim.uv.now() - entry.updated >= 60000) then
    entry.pending = true
    vim.schedule(function()
      github.open_pulls_async(repository.source, function(pulls, failure)
        entry.pending = nil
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
        redraw(entry)
      end)
    end)
  end
  return function() entry.listeners[changed] = nil end
end

---@param root string
---@param branch string?
---@param commit string
---@param remote? boolean
function M.lookup(root, branch, commit, remote)
  local entry = cache[root]
  if not entry or not branch then return nil end
  local best
  for _, pull in ipairs(entry.index and entry.index[branch] or {}) do
    if not pull.isCrossRepository or pull.headRefOid == commit then
      if not best or (pull.headRefOid == commit and best.headRefOid ~= commit)
        or ((pull.headRefOid == commit) == (best.headRefOid == commit) and pull.number > best.number) then
        best = pull
      end
    end
  end
  if best then return { state = "open", text = best.title, draft = best.isDraft } end
  local record = not remote and entry.history[branch]
  if record and record.commit == commit and record.match then return record.match end
  if entry.index then return { state = "none", text = "" } end
end

local icons = {
  open = { " ", "ForgeStatusOpenPR" },
  draft = { " ", "ForgePickerHint" },
  merged = { " ", "ForgeStatusMerged" },
  closed = { " ", "ForgeStatusClosedPR" },
}

---@param summary? {state:string,text:string,draft?:boolean}
function M.column(summary)
  if not summary or summary.state == "none" then return "", {} end
  local icon = icons[summary.draft and "draft" or summary.state]
  local title = summary.text:match("[^\n]*") or ""
  return icon[1] .. title, { icon, { title, "ForgeStatusPR" } }
end

return M
