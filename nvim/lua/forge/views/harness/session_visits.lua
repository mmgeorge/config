local M = {}
local notifications = require("forge.infra.notifications")

---@class ForgeSessionVisits
---@field path string
---@field current? string
---@field previous? string

---@type table<string, ForgeSessionVisits>
local visits_by_workspace = {}

---@param workspace string
---@return ForgeSessionVisits
local function workspace_visits(workspace)
  local visits = visits_by_workspace[workspace]
  if visits then return visits end
  local path = vim.fs.joinpath(vim.fn.stdpath("state"), "forge", "session-visits", vim.fn.sha256(workspace))
  visits = { path = path }
  visits_by_workspace[workspace] = visits
  if vim.fn.filereadable(path) == 1 then
    local ok, ids = pcall(vim.fn.readfile, path)
    if ok then
      visits.current, visits.previous = ids[1], ids[2]
    else
      notifications.error("Cannot read session visits: " .. tostring(ids), "ForgeHarness")
    end
  end
  return visits
end

---@param visits ForgeSessionVisits
local function save(visits)
  -- Another editor opening the workspace must see a complete pair of IDs.
  local temporary = visits.path .. "." .. vim.fn.getpid()
  local ok, failure = pcall(function()
    vim.fn.mkdir(vim.fs.dirname(visits.path), "p")
    assert(vim.fn.writefile({ visits.current, visits.previous }, temporary, "S") == 0,
      "Could not write " .. temporary)
    assert(vim.uv.fs_rename(temporary, visits.path))
  end)
  if not ok then
    vim.uv.fs_unlink(temporary)
    notifications.error("Cannot save session visits: " .. tostring(failure), "ForgeHarness")
  end
end

---@param record { workspace: string, id: string }
function M.record(record)
  if not record.workspace or not record.id then return end
  local visits = workspace_visits(record.workspace)
  if visits.current == record.id then return end
  visits.previous, visits.current = visits.current, record.id
  save(visits)
end

---@param record { workspace: string, id: string }
---@return string?
function M.previous(record)
  local visits = workspace_visits(record.workspace)
  if visits.current == record.id then return visits.previous end
  return visits.current
end

---@param id? string Omit to clear all visits after history cleanup.
function M.forget(id)
  for _, visits in pairs(visits_by_workspace) do
    if not id or visits.current == id or visits.previous == id then
      if not id then visits.current = nil
      elseif visits.current == id then visits.current = visits.previous end
      visits.previous = nil
      save(visits)
    end
  end
end

return M
