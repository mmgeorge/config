local M = {}

local RETRY_DELAY_MS = 1000

---@class ForgeBranchCandidates
---@field identity string
---@field generation string
---@field revision integer
---@field values string[]

---@alias ForgeBranchCandidatesReceiver fun(snapshot: ForgeBranchCandidates?, failure: string?)
---@alias ForgeBranchCandidatesRequest fun(identity: string, generation: string, done: ForgeBranchCandidatesReceiver)

---@class ForgeBranchCandidateCache
---@field identity string
---@field generation string
---@field request ForgeBranchCandidatesRequest
---@field snapshot {revision: integer, values: string[]}?
---@field pending table?
---@field stale boolean
---@field retry_at number
---@field version table

---@param message string
local function notify(message)
  vim.notify("Forge revision suggestions: " .. message, vim.log.levels.ERROR)
end

---@param snapshot ForgeBranchCandidates
---@param cache ForgeBranchCandidateCache
---@return string[]?, string?
local function validate(snapshot, cache)
  if type(snapshot) ~= "table" or snapshot.identity ~= cache.identity or snapshot.generation ~= cache.generation then
    return nil, "snapshot identity or host generation was superseded"
  end
  if type(snapshot.revision) ~= "number" or snapshot.revision < 1 or snapshot.revision > 9007199254740991
      or snapshot.revision % 1 ~= 0 then
    return nil, "snapshot revision is invalid"
  end
  if cache.snapshot and snapshot.revision <= cache.snapshot.revision then
    return nil, "snapshot revision was superseded"
  end
  if type(snapshot.values) ~= "table" then
    return nil, "snapshot candidate shape is invalid"
  end
  local count = #snapshot.values
  local total = 0
  for key in pairs(snapshot.values) do
    if type(key) ~= "number" or key % 1 ~= 0 or key < 1 or key > count then
      return nil, "snapshot candidates must be a dense list"
    end
    total = total + 1
  end
  if total ~= count then return nil, "snapshot candidates must be a dense list" end
  for index = 1, count do
    local value = snapshot.values[index]
    if type(value) ~= "string" or value == "" or value:find("[%z\1-\32\127]") then
      return nil, "snapshot contains an invalid revision argument"
    end
    if index > 1 and snapshot.values[index - 1] >= value then
      return nil, "snapshot candidates must be strictly sorted"
    end
  end
  local values = {}
  for index = 1, count do values[index] = snapshot.values[index] end
  return values
end

---Creates one list cache whose request callback starts only from the scheduled refresh.
---@param identity string
---@param generation string
---@param request ForgeBranchCandidatesRequest
---@return ForgeBranchCandidateCache
function M.new(identity, generation, request)
  assert(type(identity) == "string" and identity ~= "", "revision candidates require list identity")
  assert(type(generation) == "string" and generation ~= "", "revision candidates require host generation")
  assert(type(request) == "function", "revision candidates require an asynchronous request")
  return { identity = identity, generation = generation, request = request, stale = true, retry_at = 0, version = {} }
end

---Publishes a validated snapshot or notifies while preserving the previously accepted snapshot.
---@param cache ForgeBranchCandidateCache
---@param snapshot ForgeBranchCandidates
---@return boolean
local function replace(cache, snapshot)
  local values, failure = validate(snapshot, cache)
  if not values then
    notify(failure or "snapshot validation failed")
    return false
  end
  cache.snapshot = { revision = snapshot.revision, values = values }
  cache.stale = false
  cache.retry_at = 0
  return true
end

---Coalesces one pending refresh and delays retries for one second after a failure.
---@param cache ForgeBranchCandidateCache
---@return boolean scheduled
function M.refresh(cache)
  if cache.pending or not cache.stale or vim.uv.now() < cache.retry_at then return false end
  local pending = {}
  local generation = cache.generation
  local version = cache.version
  cache.pending = pending
  vim.schedule(function()
    if cache.pending ~= pending or cache.generation ~= generation then return end
    local delivered = false
    ---@type ForgeBranchCandidatesReceiver
    local function done(snapshot, failure)
      if delivered then return end
      delivered = true
      vim.schedule(function()
        if cache.pending ~= pending or cache.generation ~= generation then
          notify("refresh response belongs to a superseded host generation")
          return
        end
        cache.pending = nil
        if cache.version ~= version then
          cache.stale = true
          notify("refresh was superseded by repository invalidation")
          return
        end
        if failure or not snapshot then
          cache.stale = true
          cache.retry_at = vim.uv.now() + RETRY_DELAY_MS
          notify(failure or "refresh returned no snapshot")
          return
        end
        if not replace(cache, snapshot) then
          cache.stale = true
          cache.retry_at = vim.uv.now() + RETRY_DELAY_MS
        end
      end)
    end
    local ok, failure = pcall(cache.request, cache.identity, generation, done)
    if not ok then
      if delivered then notify(tostring(failure)) else done(nil, tostring(failure)) end
    end
  end)
  return true
end

---Return all prefix matches without repository I/O or synchronously sending requests.
---@param cache ForgeBranchCandidateCache
---@param prefix string
---@return string[]
function M.values(cache, prefix)
  M.refresh(cache)
  local snapshot = cache.snapshot
  if not snapshot then return {} end
  local values = snapshot.values
  local first, last = 1, #values + 1
  while first < last do
    local middle = math.floor((first + last) / 2)
    if values[middle] < prefix then first = middle + 1 else last = middle end
  end
  local result = {}
  for index = first, #values do
    local value = values[index]
    if value:sub(1, #prefix) ~= prefix then break end
    result[#result + 1] = value
  end
  return result
end

---Retains stale candidates and prevents an already-started refresh from becoming current.
---@param cache ForgeBranchCandidateCache
function M.invalidate(cache)
  cache.version = {}
  cache.stale = true
  cache.retry_at = 0
end

return M
