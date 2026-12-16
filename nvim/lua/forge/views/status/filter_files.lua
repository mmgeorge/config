local M = {}
local filters = require("forge.diff_filters")
local buffer = require("forge.buffer")

-- Only the current filtered list owns a result. Changing revision or filter
-- discards the whole pass, including any late replies.
---@param state ForgeNativeStatus
---@param send fun(params: table, callback: fun(result: ForgeRepoFileMatch[]?, failure: string?))
---@param again fun()
---@param notice fun(message: string)
---@return boolean pending
function M.prepare(state, send, again, notice)
  local replica = state.replica
  local choice = replica.projection and replica.projection.choice
  local options = replica.inventory.diff_view or {}
  local native = type(options.filters) == "table" and options.filters
  if not choice or not filters.active(native or choice) then
    if state.filter_pass then buffer.set_file_exclusions(replica, {}) end
    state.filter_pass = nil
    return false
  end
  local snapshot = replica.inventory
  local selected = native or { adds = choice.adds == true, deletes = choice.deletes == true, modified = choice.modified == true,
    types = choice.types == true, comments = choice.comments == true,
    imports = not choice["forge:show-imports"] }
  local pass = state.filter_pass
  if pass and pass.revision == replica.revision and vim.deep_equal(pass.filters, selected)
    and vim.deep_equal(pass.options, options) then return not pass.done end
  pass = { revision = replica.revision, filters = selected, options = options, excluded = {}, done = false }
  state.filter_pass = pass
  local files = snapshot.file
  local function current()
    return state.active and state.filter_pass == pass and replica.revision == pass.revision
  end
  local function finish()
    pass.done = true
    buffer.set_file_exclusions(replica, pass.excluded)
    for id in pairs(state.pending_expansion or {}) do
      if type(id) == "number" and pass.excluded[("file:%.0f"):format(id)] then state.pending_expansion[id] = nil end
    end
    again()
  end
  local function page(first)
    if not current() then return end
    if first > #files then finish() return end
    local targets = {}
    for i = first, math.min(first + 31, #files) do
      local record = files[i]
      targets[#targets + 1] = { id = record.id, generation = record.generation }
    end
    send({ operation = "filter_files", document = state.document, revision = pass.revision,
      filters = selected, files = targets }, function(result, failure)
      vim.schedule(function()
        if not current() then again() return end
        if failure or type(result) ~= "table" then
          notice(failure or "Missing file filter result")
          finish()
          return
        end
        for _, item in ipairs(result) do
          local model = replica.file[item.id]
          if model and item.generation == model.record.generation then
            if item.diagnostic then notice(item.diagnostic)
            elseif item.matches == false then pass.excluded[("file:%.0f"):format(item.id)] = true end
          end
        end
        page(first + #targets)
      end)
    end)
  end
  page(1)
  return not pass.done
end

return M
