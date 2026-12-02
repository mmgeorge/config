local M = {}
local perf = require("forge.infra.perf")
local page_size = 100
local lookahead_rows = 100

---@class ForgeStatusCountTarget
---@field id integer
---@field generation integer

---Pick a file page in display order. Measure lookahead in physical buffer lines,
---so expanding a body cannot make a distant page eligible.
---@param replica ForgeStatusReplica
---@param cursor integer Zero-based physical row.
---@param epoch integer
---@return ForgeStatusCountTarget[]?
local function next_page(replica, cursor, epoch)
  local seen = {}
  local inventory = require("forge.status_inventory")
  for row = cursor, math.min(cursor + lookahead_rows, vim.api.nvim_buf_line_count(replica.buffer) - 1) do
    local node
    if replica.decoration_location then
      local position = replica.decoration_location(row)
      node = position and replica.sequence.node[position.block]
    else
      node = replica.sequence:locate(row)
    end
    local entry = node and replica.source_entry[node.id]
    local model = entry and replica.file[entry.file or replica.body_owner[node.id]]
    if model and model.ordinal then
      local rank = inventory.rank(replica, model.record.id)
      local first = rank - (rank - 1) % page_size
      if not seen[first] then
        seen[first] = true
        local page = {}
        for _, file in ipairs(inventory.page(replica, first, first + page_size - 1)) do
          local record = file.record
          if record.stats.state == "unknown" and not file.count and file.count_retry_epoch ~= epoch
            and replica.sequence.node["file:" .. record.id] then
            page[#page + 1] = { id = record.id, generation = record.generation }
          end
        end
        if #page > 0 then return page end
      end
    end
  end
end

---Request at most one page. On completion, reselect from the current cursor rather
---than draining a FIFO of work collected while the user was moving.
---@param state ForgeNativeStatus
---@param send fun(params: table, callback: function)
---@param current fun(): boolean
---@param again fun()
---@param notice fun(message: string)
function M.demand(state, send, current, again, notice)
  local replica = state.replica
  if not state.ready or not replica.inventory.cursor_counts or state.count_pending
    or vim.api.nvim_get_current_buf() ~= replica.buffer then return end
  local epoch = state.refresh_epoch or 0
  local page = next_page(replica, vim.api.nvim_win_get_cursor(0)[1] - 1, epoch)
  if not page then return end
  state.count_pending = true
  local started = perf.now()
  send({ operation = "line_counts", document = state.document, files = page }, function(result, failure)
    vim.schedule(function()
      state.count_pending = false
      if not current() then return end
      perf.event("diff", "status.line_counts", { file_count = #page, elapsed_ms = perf.elapsed_ms(started),
        status = failure and "error" or "ok", document = state.document })
      local received = {}
      for _, value in ipairs(result or {}) do received[value.id] = value end
      for _, target in ipairs(page) do
        local model, value = replica.file[target.id], received[target.id]
        if model and model.record.generation == target.generation then
          if value and value.generation == target.generation then
            local stats = value.stats
            model.count = stats.state == "exact" and {
              { " +" .. stats.added, "ForgeAddRange" }, { " -" .. stats.deleted, "ForgeDeleteRange" },
            } or {}
          else
            -- Invalidation can discard a read without changing this file's generation.
            model.count_retry_epoch = epoch
          end
        end
      end
      if failure or not result then notice(failure or "Missing status line counts") return end
      vim.api.nvim__redraw({ buf = replica.buffer, valid = false, flush = false })
      again()
    end)
  end)
end

return M
