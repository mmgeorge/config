local opening = require("forge.render.harness.exchange_opening")

local M = {}

---@class ForgeHarnessExchangePickerRow
---@field id string
---@field ordinal integer
---@field state? string
---@field disposition? string
---@field opening? ForgeExchangeOpening
---@field prompt? string
---@field elapsed_ms? number
---@field edits? { file_count: integer, additions: integer, deletions: integer }
---@field rollback_unavailable? string
---@field fork_unavailable? string
---@field turn_id? string
---@field turn_ordinal? integer

---@class ForgeHarnessExchangePickerDestination
---@field value { id: string, turn_id?: string, retained_ordinal?: integer, first_removed?: ForgeHarnessExchangePickerRow }
---@field suffix? string
---@field unavailable? string
---@field disabled_reason? string

---@class ForgeHarnessExchangePickerOption
---@field id string
---@field label string
---@field columns string[]
---@field column_segments? table[]
---@field disabled_reason? string
---@field value { id?: string, turn_id?: string, retained_ordinal?: integer, first_removed?: ForgeHarnessExchangePickerRow, undo_file_restore?: boolean }

local function edit_cell(edits, file_width, additions_width)
  if type(edits) ~= "table" then return string.rep(" ", file_width - 1) .. "—" end
  if edits.file_count == 0 then return "" end
  local file_count = ("%" .. file_width .. "d"):format(edits.file_count)
  local additions = tostring(edits.additions)
  local separator = string.rep(" ", additions_width - #additions + 1)
  local prefix, added, deletions = file_count .. " · ", "+" .. additions, "−" .. edits.deletions
  return prefix .. added .. separator .. deletions, {
    { prefix }, { added, "ForgeAddRange" }, { separator }, { deletions, "ForgeDeleteRange" },
  }
end

---Get the current transcript rows and leave queued inputs out of the history picker.
---@param exchanges ForgeHarnessExchangePickerRow[]?
---@return ForgeHarnessExchangePickerRow[]
function M.current(exchanges)
  local current = {}
  for _, exchange in ipairs(exchanges or {}) do
    if exchange.disposition == "current" and exchange.state ~= "queued" then
      current[#current + 1] = exchange
    end
  end
  return current
end

---Append the shared Time, Edits, and Details rows using the caller's action and eligibility.
---@param options ForgeHarnessExchangePickerOption[]
---@param exchanges ForgeHarnessExchangePickerRow[]
---@param destination fun(exchange: ForgeHarnessExchangePickerRow, next_exchange?: ForgeHarnessExchangePickerRow): ForgeHarnessExchangePickerDestination
function M.append(options, exchanges, destination)
  local file_width, additions_width = 1, 1
  for _, exchange in ipairs(exchanges) do
    local edits = exchange.edits
    if type(edits) == "table" then
      file_width = math.max(file_width, #tostring(edits.file_count))
      additions_width = math.max(additions_width, #tostring(edits.additions))
    end
  end
  for index, exchange in ipairs(exchanges) do
    local action = destination(exchange, exchanges[index + 1])
    local prompt = opening.notice(exchange.opening) or vim.trim(tostring(exchange.prompt or ""):gsub("%s+", " "))
    local detail = prompt ~= "" and prompt or "[empty prompt]"
    local elapsed = type(exchange.elapsed_ms) == "number" and ("%ds"):format(math.floor(exchange.elapsed_ms / 1000))
      or "—"
    local edits, segments = edit_cell(exchange.edits, file_width, additions_width)
    options[#options + 1] = {
      id = exchange.turn_id or exchange.id,
      label = "Exchange " .. exchange.ordinal .. (action.suffix or "") .. (action.unavailable and " · unavailable" or ""),
      columns = { elapsed, edits, action.unavailable and (action.unavailable .. " · " .. detail) or detail },
      column_segments = { { { elapsed, "ForgePickerDuration" } }, segments },
      disabled_reason = action.disabled_reason,
      value = action.value,
    }
  end
end

return M
