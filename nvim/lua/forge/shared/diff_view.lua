---Coordinate comparison controls against the last published document.
local M = {}

M.controls = { "toggle_visibility", "toggle_presentation", "toggle_context",
  "toggle_adds", "toggle_deletes", "toggle_modified", "toggle_comments", "toggle_types", "toggle_imports",
  "toggle_tree_sitter_diff", "toggle_rename_references" }

---@class ForgeDiffGap
---@field row integer
---@field id string
---@field remaining integer
---@field up boolean
---@field down boolean

---@class ForgeGapExpansion
---@field id string
---@field remaining integer
---@field direction 'up'|'down'

---@class ForgeGapBlock
---@field id string
---@field metadata {gaps?: ForgeDiffGap[]}

---Encode a source document action. The identity may itself contain colons.
---@param request ForgeGapExpansion
---@return string
function M.gap_action(request)
  return "source_gap:" .. request.direction .. ":" .. request.remaining .. ":" .. request.id
end

---@alias ForgeGapKey 'open'|'toggle'
---@alias ForgeGapResolve fun(block_id?: string, gap_id?: string): ForgeGapBlock?, integer?
---@alias ForgeGapSend fun(request: ForgeGapExpansion, block: ForgeGapBlock, done: fun(success: boolean))

---@type table<integer, table<string, table>>
local pending = setmetatable({}, { __mode = "v" })

local function gap_at(block, row)
  if not block then return end
  for _, gap in ipairs(block.metadata.gaps or {}) do
    if gap.row == row then return gap end
  end
end

---Serialize expansion presses for the same document interval. Only a fresh
---publication can supply the expected count for the next request.
---@param buf integer
---@param action ForgeGapKey
---@param resolve ForgeGapResolve
---@param send ForgeGapSend
---@return boolean consumed
function M.gap(buf, action, resolve, send)
  if vim.api.nvim_get_mode().mode ~= "n" or vim.api.nvim_get_current_buf() ~= buf then return false end
  local block, row = resolve()
  local gap = gap_at(block, row)
  if not gap or not block then return false end
  local window = vim.api.nvim_get_current_win()
  local queues = pending[buf] or {}
  local key = block.id .. "\0" .. gap.id
  local queue = queues[key]
  if queue then
    queue[#queue + 1] = { window = window, action = action, resolve = resolve, send = send }
    return true
  end
  queue = {}
  pending[buf], queues[key] = queues, queue
  local function clear()
    queues[key] = nil
    if not next(queues) then pending[buf] = nil end
  end
  local function dispatch(command, current, control, publish)
    local up = control.up and (command == "toggle" or not control.down)
    local request = { id = control.id, remaining = control.remaining, direction = up and "up" or "down" }
    local finished = false
    publish(request, current, function(success)
      if finished then return end
      finished = true
      local press = table.remove(queue, 1)
      if not success or not press or not vim.api.nvim_win_is_valid(press.window)
        or vim.api.nvim_win_get_buf(press.window) ~= buf then return clear() end
      vim.api.nvim_win_call(press.window, function()
        local updated, relative = press.resolve(current.id, request.id)
        local remaining = gap_at(updated, relative)
        if not updated or not remaining or updated.id ~= current.id or remaining.id ~= request.id
          or remaining.remaining >= request.remaining then return clear() end
        dispatch(press.action, updated, remaining, press.send)
      end)
    end)
  end
  dispatch(action, block, gap, send)
  return true
end

---@class ForgeDiffNode
---@field id string
---@field generation integer

---@class ForgeDiffSetOpen
---@field kind 'set_open'
---@field node ForgeDiffNode
---@field open boolean

---@class ForgeDiffDemand
---@field kind 'demand'
---@field node ForgeDiffNode
---@field loaded_rows integer

---@class ForgeDiffRetry
---@field kind 'retry'
---@field node ForgeDiffNode

---@class ForgeDiffReveal
---@field kind 'reveal'
---@field target string

---@class ForgeDiffOptions
---@field kind 'options'
---@field action 'toggle_visibility'|'toggle_presentation'|'toggle_context'

---@alias ForgeDiffCommand ForgeDiffSetOpen|ForgeDiffDemand|ForgeDiffRetry|ForgeDiffReveal|ForgeDiffOptions

---@class ForgeDiffInput
---@field document string
---@field instance_id string
---@field revision integer
---@field sequence integer
---@field command ForgeDiffCommand

---@class ForgeDiffReceipt
---@field sequence integer
---@field revision integer
---@field failure? string

---@class ForgeDiffPort
---@field document string
---@field instance_id string
---@field buffer integer
---@field revision fun(): integer
---@field next_sequence fun(): integer
---@field send fun(input: ForgeDiffInput, done: fun(receipt: ForgeDiffReceipt))
---@field recover fun()
---@field detach fun()

---@class ForgeDiffIntent
---@field sequence? integer
---@field id string
---@field generation string|integer
---@field expanded boolean
---@field explicit boolean

---@class ForgeDiffController
---@field pending table<string, ForgeDiffIntent>
---@field visible table<integer, ForgeDiffDemand[]>
---@field demand table<string, ForgeDiffDemand>
---@field closed boolean
---@field port? ForgeDiffPort
local Controller = {}
Controller.__index = Controller

---Create one owner per document, shared across its windows.
---@param port? ForgeDiffPort
---@return ForgeDiffController
function M.attach(port)
  return setmetatable({ pending = {}, visible = {}, demand = {}, closed = false, port = port }, Controller)
end

---Admit one acquisition per incarnation. Repeated toggles change only its intent.
---@param id string
---@param generation string|integer
---@param command "toggle"|"open"|"close"|"load"
---@return ForgeDiffIntent? request Only the first caller starts acquisition.
function Controller:request(id, generation, command)
  if self.closed then return end
  local current = self.pending[id]
  if current and current.generation == generation then
    if command ~= "load" then current.explicit = true end
    if command == "toggle" then current.expanded = not current.expanded
    elseif command ~= "load" then current.expanded = command == "open" end
    return
  end
  self.pending[id] = nil
  if command == "close" then return end
  local request = { id = id, generation = generation, expanded = command ~= "load", explicit = command ~= "load" }
  self.pending[id] = request
  return request
end

---Retire only the request that completed. A superseded callback owns no fold.
---@param request ForgeDiffIntent
---@return boolean
function Controller:finish(request)
  if self.pending[request.id] ~= request then return false end
  self.pending[request.id] = nil
  return true
end

---Capture an absolute command against the current host revision. Only its own
---receipt can retire a choice, even when another window sends an opposite choice.
---@param command ForgeDiffCommand
function Controller:dispatch(command)
  if self.closed then return end
  local port = assert(self.port)
  local sequence = port.next_sequence()
  local revision = port.revision()
  local intent
  if command.kind == "set_open" then
    intent = { id = command.node.id, generation = command.node.generation, sequence = sequence,
      expanded = command.open, explicit = true }
    self.pending[intent.id] = intent
  elseif command.kind == "demand" then
    self.demand[command.node.id] = command
  end
  local completed = false
  local function done(receipt)
    if completed or self.closed or receipt.sequence ~= sequence then return end
    completed = true
    if intent and not self:finish(intent) then return end
    if command.kind == "demand" and self.demand[command.node.id] ~= command then return end
    if receipt.revision > port.revision() then port.recover() end
  end
  local ok, failure = pcall(port.send, { document = port.document, instance_id = port.instance_id,
    revision = revision, sequence = sequence, command = command }, done)
  if not ok then
    done({ sequence = sequence, revision = revision, failure = tostring(failure) })
    error(failure, 0)
  end
end

---@param node ForgeDiffNode
---@param visible_open boolean
function Controller:toggle(node, visible_open)
  local current = self.pending[node.id]
  if current and current.generation == node.generation then visible_open = current.expanded end
  self:dispatch({ kind = "set_open", node = node, open = not visible_open })
end

---Replace a window's observations and coalesce equal extents across all windows.
---@param window integer
---@param demand ForgeDiffDemand[]
function Controller:viewport(window, demand)
  if self.closed then return end
  if #demand == 0 then self.visible[window] = nil else self.visible[window] = demand end
  for _, command in ipairs(demand) do
    local prior = self.demand[command.node.id]
    local intent = self.pending[command.node.id]
    if not (intent and intent.generation == command.node.generation and not intent.expanded)
      and (not prior or prior.node.generation ~= command.node.generation or prior.loaded_rows < command.loaded_rows) then
      self:dispatch(command)
    end
  end
end

---@param node ForgeDiffNode
function Controller:retire(node)
  local intent, demand = self.pending[node.id], self.demand[node.id]
  if intent and intent.generation == node.generation then self.pending[node.id] = nil end
  if demand and demand.node.generation == node.generation then self.demand[node.id] = nil end
  for window, commands in pairs(self.visible) do
    for index = #commands, 1, -1 do
      local current = commands[index].node
      if current.id == node.id and current.generation == node.generation then table.remove(commands, index) end
    end
    if #commands == 0 then self.visible[window] = nil end
  end
end

function Controller:close()
  if self.closed then return end
  self.closed = true
  self.pending, self.demand, self.visible = {}, {}, {}
  if self.port then self.port.detach() end
end

---Stage the latest intent before projecting the body so both appear in one commit.
---@param request ForgeDiffIntent
---@param projection {choice:table<string, boolean>}
---@param publish fun():table
---@return table
function M.publish(request, projection, publish)
  local previous = projection.choice[request.id]
  projection.choice[request.id] = not request.expanded
  local ok, result = pcall(publish)
  if not ok or result.kind ~= "Applied" then projection.choice[request.id] = previous end
  if not ok then error(result, 0) end
  return result
end

---Get one-based inclusive demand bounds with one window of lookahead.
---@param window integer
---@return integer first
---@return integer last
function M.viewport(window)
  local bounds = vim.api.nvim_win_call(window, function()
    local last = vim.fn.line("w$") + vim.api.nvim_win_get_height(window)
    return { vim.fn.line("w0"), math.min(vim.api.nvim_buf_line_count(0), last) }
  end)
  return bounds[1], bounds[2]
end

---Return the last visible source row of an embedded page, excluding closed ancestors.
---@param metadata table
---@param id string
---@return integer? row Zero-based boundary, or nil when the body is hidden.
function M.boundary(metadata, id)
  local last
  for _, fold in ipairs(metadata.fold or {}) do
    if fold.id == id then last = fold["end"].position.row - 1 break end
  end
  if not last then return end
  for _, fold in ipairs(metadata.fold or {}) do
    if fold.closed and fold.start.row <= last and last < fold["end"].position.row then return end
  end
  return last
end

return M
