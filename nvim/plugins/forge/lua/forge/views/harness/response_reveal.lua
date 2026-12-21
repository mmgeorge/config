local layout = require("forge.views.harness.layout")

---@class HarnessResponseReveal
---@field exchange? string Exchange whose progress or completion is being followed.
---@field newest? string Newest exchange seen in transcript order.
---@field settled boolean Whether that exchange had completed.
---@field revision? integer Last observed transcript revision.
---@field owner HarnessPresentation
---@field following? table<integer, true> Windows at the bottom before the first edit in a sync.
---@field deferred? table<integer, true> Windows awaiting a completed response in a hidden tab.
local Reveal = {}
Reveal.__index = Reveal

---@param owner HarnessPresentation
---@return HarnessResponseReveal
function Reveal.new(owner)
  return setmetatable({ settled = false, owner = owner }, Reveal)
end

---Sample once per sync so the first patch cannot displace the bottom for the rest of the batch.
function Reveal:capture()
  if self.following or not self.owner.auto_scroll_timeline then return end
  local buffer = self.owner.transcript.buffer
  self.following = {}
  for window in pairs(self.owner.views) do
    if vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == buffer
      and layout.at_tail(buffer, window) then
      self.following[window] = true
    end
  end
end

---Follow live output or reveal a complete response in windows that were at the bottom.
---@param reset? boolean Adopt initial or switched history without revealing it.
---@param handoff? boolean A queued turn will immediately replace the completed exchange.
function Reveal:publish(reset, handoff)
  local document = self.owner.transcript
  if not reset and self.revision == document.revision and not self.deferred then
    self.following = nil
    return
  end
  local target = self:target(document)
  local follow = target.live and self.revision ~= document.revision
  local deferred = self.exchange == target.exchange and self.deferred or nil
  local completed = target.settled and (self.exchange ~= target.exchange or not self.settled or deferred)
  local windows = deferred or self.following
  self.exchange, self.newest = target.exchange, target.newest
  self.settled, self.revision = target.settled, document.revision
  self.following, self.deferred = nil, nil
  if reset or not self.owner.auto_scroll_timeline or not windows then return end
  if follow or (completed and target.first_row and not handoff) then
    self:show(windows, target)
  end
end

---Defer completed responses in hidden tabs and leave active selections intact.
function Reveal:show(windows, target)
  local tabpage = vim.api.nvim_get_current_tabpage()
  local current = vim.api.nvim_get_current_win()
  local selecting = vim.fn.mode():match("^[vV\22sS\19]")
  for window in pairs(windows) do
    if self.owner.views[window] and vim.api.nvim_win_is_valid(window)
      and vim.api.nvim_win_get_buf(window) == self.owner.transcript.buffer and not (window == current and selecting) then
      if target.settled and vim.api.nvim_win_get_tabpage(window) ~= tabpage then
        self.deferred = self.deferred or {}
        self.deferred[window] = true
      else
        self:position(window, target)
      end
    end
  end
end

---Keep the prompt visible when the completed exchange exceeds the window.
function Reveal:position(window, target)
  local buffer = self.owner.transcript.buffer
  if target.settled then
    local height = vim.api.nvim_win_get_height(window) - (vim.wo[window].winbar ~= "" and 1 or 0)
    local measured = vim.api.nvim_win_text_height(window, { start_row = target.first_row, end_row = target.last_row })
    if measured.all > height then
      layout.position_prompt(window, target.first_row + 1, target.prompt_fill, height)
      return
    end
  end
  if target.last_row < vim.api.nvim_buf_line_count(buffer) - 1 then
    layout.position_exchange_end(window, target.last_row + 1)
  elseif target.live then
    layout.follow_tail(buffer, window)
  else
    layout.position_tail(buffer, window)
  end
end

---Select the live exchange, retaining its bounds through settlement until a newer exchange opens.
local function exchange_range(sequence, reveal)
  local finish = sequence:count() - 1
  local newest, previous
  for index = finish, 0, -1 do
    local block = sequence:at(index)
    local node = block.entry.metadata.node
    if node and node ~= vim.NIL and node.kind == "exchange" and (not node.parent or node.parent == vim.NIL) then
      newest = newest or { id = node.id, finish = finish }
      if node.lifecycle == "live" then return finish, newest.id end
      if node.id == reveal.exchange and newest.id == reveal.newest then previous = finish end
    end
    -- The projector puts a separator before each subsequent top-level exchange, including
    -- task continuations whose opening has no user prompt.
    if vim.endswith(block.id, ":separator") then finish = index - 1 end
  end
  if newest then return previous or newest.finish, newest.id end
  return sequence:count() - 1, nil
end

local function follows_output(document, parent)
  if not parent or parent == vim.NIL then return true end
  local block = document.block[document.node_owner[parent] or parent]
  local node = block and block.metadata.node
  return node and node ~= vim.NIL and node.kind == "thought" and (not node.parent or node.parent == vim.NIL)
end

---Find the rows belonging to the live or most recently completed exchange.
function Reveal:target(document)
  local prompt_row, response_row
  local complete_response = true
  local exchange, settled, live
  local prompt_fill = 0
  local finish, newest = exchange_range(document.sequence, self)
  for index = finish, 0, -1 do
    local block = document.sequence:at(index)
    local metadata = block.entry.metadata
    local node = metadata.node ~= vim.NIL and metadata.node
    -- Complete summary prose has a marker but no fold node. For prose inside a fold, the
    -- content owner gives its parent even when the block has no node of its own.
    local parent = metadata.content_node
    if node then parent = node.parent end
    local marker = metadata.layout and metadata.layout ~= vim.NIL and metadata.layout.marker
    if not exchange and not prompt_row and marker and marker ~= vim.NIL
      and marker.capture == "ForgeHarnessPrompt" and follows_output(document, parent) then
      -- A confirmed steer can be a child of live commentary.
      local _, row = document.sequence:position(block.id)
      prompt_row = row
    elseif not parent or parent == vim.NIL then
      if node and node.kind == "exchange" then
        if exchange then break end
        exchange, settled = node.id, node.lifecycle == "settled"
        live = node.lifecycle == "live"
      elseif exchange and marker and marker ~= vim.NIL and marker.capture == "ForgeHarnessPrompt" then
        local _, row = document.sequence:position(block.id)
        if document.show_exchange_timestamps and not prompt_row and metadata.exchange_opened_at_ms then prompt_fill = 1 end
        prompt_row = prompt_row or row
        break
      elseif not exchange and not prompt_row and marker and marker ~= vim.NIL
        and marker.capture == "ForgeHarnessResponse" and (not node or node.kind == "message") then
        local _, row = document.sequence:position(block.id)
        response_row = row
        complete_response = complete_response and block.entry.row_count > 0
          and (not node or node.display == "full" and not node.more)
      end
    end
  end
  local first_row
  if settled and response_row and complete_response then
    first_row = require("forge.buffer").physical_row(document, prompt_row or response_row)
  end
  local last_row = vim.api.nvim_buf_line_count(document.buffer) - 1
  if finish < document.sequence:count() - 1 then
    local _, next_row = document.sequence:position(document.sequence:at(finish + 1).id)
    last_row = require("forge.buffer").physical_row(document, next_row) - 1
  end
  return { exchange = exchange, newest = newest, live = live == true, settled = settled == true,
    first_row = first_row, last_row = last_row, prompt_fill = prompt_fill }
end

return Reveal
