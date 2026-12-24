local M = {}
local MAX_FRAME_BYTES = 16 * 1024 * 1024
local MAX_PENDING_FRAMES = 4096
local MAX_BATCH_BYTES = 256 * 1024
local MAX_BATCH_FRAMES = 16

-- One drain callback stops after this long so redraw and input run between batches.
local BATCH_BUDGET_NS = 4 * 1000 * 1000

local drain

local function schedule(state)
  if state.scheduled or state.draining or state.closed then return end
  state.scheduled = true
  vim.schedule(function() drain(state) end)
end

--- Continues a slow backlog from a timer: callbacks queued with `vim.schedule` run back to back,
--- so a rescheduled drain would hold the main loop until the queue emptied. Cheap batches keep
--- the scheduled path, because a timer tick per batch would cap throughput.
local function continue_later(state)
  if state.scheduled or state.closed then return end
  state.scheduled = true
  vim.defer_fn(function() drain(state) end, 1)
end

local function fail(state, message)
  state.failure = message
  state.queue, state.parts = {}, {}
  state.head, state.tail, state.bytes, state.partial_bytes = 1, 0, 0, 0
  schedule(state)
end

function M.new(options)
  assert(type(options.handle_message) == "function" and type(options.decode) == "function", "receive handlers are required")
  return {
    options = options, queue = {}, parts = {}, head = 1, tail = 0,
    bytes = 0, partial_bytes = 0, scheduled = false, closed = false,
  }
end

function M.push(state, chunk)
  if state.closed or state.failure then return false end
  if state.ending then fail(state, "stdout arrived after the process exited") return false end
  if type(chunk) ~= "string" then return true end
  local offset = 1
  while offset <= #chunk do
    state.frame_started = state.frame_started or vim.uv.hrtime()
    local newline = chunk:find("\n", offset, true)
    local finish = newline and newline - 1 or #chunk
    local length = finish - offset + 1
    if state.partial_bytes + length + (newline and 1 or 0) > MAX_FRAME_BYTES
      or state.tail - state.head + 1 >= MAX_PENDING_FRAMES
    then
      fail(state, "Forge receive admission limit exceeded")
      return false
    end
    if length > 0 then
      state.parts[#state.parts + 1] = chunk:sub(offset, finish)
      state.partial_bytes = state.partial_bytes + length
      state.bytes = state.bytes + length
      if #state.parts >= 128 then state.parts = { table.concat(state.parts) } end
    end
    if not newline then break end
    state.tail = state.tail + 1
    state.queue[state.tail] = { line = table.concat(state.parts), bytes = state.partial_bytes + 1, first_byte_at = state.frame_started,
      received_at = vim.uv.hrtime() }
    state.bytes = state.bytes + 1
    state.parts, state.partial_bytes = {}, 0
    state.frame_started = nil
    offset = newline + 1
    schedule(state)
  end
  return true
end

function M.finish(state, result)
  if state.closed or state.failure then return end
  state.ending = { result = result }
  if state.partial_bytes > 0 then
    fail(state, "Forge stdout ended inside a frame")
  else
    schedule(state)
  end
end

function M.close(state)
  state.closed = true
  state.queue, state.parts = {}, {}
  state.head, state.tail, state.bytes, state.partial_bytes = 1, 0, 0, 0
  state.ending = nil
end

local function handle_batch(state)
  local frames, bytes = 0, 0
  local batch_started, over_budget = vim.uv.hrtime(), false
  while state.head <= state.tail and frames < MAX_BATCH_FRAMES do
    local frame = state.queue[state.head]
    if frames > 0 and bytes + frame.bytes > MAX_BATCH_BYTES then break end
    if frames > 0 and vim.uv.hrtime() - batch_started >= BATCH_BUDGET_NS then
      over_budget = true
      break
    end
    local decode_started = vim.uv.hrtime()
    local timing = { received_at = frame.received_at, first_byte_at = frame.first_byte_at, bytes = frame.bytes,
      queue_wait_us = math.floor((decode_started - frame.received_at) / 1000) }
    local details = state.options.measure_decode and state.options.measure_decode() and timing or nil
    local ok, message, decode_error = pcall(state.options.decode, frame.line, details)
    timing.decode_us = math.floor((vim.uv.hrtime() - decode_started) / 1000)
    if not ok or not message then
      fail(state, tostring(decode_error or message or "Invalid Forge frame"))
      return
    end
    local handled, failure = pcall(state.options.handle_message, message, timing)
    if not handled then fail(state, tostring(failure)) return end
    if state.closed then return end
    if state.failure then return end
    state.queue[state.head] = nil
    state.head = state.head + 1
    state.bytes = state.bytes - frame.bytes
    frames, bytes = frames + 1, bytes + frame.bytes
  end
  if frames > 0 and state.options.consumed then
    local ok, failure = pcall(state.options.consumed, bytes, frames)
    if not ok then fail(state, tostring(failure)) return end
  end
  return over_budget
end

drain = function(state)
  state.scheduled = false
  if state.closed then return end
  if state.options.active and not state.options.active() then M.close(state) return end
  -- A notification can enter a nested editor loop. Keep ownership of the
  -- current prefix until the handler and credit acknowledgement both return.
  state.draining = true
  local over_budget = not state.failure and handle_batch(state)
  state.draining = false
  if state.closed then return end
  if state.failure then
    local failure, ending = state.failure, state.ending
    M.close(state)
    if state.options.failed then state.options.failed(failure, ending and ending.result) end
    return
  end
  if state.head <= state.tail then
    if over_budget then continue_later(state) else schedule(state) end
  else
    state.queue, state.head, state.tail = {}, 1, 0
    if state.ending then
      local result = state.ending.result
      M.close(state)
      if state.options.finished then state.options.finished(result) end
    end
  end
end

return M
