local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local notify = dofile("nvim/plugins/forge/tests/support/notify.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")

local text_fixture = {}

function text_fixture.open()
  local fixture = { requests = {}, notices = notify.capture() }
  local service = require("forge.text.service")
  local replacement = { recieve = "receive", teh = "the", i = "I" }
  stub(service, "initialize", function(_, callback)
    callback({ profile = "fixture", profile_revision = "revision" })
  end)
  stub(service, "correct", function(_, occurrence, _, callback)
    occurrence.profile = { profile = "fixture", profile_revision = "revision" }
    fixture.requests[#fixture.requests + 1] = { occurrence = occurrence, callback = callback }
    if not fixture.hold then
      local index = #fixture.requests
      vim.schedule(function() fixture.reply(index) end)
    end
  end)
  function fixture.reply(index, changes)
    local request = assert(fixture.requests[index], "missing correction request " .. index)
    local original = request.occurrence.context.original
    request.callback(vim.tbl_extend("force", {
      decision = replacement[original] and "replace" or "unchanged",
      occurrence = request.occurrence.id,
      original = original,
      replacement = replacement[original],
      profile = "fixture",
      profile_revision = "revision",
    }, changes or {}))
  end
  require("forge").setup({ text_correction = { enabled = true }, harper = { enabled = false } })
  vim.bo.filetype = "markdown"

  function fixture.type(keys)
    coroutine.yield({ keys = keys })
    if keys == "<Esc>" then
      fixture.until_condition(function() return vim.api.nvim_get_mode().mode == "n" end,
        "Escape did not leave Insert mode")
    end
  end
  function fixture.until_condition(condition, message)
    coroutine.yield({ condition = condition, message = message })
  end
  function fixture.wait(expected)
    fixture.until_condition(function() return buffer.text(0) == expected end,
      "expected " .. vim.inspect(expected))
  end
  return fixture
end

---Run successive interactions while the editor retains Insert mode between requests.
---The timer only checks conditions. Neovim itself handles the keys and emits the editor events.
function text_fixture.run(scenario)
  local thread = coroutine.create(scenario)
  local keys, condition, failure, finished
  local function advance()
    if condition then
      if not condition.condition() then
        assert(vim.uv.hrtime() < condition.deadline, condition.message .. "\nBuffer: " .. vim.inspect(buffer.text(0)))
        return
      end
      condition = nil
    end
    local ok, action = coroutine.resume(thread)
    if not ok then error(debug.traceback(thread, tostring(action)), 0) end
    if coroutine.status(thread) == "dead" then
      finished = true
    elseif action.condition then
      condition = action
      condition.deadline = vim.uv.hrtime() + 1000000000
    else
      keys = action.keys
    end
  end

  local feeding = false
  local timer = assert(vim.uv.new_timer())
  local active = true
  local tick = vim.schedule_wrap(function()
    if not active or finished or failure then return end
    if feeding and keys then
      keymap.feed(keys, "t")
      keys = nil
      return
    end
    if keys then return end
    local ok, message = pcall(advance)
    if not ok then failure = message end
    if feeding and (finished or failure) then keymap.feed("<Esc>", "t") end
  end)
  timer:start(0, 5, tick)
  local ok, message = pcall(function()
    while not finished and not failure do
      wait_until(function() return keys or finished or failure end, "text scenario stopped advancing", {
        timeout_ms = 1500,
      })
      if keys then
        local input = keys
        keys = nil
        feeding = true
        -- Keep the Insert loop alive while the next checkpoint waits for a reply.
        keymap.feed(input, "xt!")
        feeding = false
      end
    end
    assert(not failure, failure)
  end)
  active = false
  timer:stop()
  timer:close()
  if not ok then error(message, 0) end
end

return text_fixture
