-- Runs one mini.test file as a shard: every case in the file, or the cases the runner names,
-- sequentially in this headless Neovim. `.forge/checks/lua-tests.nu` launches it as
-- `nvim ... -l nvim/plugins/forge/tests/support/minitest_shard.lua <test file> [case ...]`, with the pinned
-- mini.test checkout on 'runtimepath', and runs shards in parallel with one another.
--
-- Report case starts to the runner. It owns the deadline and must see the live shard when
-- it collects the process tree, including the host in provider smoke tests.
local test_path = arg[1]
local selected = {}
for index = 2, #arg do selected[arg[index]] = true end
for _, plugin in ipairs({ "cursor-picker", "forge", "keyhelp" }) do
  vim.opt.rtp:append(vim.fs.abspath("nvim/plugins/" .. plugin))
end
assert(test_path, "usage: minitest_shard.lua <test file> [case]")

-- Session visits and other editor state must never reach the user's state directory.
local stdpath, state_directory = vim.fn.stdpath, vim.fn.tempname()
vim.fn.stdpath = function(kind) return kind == "state" and state_directory or stdpath(kind) end

local MiniTest = require("mini.test")
-- An empty script path keeps mini.test from sourcing a project `scripts/minitest.lua` instead.
MiniTest.setup({ script_path = "", silent = true })

-- A case's label is its description below the file name, such as `group | case`.
local function case_label(case) return table.concat(case.desc, " | ", 2) end

local collector = dofile("nvim/plugins/forge/tests/support/minitest_collect.lua")
local cases = collector.collect(MiniTest, test_path, selected)
if vim.env.FORGE_TEST_COLLECT then
  local file = assert(io.open(vim.env.FORGE_TEST_COLLECT, "w"))
  assert(file:write(vim.json.encode(collector.items(cases, test_path))))
  assert(file:close())
  os.exit(0)
end
if #cases == 0 then
  io.stderr:write(("No mini.test case in %s matches the selection\n"):format(test_path))
  os.exit(1)
end

local event_reporter
if vim.env.FORGE_TEST_EVENTS then
  local event_path = vim.env.FORGE_TEST_EVENTS
  event_reporter = dofile("nvim/plugins/forge/tests/support/minitest_events.lua").new(cases, test_path, function(event)
    local file = assert(io.open(event_path, "a"))
    assert(file:write(vim.json.encode(event) .. "\n"))
    assert(file:flush())
    assert(file:close())
  end, vim.uv.hrtime)
end
local stdout_reporter = MiniTest.gen_reporter.stdout({ quit_on_finish = false })
local started_case_number, finished = nil, false
local reporter = {
  start = stdout_reporter.start,
  update = function(case_number)
    if event_reporter then event_reporter:update(case_number) end
    if case_number ~= started_case_number then
      started_case_number = case_number
      local label = case_label(cases[case_number])
      if vim.env.FORGE_TEST_PROGRESS then
        local file = assert(io.open(vim.env.FORGE_TEST_PROGRESS, "w"))
        assert(file:write(vim.json.encode({ case = label, index = case_number })))
        assert(file:close())
      end
    end
    stdout_reporter.update(case_number)
  end,
  finish = function()
    stdout_reporter.finish()
    finished = true
  end,
}

MiniTest.execute(cases, { reporter = reporter })
while not finished do vim.wait(1000, function() return finished end, 10) end

local failed = vim.iter(cases):any(function(case) return #case.exec.fails > 0 end)
os.exit(failed and 1 or 0)
