-- One smoke per selectable provider. Keep feature regressions in host-free Lua or Rust.
-- Neovim, Forge and the native adapter run for real. Only the provider CLI is scripted.
local MiniTest = require("mini.test")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local host = dofile("nvim/plugins/forge/tests/support/host.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local T = MiniTest.new_set()

local function smoke(provider)
  local root = vim.fn.getcwd()
  local peer = vim.fs.joinpath(root, "nvim/plugins/forge/tests/fixtures/provider_smoke", provider .. ".cjs")
  local workspace = temp.directory("provider-smoke")
  MiniTest.finally(function() pcall(vim.fn.chdir, root) end)
  local started = host.start({ config = true })
  local controller = require("forge.views.harness.controller")
  local state = require("forge.session").harness
  local errors = {}
  stub(require("forge.infra.notifications"), "error", function(message) errors[#errors + 1] = message end)
  stub(controller, "resolve_runtime_model", function() end)
  -- Only the interactive provider has a scripted peer. Utility may select a different CLI.
  stub(require("forge.views.harness.session_name"), "rename", function() end)
  vim.fn.chdir(workspace)
  require("forge").setup({ harness = {
    provider = provider, effort = "default", config_dir = started.config,
    providers = { [provider] = { command = { vim.fn.exepath("node"), peer }, selectable = true } },
  } })
  require("forge.views.harness").open()
  wait_until(function()
    return state.ready and state.session and state.presentation and state.presentation.ready
  end, "Harness documents did not open",
    { timeout_ms = 4000, errors = errors })
  MiniTest.expect.equality(state.session.provider, provider)

  buffer.set(state.composer_buf, { "FORGE_SMOKE_PROMPT" })
  controller.submit()
  wait_until(function()
    return buffer.text(state.transcript_buf):find("FORGE_SMOKE_REPLY_" .. provider, 1, true)
  end, provider .. " reply did not reach the transcript", {
    timeout_ms = 3500, errors = errors, context = function() return buffer.text(state.transcript_buf) end,
  })
  assert(host.stop(), "Forge did not exit")
end

-- requires-forge-host
T["smoke_antigravity"] = function() smoke("antigravity") end

-- requires-forge-host
T["smoke_claude"] = function() smoke("claude") end

-- requires-forge-host
T["smoke_codex"] = function() smoke("codex") end

-- requires-forge-host
T["smoke_copilot"] = function() smoke("copilot") end

return T
