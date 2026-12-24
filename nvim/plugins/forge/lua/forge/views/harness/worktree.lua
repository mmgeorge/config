local client = require("forge.client")
local navigation = require("forge.views.harness.session_navigation")
local notifications = require("forge.infra.notifications")
local rpc = require("forge.rpc")
local M = {}

---@class ForgeWorktreeHandoff
---@field session_id string
---@field prompt ForgePromptDraft
---@field workspace? string

---@class ForgeNewWorktreePrompt
---@field workspace string
---@field initial_prompt string

---@param state ForgeHarnessViewState
---@param prompt ForgePromptDraft
---@param take fun(state:ForgeHarnessViewState):fun()
function M.start(state, prompt, take)
  local session = assert(state.session)
  local buffer = assert(state.composer_buf)
  local tick = vim.api.nvim_buf_get_changedtick(buffer)
  local workspace = session.workspace or vim.fn.getcwd()
  local generation, epoch = client.host_get_generation(), state.runtime_epoch
  local function current()
    return client.host_get_generation() == generation and state.runtime_epoch == epoch
      and state.session and state.session.id == session.id and not state.host_error
  end
  require("forge.views.status.worktree").from_current(workspace, function(create)
    if not current() or state.composer_buf ~= buffer or not vim.api.nvim_buf_is_valid(buffer)
      or vim.api.nvim_buf_get_changedtick(buffer) ~= tick then
      notifications.warn("The session or draft changed. Submit /worktree again.", "ForgeHarness")
      return
    end
    local restore = take(state)
    rpc.active.stop(session.id, {}, function(result, failure)
      if failure or not result or result.stopped ~= session.id or client.host_get_generation() ~= generation then
        restore()
        notifications.error(failure or "Could not confirm session stop", "ForgeHarness")
        return
      end
      navigation.session_stopped(session.id, result.runtime_epoch, function() end)
      require("forge.integrations.worktree_name").request(workspace, prompt.text, function(name)
        create(name, { session_id = session.id, prompt = prompt })
      end, restore)
    end)
  end)
end

---Claim the private prompt once. Never interpret its text as a startup or slash command.
---@param receipt string
function M.receive(receipt)
  local function finish(reason)
    local file = io.open(receipt, "r+")
    if file then
      local message = reason and ("error " .. tostring(reason):gsub("[\r\n]", " "))
        or (vim.env.WEZTERM_PANE .. " " .. vim.fn.getpid())
      file:write(message, "\n")
      file:close()
    end
    if reason then notifications.error(reason, "ForgeHarness") end
  end
  local path = receipt .. ".prompt"
  local file, failure = io.open(path, "rb")
  if not file then finish(failure) return end
  local contents = file:read("*a")
  file:close()
  local claimed, reason = vim.uv.fs_unlink(path)
  if not claimed then finish(reason) return end
  local ok, request = pcall(vim.json.decode, contents)
  if not ok or type(request) ~= "table"
    or type(request.workspace) ~= "string" or not navigation.same_workspace(request.workspace, vim.fn.getcwd()) then
    finish("Invalid worktree prompt or checkout")
    return
  end
  local open_view = require("forge.views.harness.open_view")
  if request.session_id == nil and type(request.initial_prompt) == "string" and vim.trim(request.initial_prompt) ~= "" then
    open_view.new_session(nil, {
      initial_prompt = request.initial_prompt, open_mode = "tab",
      reuse_empty_tab = vim.g.forge_worktree_receipt == receipt,
      prompt_completed = finish, expected_workspace = request.workspace,
    })
    return
  end
  if type(request.session_id) ~= "string" then return finish("Missing worktree session") end
  open_view.open(request.session_id, true, {
    on_error = finish,
    on_ready = function()
      local state = require("forge.session").harness_by_id[request.session_id]
      local transcript_view = state and state.transcript_view
      if not transcript_view then finish("Harness did not open the requested session") return end
      transcript_view.when_rendered(function(rendered)
        if not rendered or state.transcript_view ~= transcript_view or not state.session
          or state.session.id ~= request.session_id or not navigation.same_workspace(state.session.workspace, request.workspace)
          or not open_view.submit_initial_prompt(state, request.prompt, finish) then
          finish("Could not submit the prompt in the requested worktree")
        end
      end)
    end,
  })
end

return M
