-- A draft belongs to a workspace and comparison. Status and the editor can share it.
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer_support = dofile("nvim/lua/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local eq = MiniTest.expect.equality
local cwd = "D:/ai-commit-fixture"
local T = MiniTest.new_set({
  hooks = isolation.hooks({
    post_case = function()
      local ai_commit = package.loaded["forge.integrations.ai_commit"]
      if ai_commit then ai_commit.reset_provider() end
    end,
  }),
})

-- Advance progress explicitly after model selection. Stopping a watcher removes its callback.
local function manual_spinner()
  local pending = {}
  stub(require("forge.render.spinner"), "watch", function(current, update)
    pending[update] = current
    update("⠋")
    return function() pending[update] = nil end
  end)
  return function()
    local count = 0
    for update, current in pairs(pending) do
      count = count + 1
      if current() then update("⠙") end
    end
    return count
  end
end

local function fixture()
  local ai = require("forge.integrations.ai_commit")
  local settings = require("forge.integrations.commit_settings")
  stub(settings, "request", function(_, _, callback) callback({ settings = {} }) end)
  stub(settings, "selection", function()
    local choice = { model = "fixture-model", thinking = "low", service_tier = "fast" }
    return { provider = "fixture_beta", model = choice.model, reasoning_effort = choice.thinking,
      service_tier = choice.service_tier }, choice
  end)
  local requests = {}
  ai.set_provider({ request_async = function(params, callback)
    local request = { params = params, finish = callback, cancelled = false }
    requests[#requests + 1] = request
    return function() request.cancelled = true end
  end })
  local function take(comparison)
    local request = assert(table.remove(requests, 1), "missing " .. comparison .. " request")
    eq(request.params.operation, "generate")
    eq(request.params.comparison, comparison)
    return request
  end
  return { ai = ai, settings = settings, notices = notify.capture(), step = manual_spinner(),
    requests = requests, take = take }
end

local function ready(message)
  return { state = "ready", message = message }
end

local function cache(test, workspace, message)
  test.ai.ensure(workspace)
  test.take("status").finish(ready(message))
end

local function open_draft(submit)
  require("forge.views.status.commit_draft").open(vim.api.nvim_get_current_win(), cwd, nil, {
    { id = 1, generation = 1, section = "staged", change = "modified", path = "tracked.txt",
      untracked = false, stats = { state = "unknown" }, header = {} },
  }, submit)
  return vim.api.nvim_get_current_buf()
end

local function open_status(document, source)
  local context = require("forge.views.status.status_context").attach({
    document_id = document, workspace = cwd,
    is_alive = function() return true end,
    capture_input = function() error("unexpected input") end,
    is_input_current = function() return true end,
    get_about_source = function() return vim.deepcopy(source) end,
    present = function() end,
  })
  MiniTest.finally(function() pcall(context.close) end)
  return context
end

local function regeneration_key(context)
  local replica = require("forge.buffer").open("about-command")
  replica.status = "Applied"
  local commands = require("forge.document_commands").attach(replica, {
    view = "status",
    handler = require("forge.views.status.status_context").producer_handlers({
      workspace = cwd, is_alive = function() return true end, context = function() return context end,
    }),
  })
  MiniTest.finally(function()
    pcall(commands.close)
    pcall(require("forge.buffer").close, replica)
  end)
  return keymap.get("<C-a>", { buffer = replica.buffer }).callback
end

T["last_consumer_cancels_shared_generation"] = function()
  local test = fixture()
  local first = assert(test.ai.ensure(cwd))
  local second = assert(test.ai.ensure(cwd))
  local request = test.take("status")
  eq(#test.requests, 0)
  first()
  eq(request.cancelled, false)
  second()
  eq(request.cancelled, true)
  eq(test.ai.state(cwd, "HEAD"), nil)
end

T["draft_joins_status_and_submits_only_the_message"] = function()
  local test = fixture()
  test.ai.ensure(cwd, { ignored_paths = { "excluded.txt" } })
  local request = test.take("status")
  eq(request.params.ignored_paths, { "excluded.txt" })
  local submitted
  local buffer = open_draft(function(message) submitted = message end)
  local footer = { "", "# Changes to be committed:", "#\tmodified:   tracked.txt" }
  eq(vim.list_slice(buffer_support.lines(buffer), 2), footer)
  request.finish(ready("reused draft"))
  eq(buffer_support.lines(buffer), { "reused draft", unpack(footer) })
  keymap.invoke("<C-c><C-c>")
  eq(submitted, "reused draft")
  buffer = open_draft(function() error("unexpected submit") end)
  eq(buffer_support.lines(buffer), { "reused draft", unpack(footer) })
  keymap.invoke("q")
  eq(#test.requests, 0)
  test.notices:assert_none()
end

T["reopened_status_reuses_the_cached_draft_after_staging"] = function()
  local test = fixture()
  cache(test, cwd, "cached draft")
  local source = { head = "fixture-head", file = { { id = 1, generation = 1, section = "staged" } } }
  local context = open_status("first-status", source)
  context.generate_about()
  eq(context.about.message, "cached draft")
  context.close()
  source.file[2] = { id = 2, generation = 1, section = "staged" }
  context = open_status("reopened-status", source)
  context.generate_about()
  eq(context.about.message, "cached draft")
  eq(#test.requests, 0)
end

T["manual_status_regeneration_transfers_the_waiting_editor"] = function()
  local test = fixture()
  local context = open_status("status", { head = "head", file = { { id = 1, generation = 1, section = "staged" } } })
  local regenerate = regeneration_key(context)
  regenerate()
  local previous = test.take("status")
  local editor = buffer_support.scratch()
  test.ai.populate_commit_buffer_when_ready(editor, cwd)
  regenerate()
  eq(previous.cancelled, true)
  previous.finish(ready("obsolete"))
  eq(context.about.state, "generating")
  eq(buffer_support.line(editor, 1) == "obsolete", false)
  test.take("status").finish(ready("replacement"))
  eq(context.about.message, "replacement")
  eq(buffer_support.line(editor, 1), "replacement")
end

T["regeneration_preserves_cursor_and_comments_and_ignores_superseded_results"] = function()
  local test = fixture()
  cache(test, cwd, "old draft")
  local editor = buffer_support.scratch({ "", "# Git comment" })
  test.ai.populate_commit_buffer_when_ready(editor, cwd)
  eq(buffer_support.line(editor, 1), "old draft")
  vim.api.nvim_set_current_buf(editor)
  vim.api.nvim_win_set_cursor(0, { 3, 4 })
  test.ai.populate_commit_buffer_when_ready(editor, cwd, true)
  local first = test.take("staged")
  eq(first.params.ignored_paths, {})
  test.step()
  eq(buffer_support.line(editor, 1), "⠙ Generating with fixture-model · thinking low · fast")
  eq(vim.api.nvim_win_get_cursor(0), { 3, 4 })
  test.ai.populate_commit_buffer_when_ready(editor, cwd, true)
  eq(first.cancelled, true)
  first.finish(ready("obsolete"))
  test.step()
  eq(buffer_support.line(editor, 1), "⠙ Generating with fixture-model · thinking low · fast")
  test.take("staged").finish(ready("staged subject\n\nstaged body"))
  eq(buffer_support.lines(editor), { "staged subject", "", "staged body", "", "# Git comment" })
  eq(test.step(), 0)
end

T["editor_without_status_generates_only_on_explicit_request"] = function()
  local test = fixture()
  local editor = buffer_support.scratch()
  test.ai.populate_commit_buffer_when_ready(editor, cwd)
  eq(#test.requests, 0)
  test.ai.populate_commit_buffer_when_ready(editor, cwd, true)
  test.take("staged").finish(ready("explicit draft"))
  eq(buffer_support.line(editor, 1), "explicit draft")
end

T["edited_subject_survives_late_success_and_failure"] = function()
  local test = fixture()
  local editor = buffer_support.scratch()
  for _, result in ipairs({ "success", "failure" }) do
    test.ai.populate_commit_buffer_when_ready(editor, cwd, true)
    local request = test.take("staged")
    local subject = "edited before " .. result
    vim.api.nvim_buf_set_lines(editor, 0, 1, false, { subject })
    if result == "success" then request.finish(ready("late replacement"))
    else request.finish(nil, "provider failed") end
    eq(buffer_support.line(editor, 1), subject)
  end
  eq(test.notices:messages(), { "Commit generation failed: provider failed" })
  eq(test.notices[1].level, vim.log.levels.ERROR)
end

T["failure_and_empty_result_restore_the_subject_and_stop_animation"] = function()
  local test = fixture()
  local editor = buffer_support.scratch({ "old subject" })
  test.ai.populate_commit_buffer_when_ready(editor, cwd, true)
  test.take("staged").finish({ state = "none" })
  eq(buffer_support.line(editor, 1), "old subject")
  eq(test.step(), 0)
  test.notices:assert_none()
  test.ai.populate_commit_buffer_when_ready(editor, cwd, true)
  test.take("staged").finish(nil, "generation failed")
  eq(buffer_support.line(editor, 1), "old subject")
  eq(test.step(), 0)
end

T["writing_or_closing_detaches_the_last_editor"] = function()
  local test = fixture()
  local editor = buffer_support.scratch({ "saved subject" })
  test.ai.populate_commit_buffer_when_ready(editor, cwd, true)
  local write = test.take("staged")
  vim.api.nvim_exec_autocmds("BufWritePre", { buffer = editor })
  eq(write.cancelled, true)
  write.finish(ready("late subject"))
  eq(buffer_support.line(editor, 1), "saved subject")
  test.ai.populate_commit_buffer_when_ready(editor, cwd, true)
  local closed = test.take("staged")
  vim.api.nvim_buf_delete(editor, { force = true })
  eq(closed.cancelled, true)
  closed.finish(ready("closed"))
  eq(test.step(), 0)
end

T["explicit_editor_generation_replaces_the_pending_status_draft"] = function()
  local test = fixture()
  test.ai.ensure(cwd)
  local request = test.take("status")
  local editor = buffer_support.scratch()
  test.ai.populate_commit_buffer_when_ready(editor, cwd)
  test.ai.populate_commit_buffer_when_ready(editor, cwd, true)
  eq(request.cancelled, true)
  test.take("staged").finish(ready("explicit wins"))
  request.finish(ready("late About"))
  eq(buffer_support.line(editor, 1), "explicit wins")
end

T["insert_keeps_shared_draft"] = function()
  local test = fixture()
  local about
  test.ai.ensure(cwd, {}, function(state) about = state end)
  local request = test.take("status")
  local editor = buffer_support.scratch({ "", "# Git comment" })
  test.ai.populate_commit_buffer_when_ready(editor, cwd)
  eq(#test.requests, 0)
  vim.api.nvim_set_current_buf(editor)
  keymap.feed("i<Esc>")
  eq(request.cancelled, false)
  request.finish(ready("shared draft"))
  eq(about.message, "shared draft")
  eq(buffer_support.line(editor, 1), "")
  eq(test.ai.state(cwd, "HEAD").message, "shared draft")
end

T["manual_input_cancels_staged_and_amend_only_in_the_edited_buffer"] = function()
  local test = fixture()
  local original = { "existing subject", "", "existing body", "# Git comment" }
  for _, comparison in ipairs({ "staged", "latest_commit" }) do
    local editor = buffer_support.scratch(original)
    test.ai.populate_commit_buffer_when_ready(editor, cwd, true, comparison == "latest_commit" and "latest_commit" or nil)
    local request = test.take(comparison)
    vim.api.nvim_exec_autocmds("InsertEnter", { buffer = buffer_support.scratch() })
    eq(request.cancelled, false)
    vim.api.nvim_set_current_buf(editor)
    keymap.feed("i<Esc>")
    eq(request.cancelled, true)
    eq(buffer_support.lines(editor), original)
    local manual = { "manual subject", "", "manual body", "# Git comment" }
    buffer_support.set(editor, manual)
    request.finish(ready("obsolete"))
    eq(buffer_support.lines(editor), manual)
  end
  test.notices:assert_none()
end

T["superseded_settings_resolution_never_starts_the_provider"] = function()
  local test = fixture()
  local resolution = {}
  stub(test.settings, "request", function(_, _, callback) resolution[#resolution + 1] = callback end)
  test.ai.ensure(cwd)
  local editor = buffer_support.scratch()
  test.ai.populate_commit_buffer_when_ready(editor, cwd)
  test.ai.populate_commit_buffer_when_ready(editor, cwd, true)
  resolution[1]({ settings = {} })
  eq(#test.requests, 0)
  resolution[2]({ settings = {} })
  test.take("staged").finish(ready("resolved replacement"))
  eq(buffer_support.line(editor, 1), "resolved replacement")
end

T["clear_releases_waiters_and_only_forgets_the_addressed_workspace"] = function()
  local test = fixture()
  local invalidated
  test.ai.ensure(cwd, {}, function(state) invalidated = state end)
  local pending = test.take("status")
  test.ai.clear(cwd)
  eq(invalidated.state, "none")
  pending.finish(ready("late draft"))
  eq(test.ai.state(cwd, "HEAD"), nil)
  cache(test, cwd, "new draft")
  cache(test, "D:/other-workspace", "other draft")
  test.ai.clear(cwd)
  eq(test.ai.state(cwd, "HEAD"), nil)
  eq(test.ai.state().message, "other draft")
  test.notices:assert_none()
end

T["bad_responses_report_an_error_and_keep_the_previous_draft"] = function()
  local test = fixture()
  cache(test, cwd, "new draft")
  for index, result in ipairs({ {}, ready("  "), { state = "error", error = "upstream rejection" }, "invalid", true }) do
    test.ai.ensure(cwd, { force = true })
    test.take("status").finish(result)
    local state = assert(test.ai.state(cwd, "HEAD"))
    eq(state.state, "error")
    eq(state.message, "new draft")
    eq(test.notices[index].level, vim.log.levels.ERROR)
  end
end

T["provider_startup_failure_reaches_the_user"] = function()
  local test = fixture()
  test.ai.set_provider({ request_async = function() error("request startup failed") end })
  test.ai.ensure(cwd)
  eq(test.ai.state(cwd, "HEAD").error:find("request startup failed", 1, true) ~= nil, true)
  eq(test.notices[1].level, vim.log.levels.ERROR)
end

T["native_generation_uses_the_saved_provider_without_initializing_a_conversation"] = function()
  local test = fixture()
  test.ai.reset_provider()
  local requests = mock_client.record()
  local chosen
  stub(require("forge.client"), "generation_request", function(params, callback, on_model, selection)
    chosen = { model = params.model, provider = selection.provider }
    on_model("selected-model (fixture_alpha)")
    callback(ready("fix: use recent Harness\n\nPreserve the body."))
  end)
  test.ai.ensure(cwd)
  eq(chosen, { provider = "fixture_beta" })
  eq(#requests, 0)
  local draft = assert(test.ai.state(cwd, "HEAD"))
  eq(draft.message, "fix: use recent Harness\n\nPreserve the body.")
  eq(draft.model, "selected-model (fixture_alpha) · fast")
end

T["unsupported_native_generation_exposes_the_capability_error"] = function()
  local test = fixture()
  test.ai.reset_provider()
  stub(require("forge.client"), "generation_request", function(_, callback)
    callback(nil, "Unsupported provider capability: text_generation")
  end)
  test.ai.ensure(cwd)
  eq(test.ai.state(cwd, "HEAD").error, "Unsupported provider capability: text_generation")
  eq(test.notices[1].level, vim.log.levels.ERROR)
end

return T
