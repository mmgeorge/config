local attachment = require("forge.shared.prompt.attachment")
local checks = require("forge.views.harness.checks")
local client = require("forge.client")
local command_set = require("forge.shared.view_command_set")
local composer_draft = require("forge.views.harness.composer")
local config = require("forge.infra.config")
local task_commands = require("forge.views.harness.task_commands")
local input_state = require("forge.views.harness.input_state")
local keymap_setup = require("forge.shared.keymap_setup")
local layout = require("forge.views.harness.layout")
local model_picker = require("forge.views.harness.model_picker")
local model_selection = require("forge.views.harness.model_selection")
local model_settings = require("forge.views.harness.model_settings")
local notifications = require("forge.infra.notifications")
local open_view = require("forge.views.harness.open_view")
local picker_host = require("forge.views.harness.picker_host")
local presentation = require("forge.views.harness.presentation")
local prompt_history = require("forge.views.harness.prompt_history")
local prompt_submission = require("forge.views.harness.prompt_submission")
local provider_picker = require("forge.views.harness.provider_picker")
local provider_usage = require("forge.views.harness.provider_usage")
local queue_editor = require("forge.views.harness.queue_editor")
local recap = require("forge.views.harness.recap")
local rollback = require("forge.views.harness.rollback")
local rpc = require("forge.rpc")
local session = require("forge.session")
local session_actions = require("forge.views.harness.session_actions")
local session_fork = require("forge.views.harness.session_fork")
local session_sync = require("forge.views.harness.session_sync")
local slash_command = require("forge.shared.prompt.slash_command")
local tabline = require("forge.views.harness.tabline")
local task_control = require("forge.views.harness.task")
local timeline_actions = require("forge.views.harness.timeline_actions")
local turn_control = require("forge.views.harness.turn_control")
local winbar = require("forge.views.harness.winbar")

local M = {}

local function close()
  local state = session.harness
  queue_editor.remember(state, composer_draft.trimmed_text(state.composer_buf))
  local workspace = require("forge.views.harness.workspace")
  local closed, failure = workspace.detach(state)
  if not closed then
    workspace.attach(state)
    if failure then error(failure, 0) end
    return
  end
  recap.clear(state)
  local tab_count = vim.fn.tabpagenr("$")
  tabline.clear(state.timeline_tab)
  if tab_count > 1 then
    vim.cmd("tabclose")
  else
    if state.composer_win and vim.api.nvim_win_is_valid(state.composer_win) then
      vim.api.nvim_win_close(state.composer_win, true)
    end
    vim.cmd("enew")
  end
  state.transcript_win = nil
  state.composer_win = nil
end

local function recover_unknown_input(state, entry)
  local owner, id, revision = state.input, entry.id, entry.revision
  local choices = { { label = "Discard local draft", value = "discard" } }
  picker_host.choose(state, "Unconfirmed submission", entry.error, choices, function(choice)
    if not choice then return end
    local current = owner and owner.entry_by_id[id]
    if state.input ~= owner or not current or current.revision ~= revision
      or not current.local_only or current.draft_state ~= "unknown" then
      notifications.warn("The original submission changed. Check the current queue.", "Harness message")
      return
    end
    input_state.discard_rejected(state, id)
  end, { empty_text = "No recovery choices" })
end

---Build one set for help and one per pane for bindings.
local function view_commands()
  local all, transcript, composer = command_set.new(), command_set.new(), command_set.new()
  local function register(id, run, options, pane)
    command_set.register(all, id, run, options)
    if pane ~= "composer" then command_set.register(transcript, id, run, options) end
    if pane ~= "transcript" then command_set.register(composer, id, run, options) end
  end
  register("ask", M.quote_selection, nil, "transcript")
  register("visual_line_with_gutter", function()
    local state = session.harness
    local presentation = state.presentation
    if vim.api.nvim_get_current_buf() ~= state.transcript_buf or not presentation
      or not presentation.ready or presentation.closed or presentation.failure then return end
    presentation.selection.start()
  end, nil, "transcript")
  -- Composer keys wait for paste callbacks queued before them. Capture the queue control at the
  -- key so a later Stop reservation cannot change which pause a deferred submission follows.
  local function after_paste(action)
    return require("forge.shared.prompt.paste").after_pending_paste(function()
      return session.harness.composer_buf
    end, function(origin)
      local state = session.harness
      if state ~= origin.state or state.composer_buf ~= origin.buffer
        or (state.session and state.session.id) ~= origin.session_id or state.runtime_epoch ~= origin.runtime_epoch then
        notifications.warn("The Harness composer changed before the action ran. The draft was kept.", "ForgeHarness")
        return
      end
      input_state.under_fence(state, origin.fence, action)
    end, function()
      local state = session.harness
      return { state = state, buffer = state.composer_buf, session_id = state.session and state.session.id,
        runtime_epoch = state.runtime_epoch, fence = input_state.control_fence(state) }
    end)
  end
  register("edit_queued", after_paste(function() M.edit_queued(-1) end), nil, "composer")
  register("next_queued", after_paste(function() M.edit_queued(1) end), nil, "composer")
  register("submit", after_paste(M.submit), nil, "composer")
  register("queue", after_paste(M.queue_submit), nil, "composer")
  register("steer", after_paste(M.steer_submit), nil, "composer")
  register("retry_input", function()
    local state = session.harness
    if state.queue_edit then
      notifications.error("Finish editing the queued message before retrying", "Harness message")
      return
    end
    for _, entry in ipairs(state.queue or {}) do
      if type(entry) == "table" and winbar.retries(entry) then
        if entry.local_only and entry.draft_state == "unknown" then recover_unknown_input(state, entry)
        else input_state.retry(state, entry) end
        return
      end
    end
    -- An interrupt pauses the queue; with no failed message to retry, the key resumes it.
    if state.input and state.input.suspended and #(state.queue or {}) > 0 then input_state.resume(state) end
  end, nil, "composer")
  register("cancel", function()
    local state = session.harness
    local buffer = vim.api.nvim_get_current_buf()
    if state.composer_buf ~= buffer then turn_control.cancel_turn() return end
    local session_id, epoch = state.session and state.session.id, state.runtime_epoch
    local agent_id = state.selected_agent_run_id
    local reserved = turn_control.reserve_stop()
    -- Run behind any paste and submit callbacks queued by earlier keys. Unlike submit, Stop is
    -- independent of edits made to the draft while the callback was waiting.
    vim.schedule(function()
      if state == session.harness and state.composer_buf == buffer and vim.api.nvim_buf_is_valid(buffer)
        and (state.session and state.session.id) == session_id and state.runtime_epoch == epoch
        and state.selected_agent_run_id == agent_id then
        turn_control.cancel_turn(reserved)
      elseif reserved then
        turn_control.withdraw_reserved_stop(reserved)
      end
    end)
  end)
  register("interrupt", turn_control.interrupt_turn, { bind_while_disabled = true, enabled = function(context)
    if context.can_interrupt_steering then return context.can_interrupt_steering() end
    return winbar.can_interrupt_steering(session.harness)
  end })
  register("toggle_write", task_commands.toggle_write)
  register("previous_prompt", function() timeline_actions.jump_prompt(-1) end)
  register("next_prompt", function() timeline_actions.jump_prompt(1) end)
  register("toggle_activity", function()
    local presentation = session.harness.presentation
    if presentation and presentation.expand_gap("toggle") then return end
    timeline_actions.toggle_activity()
  end)
  register("open_active", function()
    local state = session.harness
    if not state.session or state.initial_snapshot_pending then
      prompt_submission.report_uninitialized(state, "ForgeHarness")
    elseif session.active_session_id() == state.session.id then
      session.deactivate_session(state.session.id)
    else
      winbar.activate_for_editor(state)
    end
  end)
  register("fork_at", function()
    if open_view.admit_composer_input(session.harness) then rollback.open_fork_at_picker() end
  end)
  register("aside", function()
    local state = session.harness
    local buffer, window = state.composer_buf, state.composer_win
    if not (buffer and window and vim.api.nvim_win_is_valid(window)) then return end
    if state.queue_edit or state.selected_agent_run_id then
      notifications.warn("Compose /btw in the main Harness prompt outside queued editing", "ForgeHarness")
      return
    end
    if not open_view.admit_composer_input(state) then return end
    if not session_fork.supported(state.capability) then
      notifications.warn("The current provider does not support session fork", "ForgeHarness")
      return
    end
    vim.api.nvim_set_current_win(window)
    local first_line = vim.api.nvim_buf_get_lines(buffer, 0, 1, false)[1]
    if first_line == "/btw" then
      vim.api.nvim_buf_set_text(buffer, 0, #first_line, 0, #first_line, { " " })
    elseif not first_line:match("^/btw%s") then
      vim.api.nvim_buf_set_text(buffer, 0, 0, 0, 0, { "/btw " })
    end
    vim.api.nvim_win_set_cursor(window, { vim.api.nvim_buf_line_count(buffer), 0 })
    vim.cmd.startinsert({ bang = true })
  end)
  register("open_artifact", function() timeline_actions.open_artifact_picker() end)
  register("compact", function()
    local state = session.harness
    if open_view.admit_composer_input(state) and prompt_submission.admit_execution(state) then task_commands.compact() end
  end, nil, "transcript")
  register("status_details", function()
    local presentation = session.harness.presentation
    if presentation then presentation.status_view:open_details() end
  end)
  register("agent", function() timeline_actions.open_agent_picker() end)
  register("rename_session", session_actions.open_rename_session)
  register("sessions", function() session_actions.open_session_picker() end)
  register("last_session", session_actions.open_last_session)
  register("info", function() session_actions.open_info_picker() end)
  register("background", session_actions.open_background_picker)
  register("open_timeline", function(context)
    local presentation = session.harness.presentation
    if context and context.primary and presentation and presentation.expand_gap("open") then return end
    timeline_actions.open_timeline_entry()
  end, nil, "transcript")
  register("timeline_back", function()
    local jump = require("forge.infra.jump")
    if jump.back(vim.api.nvim_get_current_win()) then return end
    local state = session.harness
    local target = state.presentation and state.presentation.timeline_back_target()
    if target then
      timeline_actions.select_agent(target, "back")
    else
      jump.native_back()
    end
  end, nil, "transcript")
  for _, action in ipairs({ "toggle_visibility", "toggle_presentation", "toggle_context" }) do
    register(action, function()
      local presentation = session.harness.presentation
      if presentation then presentation.toggle_diff(action) end
    end, nil, "transcript")
  end
  register("reopen_question", function() session_sync.reopen_question() end)
  register("model", model_settings.select_model)
  register("effort_down", function() model_settings.change_effort(-1) end)
  register("effort_up", function() model_settings.change_effort(1) end)
  register("close", close)
  command_set.register(composer, "history_previous", function()
    if not composer_draft.navigate_completion("select_prev") then prompt_history.previous() end
  end)
  command_set.register(composer, "history_next", function()
    if not composer_draft.navigate_completion("select_next") then prompt_history.next() end
  end)
  return all, transcript, composer
end

---@param buf integer
---@param set? ForgeViewCommandSet
function M.attach_transcript(buf, set)
  if not buf or not vim.api.nvim_buf_is_valid(buf) then return end
  if not set then
    local _, transcript = view_commands()
    set = transcript
  end
  for _, key in ipairs(keymap_setup.view_keys_for("harness", "open_timeline")) do
    pcall(vim.keymap.del, "n", key, { buffer = buf })
  end
  keymap_setup.setup_view_keymaps(buf, "harness", set)
end

---Bind picker operations for a session-owned prompt.
local function bind_session_prompt_actions(editor)
  local prompt = require("forge.shared.prompt")
  local state = editor.target.session
  local function bind(id, present)
    if command_set.action(editor.commands, id) then return end
    command_set.register(editor.commands, id, function()
      prompt.open_picker(editor, present)
    end)
  end
  bind("open_artifact", function() timeline_actions.open_artifact_picker(state) end)
  bind("agent", function() timeline_actions.open_agent_picker(state) end)
  bind("sessions", function() session_actions.open_session_picker(state) end)
  bind("info", function() session_actions.open_info_picker(state) end)
  bind("reopen_question", function() session_sync.reopen_question(nil, state) end)
  bind("config", function() session_actions.open_config(editor) end)
  bind("permissions", function() session_actions.open_permissions(editor) end)
  bind("provider", function() session_actions.select_provider(state) end)
  bind("skills", function() session_actions.open_skill_picker(editor) end)
  bind("mcp", function() session_actions.open_mcp_picker(editor) end)
end

---Supply Harness operations to the shared prompt through plugin setup.
---@return ForgePromptControls
function M.prompt_controls()
  local ask = require("forge.views.harness.ask_model")
  local catalog = require("forge.views.harness.provider_catalog")
  return {
    session_selection = model_settings.prompt_selection,
    ask_selection = function(state) return ask.selection(state, state.model_list) end,
    configure_session = function(editor, selection, settled)
      model_settings.configure(selection, function(applied) settled(not applied) end, editor.target.session)
    end,
    change_effort = function(editor, direction) model_settings.change_effort(direction, editor.target.session) end,
    select_effort = model_settings.select_effort,
    select_provider = session_actions.choose_provider,
    open_config = function(editor, changed)
      local target = editor.target
      require("forge.views.harness.global_settings").open({
        window_list = { target.window }, control_win = target.window,
      }, { workspace = require("forge.shared.prompt").workspace(editor),
        provider = target.provider, on_model_change = changed })
    end,
    models = function(editor, callback) catalog.models(false, callback, editor.target.session) end,
    skills = function(editor, callback) catalog.skills(false, callback, editor.target.session) end,
    open_skills = provider_picker.open_skills,
    open_models = model_picker.open,
    configure_ask = ask.configure,
    configure_turn = function(state, selection, completed)
      input_state.submit(state, { text = "", attachments = {} }, "queue", selection, completed)
    end,
    step_discussion_effort = function(editor, direction, models, completed)
      local jumplist = require("forge.views.harness.model_jumplist")
      local prompt = require("forge.shared.prompt")
      jumplist.load(editor.target.provider, function(entries, failure)
        if failure then completed(nil, failure) return end
        local destination, source = jumplist.step(models, entries, prompt.selection(editor),
          direction, prompt.capability(editor))
        completed(destination and source and jumplist.change(source, destination) or nil)
      end)
    end,
    bind_session_actions = bind_session_prompt_actions,
  }
end

---Install session mappings once for the live transcript and composer.
---@param state ForgeHarnessPresentationState
function M.bind(state)
  local all, transcript, composer = view_commands()
  state.command_set = all
  require("forge.views.harness.composer").attach(state, composer)
  M.attach_transcript(state.transcript_buf, transcript)
end

---Install the composer mappings for a view that has no session yet.
---@param state ForgeHarnessPresentationState
function M.bind_pending_composer(state)
  local _, _, set = view_commands()
  command_set.register(set, "delete_completed_path", require("forge.shared.prompt").delete_path_or_character)
  keymap_setup.setup_view_keymaps(state.composer_buf, "harness", set)
end

local function handle_activation_command(state, command)
  if command == "/activate" then
    local session_id = state.session and state.session.id
    if type(session_id) ~= "string" or session_id == "" or state.initial_snapshot_pending then
      prompt_submission.report_uninitialized(state, "ForgeHarness")
      return
    end
    prompt_submission.leave_composer_insert(state)
    winbar.activate_for_editor(state)
  else
    prompt_submission.leave_composer_insert(state)
    session.deactivate_session()
  end
  require("forge.text").invalidate(state.composer_buf)
  composer_draft.set_text(state.composer_buf, "")
end

local unrecorded_commands = {
  ["/capabilities"] = function(state) require("forge.views.harness.capability_picker").open(picker_host.for_session(state), state) end,
  ["/info"] = function() session_actions.open_info_picker() end,
  ["/usage"] = function(state) provider_usage.open(state, picker_host.for_session(state)) end,
  ["/health"] = function(state) require("forge.views.harness.health_picker").open(picker_host.for_session(state), state.session.id) end,
  ["/context"] = function(state) require("forge.views.harness.context").open(state, picker_host.for_session(state)) end,
  ["/artifacts"] = function(state) timeline_actions.browse_artifacts(state) end,
  ["/queue clear"] = function(state) input_state.clear_queue(state) end,
  ["/bg"] = function() session_actions.open_background_picker() end,
}

local recorded_commands = {
  ["/tui"] = function(state) session_actions.toggle_tui_test(state) end,
  ["/effort"] = function() model_settings.select_effort() end,
  ["/model"] = function() model_settings.select_model() end,
  ["/provider"] = function() session_actions.select_provider() end,
  ["/checks"] = function(state) checks.open(state, picker_host.for_session(state)) end,
  ["/skills"] = function() session_actions.open_skill_picker() end,
  ["/instructions"] = function() session_actions.open_instruction_picker() end,
  ["/mcp"] = function() session_actions.open_mcp_picker() end,
  ["/clear"] = function() open_view.new_session(nil, { open_mode = "current" }) end,
  ["/questions"] = function() session_sync.reopen_question() end,
  ["/agents"] = function() timeline_actions.open_agent_picker() end,
  ["/last"] = function() session_actions.open_last_session() end,
  ["/compact"] = function() task_commands.compact() end,
  ["/permissions"] = function() session_actions.open_permissions() end,
  ["/sessions"] = function() session_actions.open_session_picker() end,
  ["/s"] = function() session_actions.open_session_picker() end,
  ["/config"] = function() session_actions.open_config() end,
}

---@param state ForgeHarnessPresentationState
---@param parsed ForgeHarnessSlashCommand
local function dispatch_slash_command(state, parsed)
  local text = assert(parsed.label)
  if text == "/detach" then
    local composer = state.composer_buf
    ---@cast composer integer
    local paths = attachment.capture(composer).attachments
    composer_draft.set_text(composer, "", paths)
    local options = {}
    for index, path in ipairs(paths) do
      options[#options + 1] = { label = attachment.filename(path), detail = path, value = index }
    end
    picker_host.choose(state, "Remove attachment", nil, options, function(index)
      if state.composer_buf ~= composer or not vim.api.nvim_buf_is_valid(composer)
        or not vim.deep_equal(paths, attachment.capture(composer).attachments) then return end
      table.remove(paths, index)
      attachment.restore(composer, paths)
    end, { empty_text = "No attached files" })
    return
  end
  local direct = unrecorded_commands[text]
  if direct then
    composer_draft.set_text(state.composer_buf, "")
    direct(state)
    return
  end
  if text == "/task" or text == "/plan" then
    composer_draft.set_text(state.composer_buf, "")
    if text == "/task" then task_control.open(state, picker_host.for_session(state), task_commands.apply)
    else task_control.plans(state, picker_host.for_session(state), false, task_commands.apply) end
    return
  end
  if text == "/task new" then
    composer_draft.set_text(state.composer_buf, "")
    task_control.new(picker_host.for_session(state), function(kind)
      if kind == "implement" then task_control.plans(state, picker_host.for_session(state), true, task_commands.apply)
      else rollback.restore_composer_prompt("/" .. kind .. " ") end
    end)
    return
  end
  if parsed.task then
    prompt_history.record(parsed.text)
    task_commands.apply(parsed.task, parsed.text)
    return
  end
  if text == "/recap" then
    composer_draft.set_text(state.composer_buf, "")
    recap.request(state, function()
      winbar.render_status_hint(state)
    end)
    return
  end
  prompt_history.record(parsed.text)
  direct = recorded_commands[text]
  if direct then
    composer_draft.set_text(state.composer_buf, "")
    direct(state)
    return
  end
  if parsed.permission then
    composer_draft.set_text(state.composer_buf, "")
    task_commands.apply({ action = "permission", change = parsed.permission }, nil, nil, rpc.active.permission_set)
    return
  end
  local check_editing = text:match("^/checks%s+edit%s+(%S+)$")
  if check_editing == "on" or check_editing == "off" then
    composer_draft.set_text(state.composer_buf, "")
    checks.set_editing(state, check_editing == "on")
    return
  end
  if text == "/fork" then
    session_actions.fork_session(nil, { restore_draft = session_actions.take_session_command(state) })
    return
  end
  if text == "/fork-at" then
    rollback.open_fork_at_picker(session_actions.take_session_command(state))
    return
  end
  if text == "/agents edit" then
    composer_draft.set_text(state.composer_buf, "")
    require("forge.views.harness.subagent_profiles").open(state, picker_host.for_session(state), parsed.profile)
    return
  end
  if text == "/undo" then
    local composer = state.composer_buf
    local refused = require("forge.views.harness.composer").take(composer,
      vim.api.nvim_buf_get_lines(composer, 0, -1, false), {},
      function() return session.harness == state and state.composer_buf == composer end)
    rollback.open_undo_picker(function() refused() end)
    return
  end
  if parsed.name == "/agents" then
    composer_draft.set_text(state.composer_buf, "")
    timeline_actions.select_agent(parsed.profile)
    return
  end
  if parsed.name == "/autocompact" then
    local policy = vim.deepcopy(state.session.auto_compaction or { threshold_tokens = 128000 })
    policy.enabled = parsed.argument ~= "clear"
    if parsed.threshold then policy.threshold_tokens = parsed.threshold end
    composer_draft.set_text(state.composer_buf, "")
    model_settings.configure({ auto_compaction = policy })
    return
  end
  if parsed.name == "/rename" or parsed.name == "/r" then
    composer_draft.set_text(state.composer_buf, "")
    session_actions.rename_session(parsed.argument)
    return
  end
  if parsed.name == "/fork" then
    session_actions.fork_session(parsed.argument, { restore_draft = session_actions.take_session_command(state) })
    return
  end
  if parsed.name == "/worktree" then
    if state.selected_agent_run_id then
      notifications.warn("Run /worktree in the main conversation.", "ForgeHarness")
      return
    end
    local draft = attachment.capture(state.composer_buf)
    draft.placement = attachment.placement_for_text(draft, parsed.argument)
    draft.text = parsed.argument
    require("forge.views.harness.worktree").start(state, draft, session_actions.take_session_command)
    return
  end
  if parsed.name == "/btw" then
    local draft = attachment.capture(state.composer_buf)
    draft.text = parsed.argument
    session_actions.fork_session(nil, { aside_prompt = draft, restore_draft = session_actions.take_session_command(state) })
    return
  end
  if parsed.name == "/new" then
    composer_draft.set_text(state.composer_buf, "")
    open_view.new_session(parsed.argument, { open_mode = "tab" })
    return
  end
  if parsed.name == "/effort" then
    composer_draft.set_text(state.composer_buf, "")
    model_settings.configure({ effort = parsed.argument })
    return
  end
  if text == "/fast" or text == "/ultrafast" then
    composer_draft.set_text(state.composer_buf, "")
    model_settings.toggle_service_tier(text:sub(2))
    return
  end
  if parsed.name == "/log" then
    composer_draft.set_text(state.composer_buf, "")
    require("forge.views.harness.settings").log(state.session.id, parsed.argument)
    return
  end
  error("Unhandled Harness slash command: " .. text)
end

local function submit_to_queue(state, draft, text, config, prompt, compact)
  local attachments = draft.attachments
  if not state.prompt_recall then prompt_history.record(draft.text) end
  local authored = state.prompt_recall and prompt and prompt ~= text and { text = draft.text, attachments = attachments } or nil
  local restore = require("forge.views.harness.composer").take(state.composer_buf,
    vim.split(draft.text, "\n", { plain = true }), attachments, function() return not state.queue_edit end, draft.placement)
  if compact then input_state.queue_compaction(state, restore)
  else
    input_state.submit(state, {
      text = prompt or text, attachments = attachments, placement = attachment.placement_for_text(draft, prompt or text),
    }, "queue", config, nil, restore, authored)
  end
  winbar.refresh()
end

---Resolve typed model syntax before consuming the draft or leaving Insert mode.
---@param state ForgeHarnessPresentationState
---@param draft ForgePromptDraft
---@param argument string
---@param queued boolean
local function submit_model(state, draft, argument, queued)
  local composer, session_id = state.composer_buf, state.session.id
  ---@cast composer integer
  local generation, epoch = client.host_get_generation(), state.runtime_epoch
  local revision = vim.api.nvim_buf_get_changedtick(composer)
  local fence = state.input and state.input.submission_fence or input_state.control_fence(state)
  require("forge.views.harness.provider_catalog").models(false, function(models, catalog_failure)
    if session.harness ~= state or state.composer_buf ~= composer or not state.session
      or state.session.id ~= session_id or state.runtime_epoch ~= epoch or client.host_get_generation() ~= generation
      or not vim.api.nvim_buf_is_valid(composer) or vim.api.nvim_buf_get_changedtick(composer) ~= revision
      or state.queue_edit then return end
    if catalog_failure then
      model_settings.report_configuration_error("the model catalog is unavailable: " .. catalog_failure)
      return
    end
    local config, prompt, failure = require("forge.shared.prompt.model_options").resolve_command(models or {}, argument, true)
    if not config then model_settings.report_configuration_error(assert(failure)) return end
    if config.effort and not state.capability.effort_selection then
      notifications.warn("The current provider does not support reasoning effort selection", "ForgeHarness")
      return
    end
    local body = prompt or ""
    if body ~= "" and slash_command.parse(body).name then
      notifications.warn("Use a prompt after the model configuration.", "ForgeHarness")
      return
    end
    if queued or body ~= "" then
      if not prompt_submission.admit_execution(state) then return end
      prompt_submission.leave_composer_insert(state)
      input_state.under_fence(state, fence, function()
        submit_to_queue(state, draft, vim.trim(draft.text), config, body)
      end)
      return
    end
    prompt_submission.leave_composer_insert(state)
    prompt_history.record(draft.text)
    composer_draft.set_text(composer, "")
    local selected = model_selection.selected_settings(state)
    if config.model == selected.model and (config.effort == nil or config.effort == selected.effort) then
      notifications.info(("The session already uses %s%s; nothing changed."):format(config.model,
        config.effort and (" with " .. config.effort .. " effort") or ""), "ForgeHarness")
      return
    end
    model_settings.configure(config)
  end)
end

---@param intent 'submit'|'queue'|'steer'
local function submit_composer(intent)
  local state = session.harness
  local composer = state.composer_buf
  composer_draft.dismiss_completion(composer)
  local draft = attachment.capture(composer)
  local text = vim.trim(draft.text)

  if state.queue_edit then
    if not open_view.admit_composer_input(state) or not composer_draft.attachments_ready(composer) then return end
    require("forge.text").invalidate(composer)
    state.execution_notice = nil
    session_sync.finish_queue_edit(state, draft.text, intent == "queue")
    return
  end
  if text == "" and #draft.attachments == 0 then return end

  local parsed = slash_command.parse(draft.text)
  if parsed.kind == "invalid" and draft.placement then
    -- Attached labels are prompt content, but fixed commands such as /detach take no arguments.
    local spelling = draft.text
    for index = #draft.placement, 1, -1 do
      local point = draft.placement[index]
      spelling = spelling:sub(1, point.offset) .. spelling:sub(point.offset + #point.label + 1)
    end
    local command = slash_command.parse(spelling)
    if command.kind == "command" then parsed = command end
  end
  local command = parsed.name
  local activation = command == "/activate" or command == "/deactivate"
  if not activation and not open_view.admit_composer_input(state, command) then return end
  if parsed.kind == "invalid" then notifications.warn(assert(parsed.failure), "ForgeHarness") return end
  if intent == "queue" and command and not parsed.queues then intent = "submit" end
  if intent == "steer" and command and not parsed.steers then
    notifications.warn("Use Submit to run " .. command .. " as a Harness command.", "ForgeHarness")
    return
  end
  if not composer_draft.attachments_ready(composer) then return end
  if activation then
    handle_activation_command(state, command)
    return
  end
  if intent ~= "steer" then require("forge.text").invalidate(composer) end
  if command == "/debug" then
    local prompt = require("forge.views.harness.debug_prompt").build(state, parsed.argument or "")
    prompt_submission.leave_composer_insert(state)
    open_view.new_session(nil, {
      open_mode = "tab", initial_prompt = { text = prompt, attachments = draft.attachments },
      restore_draft = session_actions.take_session_command(state),
    })
    return
  end
  state.execution_notice = nil

  -- Explicit queue input always targets Main, even while inspecting a child.
  if state.selected_agent_run_id and not command and intent ~= "queue" then
    notifications.warn("Child timelines are read-only. Return to Main to send a prompt.", "Agents")
    return
  end
  if parsed.report then
    if state.selected_agent_run_id then
      notifications.warn("Run /report in the main Harness conversation.", "ForgeHarness")
      return
    end
    if not prompt_submission.admit_execution(state) then return end
    local prompt = require("forge.views.harness.report_prompt").build(parsed.report)
    if intent == "queue" then
      submit_to_queue(state, draft, text, nil, prompt)
    else
      prompt_submission.leave_composer_insert(state)
      if not state.prompt_recall then prompt_history.record(text) end
      prompt_submission.submit_composer(state, draft, prompt)
    end
    return
  end
  if not command then
    -- Only a turn that is waiting on its questions takes the message as their answer; an optional
    -- question left over from finished work keeps its picker, and the message starts new work.
    if intent ~= "queue" and not state.selected_agent_run_id
      and state.status and state.status.kind == "awaiting_input"
      and require("forge.views.harness.questions").count(state) > 0 then
      M.answer_questions_from_composer(state, draft, text)
      return
    end
    if not prompt_submission.admit_execution(state) then return end
    if intent == "queue" then submit_to_queue(state, draft, text) return end
    if intent == "submit" then prompt_submission.leave_composer_insert(state) end
    if not state.prompt_recall then prompt_history.record(text) end
    prompt_submission.submit_composer(state, draft)
    return
  end

  local capability = state.capability or {}
  if command == "/compact" or parsed.threshold then
    if not capability.native_compact then
      notifications.warn(command == "/compact" and "The current provider does not support manual context compaction"
        or "The current provider does not support automatic context compaction.", "ForgeHarness")
      return
    end
  elseif command == "/model" and parsed.argument ~= "" and not capability.model_selection then
    notifications.warn("The current provider does not support model selection", "ForgeHarness")
    return
  elseif command == "/effort" and parsed.argument ~= "" and not capability.effort_selection then
    notifications.warn("The current provider does not support reasoning effort selection", "ForgeHarness")
    return
  end

  if command == "/model" and parsed.argument ~= "" then
    submit_model(state, draft, assert(parsed.argument), intent == "queue")
    return
  end
  local queued = intent == "queue" and parsed.queues
  if command == "/compact" and not prompt_submission.admit_execution(state) then return end
  prompt_submission.leave_composer_insert(state)
  if queued then submit_to_queue(state, draft, text, nil, nil, true)
  else dispatch_slash_command(state, parsed) end
end

---Send a composer message as the answer to the questions the running turn waits on.
---
---The model waits inside its question tool, so a steer or prompt would stay unread until the
---question is answered; the message answers it instead, and the model reads it at once. The
---composer empties at once and gets the draft back if the host refuses the answer.
---@param state ForgeHarnessPresentationState
---@param draft table captured composer draft
---@param text string trimmed message text
function M.answer_questions_from_composer(state, draft, text)
  local composer = state.composer_buf
  local restore = require("forge.views.harness.composer").take(composer,
    vim.split(draft.text, "\n", { plain = true }), draft.attachments, function()
      return session.harness == state and state.composer_buf == composer
    end, draft.placement)
  prompt_submission.leave_composer_insert(state)
  prompt_history.record(text)
  require("forge.views.harness.questions").answer_pending_from_composer(state, text, draft.attachments or {}, function(failure)
    if failure then restore() end
    if session.harness == state then winbar.render() end
  end)
end

function M.submit() submit_composer("submit") end

---Send the composer into the active provider turn without creating a new interaction.
function M.steer_submit() submit_composer("steer") end

---Queue a follow-up in Main independently of active waits.
function M.queue_submit() submit_composer("queue") end

function M.edit_queued(direction)
  local state = session.harness
  if not composer_draft.attachments_ready(state.composer_buf) then return end
  if queue_editor.delivered(state) then session_sync.settle_delivered_edit(state) return end
  local draft = composer_draft.trimmed_text(state.composer_buf)
  local text, failure, attachments, recovered, placement = queue_editor.move(state, draft, direction)
  if failure then notifications.warn(failure, "ForgeHarness") return end
  if not text then return end
  vim.cmd.stopinsert()
  composer_draft.set_text(state.composer_buf, text, attachments, placement)
  if state.composer_win and vim.api.nvim_win_is_valid(state.composer_win) then
    layout.resize_composer(state.composer_buf, state.composer_win)
    vim.api.nvim_set_current_win(state.composer_win)
  end
  winbar.refresh()
  session_sync.report_recovered_edit(recovered)
  if state.presentation then state.presentation.follow_tail() end
end

function M.quote_selection()
  local state = session.harness
  local buffer, window = state.composer_buf, state.composer_win
  if vim.api.nvim_get_current_buf() ~= state.transcript_buf then return end
  if not window or not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= buffer then
    notifications.warn("The prompt window is unavailable.", "ForgeHarness")
    return
  end
  local ok, lines = pcall(require("forge.document_selection").selection_lines,
    state.presentation and state.presentation.transcript)
  if not ok then notifications.error(tostring(lines), "ForgeHarness") return end
  vim.cmd("normal! " .. vim.keycode("<Esc>"))
  vim.api.nvim_set_current_win(window)

  require("forge.views.harness.composer").append_quote(buffer, window, lines)
end

return M
