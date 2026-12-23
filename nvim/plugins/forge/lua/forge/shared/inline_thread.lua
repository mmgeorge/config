local rpc = require("forge.rpc")
local client = require("forge.client")
local input_rpc = require("forge.rpc.input")
local command = require("forge.command")

local M = {}

---@class ForgeInlineThreadSource
---@field scope table The comparison identity passed to Harness.
---@field anchor table The source row identity within the comparison.
---@field label string Display caption for the source.
---@field session_name? string Name captured for a newly created discussion.
---@field context? string Source excerpt and any generated walkthrough head.

---@class ForgeInlineThreadLink
---@field fork_session_id string
---@field origin_session_id? string
---@field origin_name? string
---@field opening_input_id string
---@field source_anchor table
---@field provider? string
---@field workspace? string
---@field read_only? boolean
---@field model? string
---@field model_label? string
---@field resolved_model? string
---@field effort? string
---@field service_tier? string
---@field context_window? string

---@class ForgeInlineThread
---@field link ForgeInlineThreadLink
---@field source ForgeInlineThreadSource
---@field opened boolean Whether Harness accepted the opening input.
---@field sending? boolean
---@field uncertain? table Immutable input operation awaiting a confirmed outcome.

---@class ForgeInlineThreadExchange
---@field exchange_id? string
---@field session_id? string Set when the exchange is displayed outside its owning session.
---@field input_id? string
---@field prompt_stream_id? string
---@field prompt? string
---@field response_stream_id? string
---@field response? string
---@field diagnostic? string
---@field active_state? "queued"|"running"|"finalizing"
---@field interrupted? boolean An exchange that ended or detached without an answer.
---@field progress? ForgeMarkdownPreviewBlock Resident status at the card's width.
---@field opening_context? string Exact context delivered with the first input, when requested.
---@field steers? { text: string, after_response: boolean }[] Submitted steers included in an explicit handoff.

---@class ForgeInlineMessageAddress
---@field session_id string
---@field exchange_id string
---@field stream_id string
---@field target? "prompt"|"summary" Exchange row for a prompt or live activity. Answers use their stream.

---Locate the row in the attached transcript, including answers still streaming.
---@param message ForgeInlineMessageAddress
---@param transcript table
local function message_row(message, transcript)
  local exchange = message.exchange_id
  local sequence = transcript.sequence
  local function row(id)
    local node = sequence.node[id]
    if not node or node.entry.row_count == 0 then return end
    local _, offset = sequence:position(id)
    return require("forge.buffer").physical_row(transcript, offset) + 1
  end
  if message.target then
    return row(exchange .. ":" .. message.target) or row(exchange .. ":prompt")
  end
  -- Live and saved answers share the provider turn's content block identity.
  local item, turn = message.stream_id:match("^message:((.+):message:%d+)$")
  if turn then return row(turn .. ":content:" .. item) end
end

---@param message ForgeInlineMessageAddress
---@param source integer
local function discussion_destination(message, source)
  local buffer = vim.api.nvim_win_get_buf(source)
  local function focus(window, transcript)
    if not vim.api.nvim_win_is_valid(source) or vim.api.nvim_win_get_buf(source) ~= buffer
      or not window or not vim.api.nvim_win_is_valid(window)
      or vim.api.nvim_win_get_tabpage(window) ~= vim.api.nvim_get_current_tabpage()
      or vim.api.nvim_win_get_buf(window) ~= transcript.buffer then return end
    local jump = require("forge.infra.jump")
    jump.link(window, jump.push(source))
    vim.api.nvim_set_current_win(window)
    local row = message_row(message, transcript)
    if not row then return end
    vim.api.nvim_win_set_cursor(window, { row, 0 })
    vim.cmd("normal! zvzz")
  end
  local function live(state)
    local presentation = state.presentation
    if not presentation then return end
    local selected = vim.api.nvim_get_current_win()
    local function reveal()
      if state.presentation ~= presentation or vim.api.nvim_get_current_win() ~= selected then return end
      focus(state.transcript_win, presentation.transcript)
    end
    if presentation.timeline_key ~= "main" or state.selected_agent_run_id then
      require("forge.views.harness.controller").select_agent("main", nil, state)
      presentation.sync(reveal)
    elseif presentation.ready then
      reveal()
    else
      presentation.when_rendered(function(rendered)
        if rendered then vim.schedule(reveal) end
      end)
    end
  end
  return { open_mode = "tab", on_open = live, on_saved = function(view)
    focus(assert(view.destination).window, view.transcript)
  end }
end

---Open the discussion even when the selected message has no visible row.
---@param window integer
---@return boolean
function M.jump(window)
  local comments = require("forge.views.review.draft_comments")
  if comments.suggestion_at_cursor(window) then return false end
  local message = comments.message_at_cursor(window)
  if not message then return false end
  require("forge.views.harness.session_navigation").resume(message.session_id, discussion_destination(message, window))
  return true
end

---Read the saved messages for one expanded card or a change request.
---@param link ForgeInlineThreadLink
---@param done fun(exchanges: ForgeInlineThreadExchange[]?, failure: string?)
---@param include_handoff? boolean
function M.read(link, done, include_handoff)
  rpc.thread_exchange_list(link.fork_session_id, include_handoff and { include_handoff = true } or {}, done)
end

---Visit the captured discussion in order, ending at the selected rendered message.
---@param exchanges ForgeInlineThreadExchange[]
---@param reply_index? integer
---@param walkthrough boolean
---@param visit fun(kind: "Question"|"Steer"|"Answer", body: string)
function M.handoff(exchanges, reply_index, walkthrough, visit)
  local cursor = walkthrough and 1 or 0
  for _, exchange in ipairs(exchanges) do
    if reply_index and cursor > reply_index then return end
    if type(exchange.prompt) == "string" then
      visit("Question", exchange.prompt)
      cursor = cursor + 1
    end
    if reply_index and cursor > reply_index then return end
    for _, steer in ipairs(exchange.steers or {}) do
      if not steer.after_response then visit("Steer", steer.text) end
    end
    if type(exchange.response) == "string" then
      visit("Answer", exchange.response)
      cursor = cursor + 1
      if reply_index and cursor > reply_index then return end
    elseif exchange.diagnostic or exchange.active_state or exchange.interrupted then
      cursor = cursor + 1
    end
    for _, steer in ipairs(exchange.steers or {}) do
      if steer.after_response then visit("Steer", steer.text) end
    end
  end
end

---Report whether an answer contains a fence whose info string starts with
---`suggestion`. The host still validates it against the thread's selection.
---@param response? string
---@return boolean
function M.has_suggestion(response)
  if type(response) ~= "string" then return false end
  for line in (response .. "\n"):gmatch("([^\n]*)\n") do
    local info = line:match("^ ? ? ?[`~][`~][`~]+(.*)$")
    if info and vim.startswith(vim.trim(info), "suggestion") then return true end
  end
  return false
end

---@param exchanges? ForgeInlineThreadExchange[]
---@return string? opening The discussion's opening request context, when read.
local function opening_context(exchanges)
  local first = exchanges and exchanges[1]
  return first and first.opening_context or nil
end

---Report whether an answer with a suggestion fence needs the discussion's
---opening request and that request has not been read yet.
---@param exchanges? ForgeInlineThreadExchange[]
---@return boolean
local function needs_opening(exchanges)
  if not exchanges or not exchanges[1] or exchanges[1].opening_context ~= nil then return false end
  for _, exchange in ipairs(exchanges) do
    if M.has_suggestion(exchange.response) then return true end
  end
  return false
end

---Keep an opening context that an earlier read delivered when a later read omits it.
---@param snapshot ForgeInlineThreadExchange[]
---@param previous? ForgeInlineThreadExchange[]
local function keep_opening_context(snapshot, previous)
  local kept = opening_context(previous)
  if kept and snapshot[1] and snapshot[1].opening_context == nil then
    snapshot[1].opening_context = kept
  end
end

---Refresh an expanded card. Live status ticks use the resident owner alone.
---@param session_id string
---@param publish fun(exchanges: ForgeInlineThreadExchange[]?, failure: string?)
---@param width fun(): table? Capture the card's current interior width.
---@param change_input_id? string Select just the change request in a shared session.
---@param entry? ForgeReviewThreadEntry Select the opening input and its recorded exchange.
---@return fun() close
function M.watch(session_id, publish, width, change_input_id, entry)
  local closed, reading, scheduled = false, false, false
  local history_pending, status_pending = true, false
  local displaced_exchange
  local exchanges, active_index, progress, timer, last_failure
  local refresh
  local function schedule()
    if closed or reading or scheduled then return end
    scheduled = true
    vim.schedule(function()
      scheduled = false
      if not closed then refresh() end
    end)
  end
  local function update_status()
    status_pending = true
    schedule()
  end
  local function emit()
    if not exchanges then return end
    local view = vim.list_extend({}, exchanges)
    local current = active_index and view[active_index]
    if current and progress and progress.exchange_id == current.exchange_id then
      view[active_index] = vim.tbl_extend("force", current, { progress = progress.block,
        response = progress.response and progress.response.text,
        response_stream_id = progress.response and progress.response.stream_id })
    end
    publish(view)
  end
  local function finish(failure)
    if failure and failure ~= last_failure then publish(nil, failure) end
    last_failure = failure
    if history_pending or status_pending then schedule() end
  end
  refresh = function()
    if history_pending then
      history_pending, reading = false, true
      local function accept(snapshot, failure)
        reading = false
        if closed then return end
        if snapshot then
          keep_opening_context(snapshot, exchanges)
          exchanges, active_index = snapshot, nil
          for index, exchange in ipairs(exchanges) do
            if exchange.active_state then active_index = index end
          end
          if active_index then
            if not timer then
              timer = assert(vim.uv.new_timer())
              timer:start(1000, 1000, vim.schedule_wrap(update_status))
            end
            -- If history still lags the live owner, let the next tick retry.
            status_pending = exchanges[active_index].exchange_id ~= displaced_exchange
            displaced_exchange = nil
          else
            status_pending, progress = false, nil
            if timer then timer:close() timer = nil end
          end
          emit()
        end
        finish(failure)
      end
      local include = needs_opening(exchanges)
      local input_id, exchange_id = entry and entry.input_id, entry and entry.exchange_id
      rpc.thread_exchange_list(session_id, { change_input_id = change_input_id, input_id = input_id, exchange_id = exchange_id,
        include_handoff = include or nil }, function(snapshot, failure)
        if closed then return end
        -- The first read may already contain a completed suggestion. Resolve its
        -- source before publishing so the card never caches a plain code fence.
        if not include and not opening_context(exchanges) and needs_opening(snapshot) then
          rpc.thread_exchange_list(session_id, { change_input_id = change_input_id, input_id = input_id,
            exchange_id = exchange_id, include_handoff = true },
            function(full, reason) accept(full or snapshot, reason) end)
          return
        end
        accept(snapshot, failure)
      end)
      return
    end
    if not status_pending then return end
    status_pending = false
    local profile = active_index and width()
    if not profile then return end
    reading = true
    rpc.thread_status_get(session_id, { width = profile },
      function(status, failure)
      reading = false
      if closed then return end
      if status and not history_pending then
        local expected = exchanges[active_index].exchange_id
        if status.exchange_id ~= expected then
          -- The owner moved on before this card received its final answer.
          displaced_exchange, history_pending = expected, true
        elseif not vim.deep_equal(progress, status) then
          progress = status
          emit()
        end
      end
      finish(failure)
    end)
  end
  local unsubscribe = client.session_events_subscribe(function(event, payload, changed_session)
    if changed_session ~= session_id then return end
    if (change_input_id or entry) and exchanges and exchanges[1] and not active_index then return end
    if event == "document_changed" and payload.status and active_index and payload.status.kind ~= "idle" then
      update_status()
    elseif event == "activity_changed" or event == "input_changed"
      or event == "document_changed" and payload.status
      or event == "provider_event" and payload.kind == "turn_started" then
      history_pending = true
      schedule()
    end
  end)
  refresh()
  return function()
    if closed then return end
    closed = true
    unsubscribe()
    if timer then timer:close() end
  end
end

---Project the summary-selected prompt and answer pairs into an existing comment card.
---@param annotation ForgeDraftComment
---@param exchanges ForgeInlineThreadExchange[]
---@param session_id? string Session that owns these exchanges when they share one owner.
---@param walkthrough? boolean Keep the generated opening message above all prompts.
---@param headings? table<string, string> Prompt headings by opening input.
function M.present(annotation, exchanges, session_id, walkthrough, headings)
  local replies = {}
  annotation.message = nil
  local function address(exchange, stream, target)
    local owner = exchange.session_id or session_id
    if owner and exchange.exchange_id and type(stream) == "string" and stream ~= "" then
      return { session_id = owner, exchange_id = exchange.exchange_id, stream_id = stream, target = target }
    end
  end
  for index, exchange in ipairs(exchanges) do
    if type(exchange.prompt) == "string" then
      if index == 1 and not walkthrough then
        annotation.body = exchange.prompt
        annotation.message = address(exchange, exchange.prompt_stream_id, "prompt")
      else
        local heading = headings and headings[exchange.input_id] or "Question"
        replies[#replies + 1] = { heading = heading, body_lines = vim.split(exchange.prompt, "\n", { plain = true }),
          message = address(exchange, exchange.prompt_stream_id, "prompt") }
      end
    end
    if type(exchange.response) == "string" and exchange.response:find("%S") then
      local suggestion
      if not exchange.active_state and M.has_suggestion(exchange.response) and type(exchange.prompt) == "string" then
        suggestion = { request = exchange.prompt, opening = opening_context(exchanges) }
      end
      replies[#replies + 1] = { heading = "Answer", body_lines = vim.split(exchange.response, "\n", { plain = true }),
        message = address(exchange, exchange.response_stream_id), suggestion = suggestion,
        literal = exchange.active_state and true or nil }
    elseif exchange.progress or exchange.active_state or exchange.interrupted or type(exchange.diagnostic) == "string" then
      local reply = { heading = "Discussion", message = address(exchange, exchange.prompt_stream_id, "summary") }
      if exchange.interrupted then
        reply.status = { { text = "Interrupted", group = "ForgeStatusHint" } }
      elseif type(exchange.diagnostic) == "string" then
        reply.body_lines, reply.literal = { exchange.diagnostic }, true
      elseif exchange.progress then
        reply.body_lines, reply.literal = exchange.progress.text, true
        reply.preview = { generation = 0, block = exchange.progress }
      else
        local label = exchange.active_state == "queued" and "Queued" or "Working"
        reply.status = { { text = label, group = "ForgeStatusHint" } }
      end
      replies[#replies + 1] = reply
    end
  end
  annotation.replies = replies
end

---Capture an existing discussion or reserve stable identities for its first send.
---@param source ForgeInlineThreadSource
---@param origin_session_id? string
---@param link? ForgeInlineThreadLink
---@return ForgeInlineThread
function M.capture(source, origin_session_id, link)
  if link then return { source = source, link = link, opened = true } end
  local random = { assert(vim.uv.random(16)):byte(1, 16) }
  random[7] = bit.bor(bit.band(random[7], 15), 64)
  random[9] = bit.bor(bit.band(random[9], 63), 128)
  local bytes = vim.text.hexencode(string.char(unpack(random))):lower()
  local id = table.concat({ bytes:sub(1, 8), bytes:sub(9, 12), bytes:sub(13, 16),
    bytes:sub(17, 20), bytes:sub(21, 32) }, "-")
  return { source = source, opened = false, link = {
    fork_session_id = id, origin_session_id = origin_session_id,
    opening_input_id = command.identity(), source_anchor = source.anchor,
  } }
end

---Submit to the fork's queue using the Harness composer's admission and steering rules.
---@param thread ForgeInlineThread
---@param draft ForgePromptDraft
---@param done fun(failure: string?, sent?: ForgePromptDraft, input_id?: string)
---@param selection? ForgePromptModelSelection
---@param provider? string
function M.send(thread, draft, done, selection, provider)
  if thread.sending then return end
  local link, source = thread.link, thread.source
  thread.sending = true
  local function finish(failure, sent, input_id)
    thread.sending = false
    done(failure, sent, input_id)
  end
  local function submit(params)
    input_rpc.apply(link.fork_session_id, params,
      function(result, failure, detail)
        if not result and not failure then failure = "Harness did not acknowledge the discussion input" end
        failure = result and type(result.error) == "string" and result.error or failure
        thread.uncertain = type(detail) == "table" and detail.code == "outcome_unknown" and params or nil
        if not failure then
          thread.opened = true
          local config = params.action.message.config
          if config then
            if config.model ~= link.model then link.model_label, link.resolved_model = nil, nil end
            link.model, link.effort, link.service_tier = config.model, config.effort, config.service_tier
            link.context_window = type(config.context_window) == "string" and config.context_window or nil
          end
        end
        finish(failure, params.action.message.authored, params.action.message.id)
      end)
  end
  rpc.thread_open(link.origin_session_id, {
    provider = provider,
    fork_session_id = link.fork_session_id, source_label = source.session_name or source.label,
    reservation = { scope = source.scope, anchor = link.source_anchor, opening_input_id = link.opening_input_id },
  }, function(result, failure)
    if failure or not result or result.fork_session_id ~= link.fork_session_id then
      finish(failure or "Harness returned a different discussion fork")
      return
    end
    if provider then link.provider = provider end
    if thread.uncertain then submit(thread.uncertain) return end
    input_rpc.get(link.fork_session_id,
      function(queue, queue_failure)
        if queue_failure or not queue or type(queue.control_revision) ~= "number" then
          finish(queue_failure or "Harness discussion input state is missing")
          return
        end
        local text = draft.text
        if not thread.opened and source.context then text = text .. "\n\nSource context\n" .. source.context end
        local input_id = thread.opened and command.identity() or link.opening_input_id
        submit(input_rpc.operation(queue, { kind = "submit", message = {
            id = input_id, text = text, attachments = draft.attachments, intent = "auto",
            authored = { text = draft.text, attachments = draft.attachments },
            config = selection,
          } }))
      end)
  end)
end

return M
