local M = {}
local client = require("forge.client")
local input_state = require("forge.views.harness.input_state")
local activity = require("forge.views.harness.activity")
local comment_model = require("forge.shared.comment_model")

local terminal = { complete = true, failed = true, cancelled = true, interrupted = true }

---@class ForgePromptAnswerUpdate
---@field model ForgeCommentAnswerProgress
---@field label? string
---@field text? string
---@field failure? string

---@param state ForgeHarnessPresentationState?
---@return string?
function M.unavailable(state)
  if not state then return "Activate a Harness session before asking about the diff." end
  return state.start_failure or state.host_error or activity.unavailable_reason(state)
    or (not input_state.is_current(state) and "Reopen the active Harness session before sending a question." or nil)
end

---@param settings table
---@return ForgeCommentAnswerProgress
local function model(settings)
  return { model = settings.resolved_model or settings.model, model_label = settings.model_label,
    effort = settings.effort, service_tier = settings.service_tier }
end

---Observe an existing input without submitting it again.
---@param state ForgeHarnessPresentationState
---@param input_id string
---@param changed fun(update: ForgePromptAnswerUpdate)
---@return fun() stop_observing
---@return fun(answer?: string, failure?: string) finish
function M.observe(state, input_id, changed)
  local destination = assert(state.session).id
  local selection = model(state.session)
  local exchange_id, cancelled, unsubscribe
  local stopped, reading, pending, scheduled = false, false, false, false
  local observed_status, revision_seen, label
  local track_clock = comment_model.track_clock(function()
    if stopped then return false end
    changed({ model = selection, label = label })
  end)
  local function close()
    stopped = true
    track_clock(nil)
    if unsubscribe then unsubscribe() unsubscribe = nil end
  end
  local function finish(answer, failure)
    if stopped then return end
    close()
    changed({ model = selection, text = answer, failure = failure })
  end
  local refresh
  local function schedule()
    if stopped or scheduled then return end
    scheduled = true
    vim.schedule(function()
      scheduled = false
      if not stopped and input_id then refresh() end
    end)
  end
  refresh = function()
    if reading then pending = true return end
    reading = true
    client.request({ session_id = destination, method = "session.exchange.answer.get",
      params = { input_id = input_id } }, function(exchange, failure)
      reading = false
      if stopped then return end
      if failure then finish(nil, failure) return end
      if type(exchange) == "table" then
        selection, exchange_id = model(exchange), exchange.exchange_id
        if terminal[exchange.state] then
          if exchange.state ~= "complete" then
            finish(nil, exchange.failure or ("The exchange was %s."):format(exchange.state))
          else
            local answer = exchange.answer and exchange.answer ~= "" and exchange.answer or nil
            finish(answer, not answer and "The exchange completed without a response." or nil)
          end
          return
        end
        selection.activity, selection.thought = exchange.activity, exchange.thought
        local phase = observed_status and (not observed_status.exchange_id or observed_status.exchange_id == exchange_id)
          and observed_status.kind or nil
        label = ({ awaiting_approval = "Waiting for approval", awaiting_input = "Waiting for input",
          retrying_provider = "Retrying", paused = "Paused" })[phase]
        track_clock(selection)
        changed({ model = selection, label = label })
      elseif exchange_id then
        finish(nil, "The exchange was removed from the session timeline.")
        return
      elseif cancelled then
        finish(nil, "The question was removed from the session queue.")
        return
      end
      if pending then pending = false schedule() end
    end)
  end
  unsubscribe = client.session_events_subscribe(function(event, payload, session_id)
    if stopped then return end
    if event == "host_stopped" then finish(nil, payload.message) return end
    if session_id ~= destination then return end
    if event == "input_changed" and input_id then
      for _, message in ipairs(payload.upsert or {}) do
        if message.id == input_id and type(message.error) == "string" then finish(nil, message.error) return end
      end
      if vim.tbl_contains(payload.removed or {}, input_id) then
        cancelled = payload.retracted == input_id or type(payload.operation_id) == "string"
        schedule()
      end
    elseif event == "provider_event" and payload.kind == "turn_started" then
      schedule()
    elseif event == "document_changed" and type(payload.status) == "table" then
      local status = payload.status
      local revision = payload.revision or payload.status_revision or 0
      if revision_seen and revision <= revision_seen then return end
      revision_seen = revision
      if not observed_status or status.kind ~= observed_status.kind or status.activity == "handing_off"
        or (exchange_id and (not status.exchange_id or status.exchange_id == exchange_id)) then schedule() end
      observed_status = status
    elseif event == "activity_changed" and payload.activity and payload.activity.phase ~= "working" then
      schedule()
    end
  end)
  schedule()
  return close, finish
end

---Submit a question and report the input identity after the host accepts it.
---@param state ForgeHarnessPresentationState
---@param draft string|{text: string, attachments: string[]}
---@param changed fun(update: ForgePromptAnswerUpdate)
---@param accepted? fun(input_id: string)
---@param target? ForgeStatusDiffTarget
---@return fun() stop_observing
---@return string input_id
function M.submit(state, draft, changed, accepted, target)
  if type(draft) == "string" then draft = { text = draft, attachments = {} } end
  local close, finish, input_id
  changed({ model = model(state.session), label = "Queued" })
  input_id = input_state.submit(state, draft.text, draft.attachments, "queue", nil, function(failure)
    vim.schedule(function()
      if failure then finish(nil, failure)
      elseif accepted then accepted(input_id) end
    end)
  end, nil, target)
  close, finish = M.observe(state, input_id, changed)
  return close, input_id
end

return M
