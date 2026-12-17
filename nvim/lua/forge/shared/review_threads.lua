local rpc = require("forge.rpc")
local command = require("forge.command")
local input = require("forge.rpc.input")
local discussions = require("forge.shared.inline_thread")
local sessions = require("forge.session")

local M = {}
local subscribers = {}

local function publish_change(scope, thread)
  vim.schedule(function()
    for subscription in pairs(subscribers) do
      if vim.deep_equal(subscription.scope, scope) then subscription.changed(thread) end
    end
  end)
end

---@class ForgeReviewSend
---@field session_id? string
---@field request? ForgeInputOperation
---@field entry? ForgeReviewThreadEntry

---@param scope ForgeReviewThreadScope
---@param done fun(threads: ForgeReviewThread[]?, failure: string?)
function M.list(scope, done)
  rpc.review_thread_list({ scope = scope }, done)
end

---@param scope ForgeReviewThreadScope
---@param changed fun(thread: ForgeReviewThread)
---@return fun() close
function M.subscribe(scope, changed)
  local subscription = { scope = scope, changed = changed }
  subscribers[subscription] = true
  return function() subscribers[subscription] = nil end
end

---@param scope ForgeReviewThreadScope
---@param thread_id string
---@param source_scope ForgeRepoThreadScope
---@param anchor ForgeRepoThreadAnchor
---@param entry ForgeReviewThreadEntry
---@param done fun(thread: ForgeReviewThread?, failure: string?)
function M.record(scope, thread_id, source_scope, anchor, entry, done)
  rpc.review_thread_update({ scope = scope, thread_id = thread_id,
    action = { kind = "append", source_scope = source_scope, anchor = anchor, entry = entry } }, function(thread, failure)
    if thread then publish_change(scope, thread) end
    done(thread, failure)
  end)
end

---@param scope ForgeReviewThreadScope
---@param thread_id string
---@param done fun(thread: ForgeReviewThread?, failure: string?)
function M.archive(scope, thread_id, done)
  rpc.review_thread_update({ scope = scope, thread_id = thread_id, action = { kind = "archive" } }, function(thread, failure)
    if thread then publish_change(scope, thread) end
    done(thread, failure)
  end)
end

---Submit through the active session without changing its model or permissions.
---@param scope ForgeReviewThreadScope
---@param thread_id string
---@param source_scope ForgeRepoThreadScope
---@param anchor ForgeRepoThreadAnchor
---@param context string
---@param draft ForgePromptDraft
---@param attempt ForgeReviewSend
---@param done fun(thread: ForgeReviewThread?, failure: string?)
function M.submit(scope, thread_id, source_scope, anchor, context, draft, attempt, done)
  local function persist(entry)
    M.record(scope, thread_id, source_scope, anchor, entry, function(thread, failure)
      if not thread then
        done(nil, failure or "Forge did not save the review thread. Retry to link the accepted input.")
        return
      end
      local earlier = attempt.request and attempt.request.action.message.authored
      attempt.entry, attempt.request, attempt.session_id = nil, nil, nil
      done(thread, earlier and not vim.deep_equal(earlier, draft)
        and "Forge linked the earlier accepted prompt. Send again to queue the revised draft." or nil)
    end)
  end
  if attempt.entry then persist(attempt.entry) return end
  local destination = attempt.session_id or sessions.active_session_id()
  if not destination then done(nil, "Activate a Harness session before sending a review prompt.") return end
  local function submit(request)
    input.apply(destination, request, function(result, failure, detail)
      if failure or not result or result.error then
        if not (detail and detail.code == "outcome_unknown") then
          attempt.request, attempt.session_id = nil, nil
        end
        done(nil, failure or result and result.error or "Harness did not acknowledge the review prompt.")
        return
      end
      local message = request.action.message
      attempt.entry = { session_id = destination, input_id = message.id, prompt = message.authored.text }
      persist(attempt.entry)
    end)
  end
  if attempt.request then submit(attempt.request) return end
  input.get(destination, function(queue, failure)
    if not queue or failure then done(nil, failure or "Harness input state is unavailable.") return end
    local text = context ~= "" and (draft.text .. "\n\nSource context\n" .. context) or draft.text
    local request = input.operation(queue, { kind = "submit", message = {
      id = command.identity(), intent = "queue", text = text, attachments = draft.attachments, authored = draft,
    } })
    attempt.session_id, attempt.request = destination, request
    submit(request)
  end)
end

local function placeholder(entry)
  return { prompt = entry.prompt, session_id = entry.session_id, input_id = entry.input_id,
    exchange_id = entry.exchange_id, active_state = not entry.exchange_id and "queued" or nil }
end

---Read the addressed history once, including context needed for a handoff.
---@param thread ForgeReviewThread
---@param done fun(exchanges: ForgeInlineThreadExchange[]?, failure: string?)
function M.read(thread, done)
  local exchanges, remaining = {}, #thread.entries
  if remaining == 0 then done(exchanges) return end
  for index, entry in ipairs(thread.entries) do
    rpc.thread_exchange_list(entry.session_id,
      { input_id = entry.input_id, exchange_id = entry.exchange_id, include_handoff = true }, function(result, failure)
        if remaining == 0 then return end
        if not result then
          remaining = 0
          done(nil, failure or "Forge did not return the linked exchange.")
          return
        end
        exchanges[index] = result[1] and vim.tbl_extend("force", result[1], { session_id = entry.session_id })
          or placeholder(entry)
        remaining = remaining - 1
        if remaining == 0 then done(exchanges) end
      end)
  end
end

---Read each linked input independently and keep the thread's entry order.
---@param scope ForgeReviewThreadScope
---@param thread ForgeReviewThread
---@param publish fun(exchanges: ForgeInlineThreadExchange[]?, failure: string?)
---@param width fun(): table?
---@return fun() close
function M.observe(scope, thread, publish, width)
  local closed, starting = false, true
  local current, stop = {}, {}
  for index, entry in ipairs(thread.entries) do current[index] = placeholder(entry) end
  for index, entry in ipairs(thread.entries) do
    local address, linking = vim.deepcopy(entry), false
    stop[index] = discussions.watch(entry.session_id, function(exchanges, failure)
      if closed then return end
      if failure then publish(nil, failure) return end
      local exchange = exchanges and exchanges[1]
      if not exchange then
        if address.exchange_id then
          current[index] = { prompt = entry.prompt, session_id = entry.session_id,
            exchange_id = address.exchange_id, diagnostic = "The linked exchange is no longer available." }
          if not starting then publish(vim.list_extend({}, current)) end
        end
        return
      end
      if exchange.input_id ~= entry.input_id or address.exchange_id and address.exchange_id ~= exchange.exchange_id then
        publish(nil, "Harness returned a different exchange for this review entry.")
        return
      end
      current[index] = vim.tbl_extend("force", exchange, { session_id = entry.session_id })
      if not address.exchange_id and not linking then
        linking = true
        rpc.review_thread_update({ scope = scope, thread_id = thread.thread_id,
          action = { kind = "link_exchange", session_id = entry.session_id, input_id = entry.input_id,
            exchange_id = exchange.exchange_id } }, function(result, link_failure)
          linking = false
          if closed then return end
          if result then address.exchange_id = exchange.exchange_id
          else publish(nil, link_failure or "Forge did not save the review exchange link.") end
        end)
      end
      if not starting then publish(vim.list_extend({}, current)) end
    end, width, nil, address)
  end
  starting = false
  publish(vim.list_extend({}, current))
  return function()
    closed = true
    for _, unsubscribe in ipairs(stop) do unsubscribe() end
  end
end

---@param annotation ForgeDraftComment
---@param exchanges ForgeInlineThreadExchange[]
---@param walkthrough? boolean
function M.present(annotation, exchanges, walkthrough)
  discussions.present(annotation, exchanges, nil, walkthrough)
end

return M
