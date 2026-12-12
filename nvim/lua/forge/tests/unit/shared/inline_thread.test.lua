local MiniTest = require("mini.test")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local T = MiniTest.new_set({ hooks = dofile("nvim/lua/forge/tests/support/isolation.lua").hooks() })
local eq = MiniTest.expect.equality

T["opening retry reuses the fork and later sends deliver only new text"] = function()
  local thread = require("forge.shared.inline_thread")
  local requests = mock_client.record()
  local source = { scope = { kind = "status", workspace = "repo", base = "base" },
    anchor = { kind = "status", path = "file.rs", fingerprint = "raw:new:0" },
    label = "file.rs", context = "+source excerpt" }
  local discussion = thread.capture(source, "original-session")
  local fork_id = discussion.link.fork_session_id
  local opening_id = discussion.link.opening_input_id
  local draft = { text = "Question", attachments = { "readme.md" } }
  local failure
  local function done(reason) failure = reason end

  thread.send(discussion, draft, done)
  eq(requests[1].spec.session_id, "original-session")
  eq(requests[1].spec.method, "thread.open")
  requests[1].callback(nil, "no committed checkpoint")
  eq(failure, "no committed checkpoint")
  eq(discussion.opened, false)

  thread.send(discussion, draft, done)
  eq(requests[2].spec.params, requests[1].spec.params)
  requests[2].callback({ fork_session_id = fork_id })
  eq(requests[3].spec.session_id, fork_id)
  requests[3].callback({ control_revision = 8 })
  local opening = requests[4].spec.params
  eq(opening.control_revision, 8)
  eq(opening.action.message.id, opening_id)
  eq(opening.action.message.text, "Question\n\nSource context\n+source excerpt")
  eq(opening.action.message.authored, draft)
  requests[4].callback(nil, "connection lost", { code = "outcome_unknown" })
  eq(discussion.opened, false)

  thread.send(discussion, draft, done)
  requests[5].callback({ fork_session_id = fork_id })
  eq(requests[6].spec.params, opening)
  requests[6].callback({ error = vim.NIL })
  eq(discussion.opened, true)

  local follow_up = { text = "> Edited quote\n\nFollow-up", attachments = {} }
  thread.send(discussion, follow_up, done)
  requests[7].callback({ fork_session_id = fork_id })
  requests[8].callback({ control_revision = 9 })
  local followup = requests[9].spec.params.action.message
  eq(requests[9].spec.session_id, fork_id)
  eq(followup.id == opening_id, false)
  eq(followup.intent, "auto")
  eq(followup.text, follow_up.text)
  eq(followup.authored, follow_up)
end

T["a live exchange shows its prompt once and replaces progress with the saved response"] = function()
  local thread = require("forge.shared.inline_thread")
  local card = { body = "", source_line = 1 }
  local exchange = { exchange_id = "42", prompt = "Question", prompt_stream_id = "prompt", active_state = "running" }
  thread.present(card, { exchange }, "fork")
  eq(card.body, "Question")
  eq(card.message, { session_id = "fork", exchange_id = "42", stream_id = "prompt" })
  eq(#card.replies, 1)
  eq(card.replies[1].status[1].text, "Working")
  exchange.progress = { id = "status", text = { "Working · 2s · 1 tool", "Checking source" }, metadata = {} }
  thread.present(card, { exchange }, "fork")
  eq(card.replies[1].body_lines, exchange.progress.text)
  eq(card.replies[1].preview.block, exchange.progress)
  eq(card.replies[1].message, nil)
  exchange.progress, exchange.active_state, exchange.interrupted = nil, nil, true
  thread.present(card, { exchange }, "fork")
  eq(card.replies[1].status[1].text, "Interrupted")
  eq(card.replies[1].message, nil)
  exchange.interrupted = nil
  exchange.active_state, exchange.response, exchange.response_stream_id = nil, "Answer", "answer"
  thread.present(card, { exchange }, "fork")
  eq(card.body, "Question")
  eq(#card.replies, 1)
  eq(card.replies[1].body_lines, { "Answer" })
  eq(card.replies[1].message, { session_id = "fork", exchange_id = "42", stream_id = "answer" })
end

T["watch refreshes status without rereading history until the exchange settles"] = function()
  local thread = require("forge.shared.inline_thread")
  local client = require("forge.client")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local wait = dofile("nvim/lua/forge/tests/support/wait.lua")
  local requests = mock_client.record()
  local notify, unsubscribed
  stub(client, "session_events_subscribe", function(listener)
    notify = listener
    return function() unsubscribed = true end
  end)
  local shown
  local close = thread.watch({ fork_session_id = "fork" }, function(snapshot, failure)
    assert(not failure, failure)
    shown = snapshot
  end, function() return { columns = 74 } end)
  MiniTest.finally(close)
  eq(requests[1].spec.method, "thread.exchange.list")
  requests[1].callback({ { exchange_id = "1", prompt = "Question", active_state = "running" } })
  wait(function() return #requests == 2 end, "initial status was absent")
  eq(requests[2].spec, { session_id = "fork", method = "thread.status.get", params = { width = { columns = 74 } } })
  requests[2].callback({ exchange_id = "1", block = { id = "status", text = { "Working", "Checking scope" }, metadata = {} } })
  eq(shown[1].progress.text[2], "Checking scope")
  notify("document_changed", { status = { kind = "working" } }, "another-fork")
  notify("document_changed", { status = { kind = "working" } }, "fork")
  wait(function() return #requests == 3 end, "updated status was absent")
  eq(requests[3].spec.method, "thread.status.get")
  requests[3].callback({ exchange_id = "1", block = { id = "status", text = { "Working", "Checking tests" }, metadata = {} } })
  eq(shown[1].progress.text[2], "Checking tests")
  notify("document_changed", { status = { kind = "idle" } }, "fork")
  wait(function() return #requests == 4 end, "settlement did not reload the exchange")
  eq(requests[4].spec.method, "thread.exchange.list")
  requests[4].callback({ { exchange_id = "1", prompt = "Question", response = "Answer" } })
  eq(shown, { { exchange_id = "1", prompt = "Question", response = "Answer" } })
  close()
  eq(unsubscribed, true)
end

T["present attaches suggestion context only to answers with a suggestion fence"] = function()
  local thread = require("forge.shared.inline_thread")
  local card = { body = "", source_line = 1 }
  local exchanges = {
    { exchange_id = "1", prompt = "Question", response = "Plain answer", opening_context = "Opening context" },
    { exchange_id = "2", prompt = "Follow-up", response = "Try this:\n\n```suggestion 1-1\nlocal x = 1\n```" },
  }
  thread.present(card, exchanges, "fork")
  eq(vim.tbl_map(function(reply) return reply.heading end, card.replies), { "Answer", "Question", "Answer" })
  eq(card.replies[1].suggestion, nil)
  eq(card.replies[2].suggestion, nil)
  eq(card.replies[3].suggestion, { request = "Follow-up", opening = "Opening context" })
end

T["watch reads the opening request once when an answer has a suggestion fence"] = function()
  local thread = require("forge.shared.inline_thread")
  local client = require("forge.client")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local wait = dofile("nvim/lua/forge/tests/support/wait.lua")
  local requests = mock_client.record()
  local notify
  stub(client, "session_events_subscribe", function(listener)
    notify = listener
    return function() end
  end)
  local shown
  local close = thread.watch({ fork_session_id = "fork" }, function(snapshot)
    shown = snapshot
  end, function() return { columns = 74 } end)
  MiniTest.finally(close)
  local fenced = "```suggestion 1-1\nlocal x = 1\n```"
  requests[1].callback({ { exchange_id = "1", prompt = "Question", response = "Answer" } })
  notify("input_changed", {}, "fork")
  wait(function() return #requests == 2 end, "plain refresh was absent")
  eq(requests[2].spec.params, {})
  requests[2].callback({ { exchange_id = "1", prompt = "Question", response = fenced } })
  notify("input_changed", {}, "fork")
  wait(function() return #requests == 3 end, "fenced answer did not read the opening request")
  eq(requests[3].spec.params, { include_handoff = true })
  requests[3].callback({ { exchange_id = "1", prompt = "Question", response = fenced, opening_context = "Opening" } })
  notify("input_changed", {}, "fork")
  wait(function() return #requests == 4 end, "later refresh was absent")
  eq(requests[4].spec.params, {})
  requests[4].callback({ { exchange_id = "1", prompt = "Question", response = fenced } })
  eq(shown[1].opening_context, "Opening")
end

return T
