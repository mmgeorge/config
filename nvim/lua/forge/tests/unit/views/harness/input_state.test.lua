-- Unit tests for `forge.views.harness.input_state` (input_state.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["input_state"] = function()
  local client = require("forge.client")
  local input = require("forge.views.harness.input_state")
  local submission = require("forge.views.harness.prompt_submission")
  local activity = require("forge.views.harness.activity")
  local activity_fixture = dofile("nvim/lua/forge/tests/support/activity.lua")
  local requests = mock_client.record()
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local generation = 1
  client.host_get_generation = function() return generation end
  local state = { session = { id = "input-projection" }, runtime_epoch = "first", queue = {} }
  activity_fixture.set_busy(state, true)
  local renders = 0
  input.attach(state, function() renders = renders + 1 end)
  requests[1].callback({ revision = 0, suspended = false, messages = {} })
  state.composer_buf = buffer.scratch()
  local context = { document = "composer", buffer = state.composer_buf, is_current = function() return true end }
  local function update(revision, messages, removed)
    input.receive(state, { revision = revision, suspended = false, upsert = messages or {}, removed = removed or {},
      execution_busy = false })
  end
  local function queued(request)
    local message = vim.deepcopy(request.spec.params.action.message)
    assert(message.delivery == nil and message.submission_id == nil and message.route == nil,
      "caller manufactured host delivery metadata")
    message.revision, message.delivery = 1, "queued"
    return message
  end

  buffer.set(state.composer_buf, { "first prompt" })
  local completed = 0
  submission.start(state, { context = context }, function() completed = completed + 1 end)
  local first = requests[#requests]
  assert(buffer.line(state.composer_buf, 1) == "" and #state.pending_submit == 1 and #state.pending_steer == 0,
    "unacknowledged editor draft was interpreted as steering")
  input.submit(state, "second prompt", {}, "queue")
  local second = requests[#requests]
  assert(#requests == 3, "Lua held an independent input command queue")
  local a, b = queued(first), queued(second)
  update(1, { a })
  update(2, { b })
  -- Only the explicitly queued message waits visibly; the automatic one awaits the host's claim.
  assert(#state.queue == 1 and state.queue[1].id == b.id and #state.pending_submit == 1 and #state.pending_steer == 0)
  second.callback({ revision = 2, operation_id = second.spec.params.id, upsert = {}, removed = {} })
  local identity = state.pending_submit[1]
  a.delivery, a.route, a.revision = "delivering", "steering", 2
  update(3, { a })
  assert(#state.pending_steer == 1 and state.pending_steer[1] == identity,
    "host routing did not preserve the queue editor's entry identity")
  a.delivery, a.revision = "accepted", 3
  update(4, { a })
  update(5, {}, { a.id })
  first.callback({ revision = 1, operation_id = first.spec.params.id, upsert = { queued(first) }, removed = {} })
  first.callback({ revision = 1, operation_id = first.spec.params.id, upsert = { queued(first) }, removed = {} })
  assert(completed == 1 and #state.queue == 1 and state.queue[1].id == b.id,
    "late or duplicate command reply resurrected accepted input")
  assert(activity.busy(state), "input projection changed authoritative activity")

  input.perform(state, { kind = "reserve", id = b.id, revision = 1, reservation = "edit" })
  local reserve = requests[#requests]
  assert(state.queue[1].reservation == nil, "Lua granted an edit reservation")
  b.reservation, b.revision = "edit", 2
  reserve.callback({ revision = 6, operation_id = reserve.spec.params.id, upsert = { b }, removed = {} })
  input.perform(state, { kind = "commit", reservation = "edit", edits = {
    { id = b.id, revision = 2, text = "edited prompt", attachments = {} },
  } })
  local commit = requests[#requests]
  assert(state.queue[1].text == "second prompt", "Lua committed input before host acknowledgement")
  commit.callback({ revision = 7, operation_id = commit.spec.params.id, upsert = {}, removed = {}, error = "edit conflict" })
  assert(state.queue[1].text == "second prompt" and #errors == 1)

  buffer.set(state.composer_buf, { "retain this rejected draft" })
  submission.start(state, { context = context }, function() end)
  local rejected = requests[#requests]
  buffer.set(state.composer_buf, { "newer typing" })
  local before = #requests
  rejected.callback(nil, "not admitted", { code = "not_admitted" })
  assert(#requests == before, "feature-level recovery replayed a rejected command")
  assert(buffer.line(state.composer_buf, 1) == "newer typing", "failure overwrote newer editor text")
  local draft = state.queue[#state.queue]
  assert(draft.local_only and draft.draft_state == "rejected" and draft.delivery == nil)
  input.retry(state, draft)
  local retried = requests[#requests]
  local recovered = queued(retried)
  eq(recovered.id, rejected.spec.params.action.message.id)
  retried.callback({ revision = 8, operation_id = retried.spec.params.id, upsert = { recovered }, removed = {} })

  local original_defer = vim.defer_fn
  vim.defer_fn = function() error("input projection installed a retry timer") end
  update(11)
  assert(state.input.revision == 8 and requests[#requests].spec.method == "session.input.get",
    "a delta with a missing baseline was committed")
  local refresh = requests[#requests]
  update(12)
  assert(requests[#requests] == refresh, "missing baseline started competing refreshes")
  refresh.callback({ revision = 12, suspended = false, messages = { b, recovered } })
  assert(state.input.revision == 12 and state.input.required_revision == nil)
  update(9, {}, { b.id })
  assert(#state.queue == 2, "stale input event changed the current projection")
  vim.defer_fn = original_defer

  input.submit(state, "unconfirmed", {}, "queue")
  local uncertain = requests[#requests]
  before = #requests
  uncertain.callback(nil, "outcome unconfirmed", { code = "outcome_unknown" })
  local unknown = state.queue[#state.queue]
  assert(unknown.local_only and unknown.draft_state == "unknown" and #requests == before)
  input.retry(state, unknown)
  assert(#requests == before, "uncertain submission was blindly resent")
  input.submit(state, "pending at restart", {}, "queue")
  local pending = requests[#requests]
  generation, state.runtime_epoch = 2, "second"
  input.refresh(state)
  requests[#requests].callback({ revision = 0, suspended = true, messages = {} })
  pending.callback(nil, "old host response", { code = "outcome_unknown" })
  assert(#state.pending_submit == 0 and #state.pending_steer == 0)
  for _, entry in ipairs(state.queue) do
    assert(entry.local_only and entry.draft_state == "unknown", "host replacement replayed a draft")
  end
  assert(renders > 0)
end

-- A prompt that a Stop returns unsent stays in the host's queue. The editor sends no second
-- request for it and never writes it into the composer, whatever the composer holds.
T["retracted_input"] = function()
  local input = require("forge.views.harness.input_state")
  local submission = require("forge.views.harness.prompt_submission")
  local requests = mock_client.record()
  local state = { session = { id = "cancelled-input" }, queue = {} }
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, false)
  input.attach(state, function() end)
  requests[1].callback({ revision = 0, suspended = false, messages = {} })
  state.composer_buf = buffer.scratch()
  local context = { document = "draft", buffer = state.composer_buf, is_current = function() return true end }
  local scenarios = { { newer = false }, { newer = true }, { newer = false, late = true }, { newer = true, late = true },
    { newer = false, claimed = true } }
  for index, scenario in ipairs(scenarios) do
    buffer.set(state.composer_buf, { "Cancel this prompt" })
    submission.start(state, { context = context }, function() end)
    local request = requests[#requests]
    local message = vim.deepcopy(request.spec.params.action.message)
    message.revision = 1
    local revision = state.input.revision + 1
    request.callback({ operation_id = request.spec.params.id, revision = revision,
      suspended = false, upsert = { message }, removed = {} })
    if scenario.newer then buffer.set(state.composer_buf, { "Newer unsent draft" }) end
    if scenario.claimed then
      -- The foreground claims and accepts the submission before the user cancels it.
      local accepted = vim.tbl_extend("force", message, { delivery = "accepted", revision = 2 })
      input.receive(state, { revision = revision + 1, suspended = false, upsert = { accepted }, removed = {} })
      revision = revision + 1
    end
    local unsent = { id = "retracted:" .. index, revision = 1, text = "Cancel this prompt", attachments = {},
      purpose = { kind = "user" }, intent = "queue", delivery = "failed",
      error = "Interrupted before the model replied. Retry to send it again." }
    local count = #requests
    local cancellation = { revision = revision + 1, suspended = true,
      upsert = { unsent }, removed = { message.id }, retracted = message.id }
    if scenario.late then
      input.receive(state, { revision = revision + 2,
        snapshot = { revision = revision + 2, control_revision = 9, suspended = true, messages = { unsent } } })
    end
    input.receive(state, cancellation)
    input.receive(state, cancellation)
    if scenario.late then
      assert(state.input.revision == revision + 2 and state.input.control_revision == 9,
        "late retraction regressed the authoritative input projection")
    end
    eq(buffer.line(state.composer_buf, 1), scenario.newer and "Newer unsent draft" or "")
    eq(#requests, count)
    eq(vim.tbl_map(function(entry) return { entry.id, entry.delivery, entry.local_only } end, state.queue),
      { { unsent.id, "failed" } })
    input.receive(state, { revision = state.input.revision + 1, suspended = true, upsert = {}, removed = { unsent.id } })
    eq(#state.queue, 0)
  end
end

T["retraction_into_queue_edit"] = function()
  local input = require("forge.views.harness.input_state")
  local submission = require("forge.views.harness.prompt_submission")
  local requests = mock_client.record()
  local state = { session = { id = "queue-edit-retraction" }, queue = {} }
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, false)
  input.attach(state, function() end)
  requests[1].callback({ revision = 0, suspended = false, messages = {} })
  state.composer_buf = buffer.scratch()
  local context = { document = "draft", buffer = state.composer_buf, is_current = function() return true end }
  buffer.set(state.composer_buf, { "Retract me" })
  submission.start(state, { context = context }, function() end)
  local request = requests[#requests]
  local message = vim.deepcopy(request.spec.params.action.message)
  message.revision = 1
  request.callback({ operation_id = request.spec.params.id, revision = 1, suspended = false, upsert = { message }, removed = {} })
  -- An empty queue edit owns the composer; the retraction must not write into it.
  state.queue_edit = { drafts = {}, entry = {} }
  local unsent = { id = "retracted:queue-edit", revision = 1, text = "Retract me", attachments = {},
    purpose = { kind = "user" }, intent = "queue", delivery = "failed", error = "Interrupted before the model replied." }
  local count = #requests
  input.receive(state, { revision = 2, suspended = true, upsert = { unsent }, removed = { message.id }, retracted = message.id })
  eq(buffer.line(state.composer_buf, 1), "")
  -- The host's unsent entry is the only copy; the editor neither removes nor duplicates it.
  eq(#requests, count)
  eq(vim.tbl_map(function(entry) return { entry.id, entry.local_only } end, state.queue), { { unsent.id } })
end

T["perform_settles_after_ownership_change"] = function()
  local input = require("forge.views.harness.input_state")
  local requests = mock_client.record()
  notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local state = { session = { id = "settled-owner" }, queue = {} }
  input.attach(state, function() end)
  requests[1].callback({ revision = 0, suspended = false, messages = {} })
  local settled
  input.submit(state, "explain", {}, "auto", nil, function(failure) settled = failure end)
  local request = requests[#requests]
  state.session = { id = "another-session" }
  request.callback({ operation_id = request.spec.params.id, revision = 1, suspended = false, upsert = {}, removed = {} })
  assert(type(settled) == "string", "a command settled after the view changed owner never answered its caller")
end

-- A session fixture whose every input render is recorded, so a case can assert on a placement
-- that the coalesced status render would only show some of the time.
local function placement_fixture(session_id, status_kind)
  local input = require("forge.views.harness.input_state")
  local requests = mock_client.record()
  local state = { session = { id = session_id }, queue = {}, status = { kind = status_kind } }
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, status_kind ~= "idle")
  local fixture = { input = input, state = state, requests = requests, renders = {} }
  input.attach(state, function()
    fixture.renders[#fixture.renders + 1] = { queue = #state.queue, handoff = #(state.pending_handoff or {}),
      steering = #state.pending_steer }
  end)
  requests[1].callback({ revision = 0, suspended = false, messages = {} })
  ---Answer the newest submission as the host does and return the committed message.
  function fixture.commit()
    local request = requests[#requests]
    local message = vim.deepcopy(request.spec.params.action.message)
    message.revision, message.delivery = 1, "queued"
    request.callback({ operation_id = request.spec.params.id, revision = state.input.revision + 1,
      suspended = false, upsert = { vim.deepcopy(message) }, removed = {} })
    return message
  end
  ---Publish the next delivery state of `message`.
  function fixture.deliver(message, delivery, route)
    message.delivery, message.route, message.revision = delivery, route, message.revision + 1
    input.receive(state, { revision = state.input.revision + 1, suspended = false,
      upsert = { vim.deepcopy(message) }, removed = {} })
  end
  return fixture
end

T["idle_submission_never_renders_a_queue_row"] = function()
  local fixture = placement_fixture("idle-submission", "idle")
  fixture.input.submit(fixture.state, "Explain the module", {}, "auto")
  local message = fixture.commit()
  -- The host's hand-off phase can report working before the editor hears of the claim.
  fixture.state.status = { kind = "working" }
  fixture.deliver(message, "queued")
  fixture.deliver(message, "delivering", "turn")
  fixture.deliver(message, "accepted", "turn")
  for _, render in ipairs(fixture.renders) do
    eq(render, { queue = 0, handoff = 0, steering = 0 })
  end
  eq(#fixture.state.pending_submit, 0)
end

T["follow_up_stays_staged_until_its_turn_is_accepted"] = function()
  local fixture = placement_fixture("follow-up-hand-off", "working")
  local state = fixture.state
  fixture.input.submit(state, "Then summarize it", {}, "queue")
  local message = fixture.commit()
  eq(#state.queue, 1)
  local identity = state.queue[1]
  -- The turn ended and the owner claimed the follow-up; its prompt is not in the transcript yet.
  state.status = { kind = "idle" }
  fixture.deliver(message, "delivering", "turn")
  eq(#state.queue, 0)
  eq(state.pending_handoff, { identity })
  eq(#state.pending_submit, 0)
  fixture.deliver(message, "accepted", "turn")
  eq(#state.pending_handoff, 0)
  eq(state.input.follow_up, {})
end

T["unanswered_submission_surfaces_after_the_notice_delay"] = function()
  local deferred = dofile("nvim/lua/forge/tests/support/deferred.lua")
  local fixture = placement_fixture("unanswered-submission", "idle")
  local state, input = fixture.state, fixture.input
  local timers = deferred.install({ input.submission_notice_delay_ms })
  local staging = require("forge.views.harness.queue_editor").staging

  -- A submission the host answers within the delay never gains a row, even after the delay.
  input.submit(state, "Answered promptly", {}, "auto")
  local prompt = fixture.commit()
  fixture.deliver(prompt, "delivering", "turn")
  fixture.deliver(prompt, "accepted", "turn")
  local settled = #fixture.renders
  timers.fire(input.submission_notice_delay_ms)
  eq(#fixture.renders, settled)
  for _, render in ipairs(fixture.renders) do eq(render.queue + render.handoff, 0) end

  -- An owner holding commands leaves the request unanswered; the prompt must not stay hidden.
  input.submit(state, "Held by a stop", {}, "auto")
  eq(#state.queue, 0)
  eq(#state.pending_submit, 1)
  eq(timers.fire(input.submission_notice_delay_ms), 1)
  eq(vim.tbl_map(function(staged) return staged.text end, staging(state, nil, state.queue)),
    { "[submitting] Held by a stop" })
  eq(#state.pending_submit, 0)
  -- The row then follows the prompt until its turn shows it in the transcript.
  local held = fixture.commit()
  eq(vim.tbl_map(function(staged) return staged.text end, staging(state, nil, state.queue)), { "Held by a stop" })
  fixture.deliver(held, "delivering", "turn")
  eq(#state.queue, 0)
  eq(#state.pending_handoff, 1)
  fixture.deliver(held, "accepted", "turn")
  eq(#state.pending_handoff, 0)

  -- A committed prompt that no owner claims is as hidden as an unanswered one.
  input.submit(state, "Committed but unclaimed", {}, "auto")
  fixture.commit()
  eq(#state.queue, 0)
  timers.fire(input.submission_notice_delay_ms)
  eq(#state.queue, 1)
end

-- The host produces a task's planning and continuation input itself, and an idle owner claims it
-- at once; drawing it as a queued follow-up flashed a row for the moment before that claim. Such
-- input waits out the notice delay like this view's own submissions, while input another view
-- submitted, and everything in a paused queue, still shows at once.
T["host_produced_input_surfaces_only_after_the_notice_delay"] = function()
  local deferred = dofile("nvim/lua/forge/tests/support/deferred.lua")
  local fixture = placement_fixture("host-produced-input", "idle")
  local state, input = fixture.state, fixture.input
  local timers = deferred.install({ input.submission_notice_delay_ms })
  local revision = 0
  local function publish(message, suspended)
    revision = revision + 1
    input.receive(state, { revision = revision, suspended = suspended or false,
      upsert = { vim.deepcopy(message) }, removed = {} })
  end
  local planning = { id = "task-input:plan", text = "Add a function moneyAllocate", revision = 1, delivery = "queued",
    intent = "auto", purpose = { kind = "task_entry", revision = "plan", id = "plan" } }

  -- Claimed within the delay, the task's input never gains a row.
  publish(planning)
  eq(#state.queue, 0)
  planning.delivery, planning.route = "delivering", "turn"
  publish(planning)
  planning.delivery = "accepted"
  publish(planning)
  timers.fire(input.submission_notice_delay_ms)
  for _, render in ipairs(fixture.renders) do eq(render.queue + render.handoff, 0) end

  -- Unclaimed past the delay, it shows as waiting.
  local continuation = { id = "task-input:continue", text = "Continue the plan", revision = 1, delivery = "queued",
    intent = "auto", purpose = { kind = "task_continuation", revision = "plan", id = "continue",
      completed_turn_id = "turn", reason = "budget" } }
  publish(continuation)
  eq(#state.queue, 0)
  eq(timers.fire(input.submission_notice_delay_ms), 1)
  eq(#state.queue, 1)

  -- Another view's submission and a paused queue's task input both show at once.
  local foreign = { id = "other-view", text = "From another tab", revision = 1, delivery = "queued",
    intent = "auto", purpose = { kind = "user" } }
  publish(foreign)
  eq(#state.queue, 2)
  local paused = { id = "task-input:paused", text = "Resume the plan", revision = 1, delivery = "queued",
    intent = "auto", purpose = { kind = "task_continuation", revision = "plan", id = "paused",
      completed_turn_id = "turn", reason = "paused" } }
  publish(paused, true)
  eq(#state.queue, 3)
end

T["submission_after_a_cancellation_never_renders_a_queue_row"] = function()
  local fixture = placement_fixture("after-cancellation", "idle")
  local state, input = fixture.state, fixture.input
  -- A cancellation leaves the stopped prompt as a failed follow-up and the status not yet idle.
  local stopped = { id = "retracted:stopped", revision = 1, text = "Stopped prompt", attachments = {},
    purpose = { kind = "user" }, intent = "queue", delivery = "failed", error = "Interrupted before the model replied." }
  input.receive(state, { revision = 1, suspended = false, upsert = { stopped }, removed = {} })
  state.status = { kind = "stopping" }
  local before = #fixture.renders
  input.submit(state, "Start over", {}, "auto")
  local message = fixture.commit()
  state.status = { kind = "working" }
  fixture.deliver(message, "delivering", "turn")
  fixture.deliver(message, "accepted", "turn")
  for index = before + 1, #fixture.renders do
    eq(fixture.renders[index], { queue = 1, handoff = 0, steering = 0 })
  end
end

T["steering_never_renders_as_a_queued_follow_up"] = function()
  local fixture = placement_fixture("steering-placement", "working")
  local state, input = fixture.state, fixture.input
  input.submit(state, "Steer the essay", {}, "auto")
  local message = fixture.commit()
  fixture.deliver(message, "queued")
  fixture.deliver(message, "delivering", "steering")
  eq(#state.pending_steer, 1)
  for _, render in ipairs(fixture.renders) do eq(render.queue, 0) end
end

-- While the provider is still starting its turn the host keeps a steer unclaimed, so the notice
-- delay used to draw it under "Queued follow-up inputs". A steer the running turn will take waits
-- in the "Steering active turn" section instead; an approval, a wait for children, and a paused
-- queue hold input, so those still list it as a queued follow-up.
T["unclaimed_steer_waits_under_steering_after_the_notice_delay"] = function()
  local deferred = dofile("nvim/lua/forge/tests/support/deferred.lua")
  local fixture = placement_fixture("waiting-steer", "working")
  local state, input = fixture.state, fixture.input
  local timers = deferred.install({ input.submission_notice_delay_ms })
  local staging = require("forge.views.harness.queue_editor").staging

  input.submit(state, "Reply with alpha", {}, "auto")
  local steer = fixture.commit()
  eq(timers.fire(input.submission_notice_delay_ms), 1)
  eq(#state.queue, 0)
  eq(vim.tbl_map(function(staged) return staged.text end, staging(state, nil, state.pending_steer)),
    { "Reply with alpha" })
  local identity = state.pending_steer[1]
  fixture.deliver(steer, "delivering", "steering")
  eq(state.pending_steer, { identity })
  eq(vim.tbl_map(function(staged) return staged.text end, staging(state, nil, state.pending_steer)),
    { "Reply with alpha" })
  fixture.deliver(steer, "accepted", "steering")
  eq(state.pending_steer, { identity })
  for _, render in ipairs(fixture.renders) do eq(render.queue + render.handoff, 0) end

  -- A turn that ended before the steer reached it starts the steer as its own turn, keeping its row.
  input.submit(state, "Then summarize", {}, "auto")
  local late = fixture.commit()
  timers.fire(input.submission_notice_delay_ms)
  local late_identity = state.pending_steer[#state.pending_steer]
  eq(late_identity.id, late.id)
  state.status = { kind = "idle" }
  fixture.deliver(late, "delivering", "turn")
  eq(state.pending_handoff, { late_identity })

  for _, holding in ipairs({ { kind = "awaiting_approval" }, { kind = "waiting_for_agent", agent_count = 2 } }) do
    state.status = holding
    input.submit(state, "Held prompt", {}, "auto")
    local held = fixture.commit()
    timers.fire(input.submission_notice_delay_ms)
    eq(state.queue[#state.queue].id, held.id)
    for _, staged in ipairs(state.pending_steer) do assert(staged.id ~= held.id, "a held prompt was drawn as steering") end
  end

  -- An interrupt that pauses the queue moves a waiting steer into the paused queue.
  state.status = { kind = "working" }
  input.submit(state, "Paused prompt", {}, "auto")
  local paused = fixture.commit()
  timers.fire(input.submission_notice_delay_ms)
  eq(state.pending_steer[#state.pending_steer].id, paused.id)
  input.receive(state, { revision = state.input.revision + 1, suspended = true, upsert = {}, removed = {} })
  eq(state.queue[#state.queue].id, paused.id)
  for _, staged in ipairs(state.pending_steer) do assert(staged.id ~= paused.id, "a paused prompt stayed in steering") end
end

-- A stop holds every unclaimed submission, so a steer still waiting when the user stops the turn
-- moves into the queue at once and stays there, unsent, after the stop settles.
T["waiting_steer_moves_to_the_queue_when_the_turn_stops"] = function()
  local deferred = dofile("nvim/lua/forge/tests/support/deferred.lua")
  local fixture = placement_fixture("stopped-steer", "working")
  local state, input = fixture.state, fixture.input
  local timers = deferred.install({ input.submission_notice_delay_ms })
  input.submit(state, "Also mention the word anchor once.", {}, "auto")
  local steer = fixture.commit()
  timers.fire(input.submission_notice_delay_ms)
  eq(state.pending_steer[1].id, steer.id)
  state.status = { kind = "stopping" }
  input.status_changed(state)
  eq(vim.tbl_map(function(entry) return entry.id end, state.queue), { steer.id })
  eq(#state.pending_steer, 0)
  state.status = { kind = "idle" }
  input.receive(state, { revision = state.input.revision + 1, suspended = true, upsert = {}, removed = {} })
  eq(vim.tbl_map(function(entry) return entry.id end, state.queue), { steer.id })
end

-- The host reports a steer accepted before its exchange holds the acknowledged copy, so dropping
-- the staged row at acceptance left the "Steering active turn" section without it for a frame.
T["accepted_steer_stays_staged_until_the_turn_that_took_it_ends"] = function()
  local fixture = placement_fixture("accepted-steer", "working")
  local state, input = fixture.state, fixture.input
  input.submit(state, "Steer the essay", {}, "auto")
  local message = fixture.commit()
  fixture.deliver(message, "delivering", "steering")
  local first = #fixture.renders
  fixture.deliver(message, "accepted", "steering")
  for index = first, #fixture.renders do eq(fixture.renders[index].steering, 1) end
  local activity = require("forge.views.harness.activity")
  activity.receive(state, { phase = "idle", revision = state.activity.revision + 1 }, state.runtime_epoch)
  eq(#state.pending_steer, 0)
end

T["withdrawn_entries_leave_the_queue_before_the_host_answers"] = function()
  local fixture = placement_fixture("withdrawn-entries", "working")
  local state, input, requests = fixture.state, fixture.input, fixture.requests
  local queued = { id = "queued-entry", revision = 2, text = "Delete me", attachments = {},
    purpose = { kind = "user" }, intent = "queue", delivery = "queued", reservation = "edit" }
  input.receive(state, { revision = 1, suspended = false, upsert = { queued }, removed = {} })
  eq(#state.queue, 1)
  -- An empty edit deletes the message; the row must not return while the commit is in flight.
  input.perform(state, { kind = "commit", reservation = "edit", edits = {
    { id = queued.id, revision = 2, text = "", attachments = {} } } })
  eq(#state.queue, 0)
  local commit = requests[#requests]
  notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  commit.callback(nil, "edit conflict")
  eq(vim.tbl_map(function(entry) return entry.id end, state.queue), { queued.id })

end

T["failed_submission_returns_to_the_composer_or_its_row"] = function()
  local input = require("forge.views.harness.input_state")
  local submission = require("forge.views.harness.prompt_submission")
  local requests = mock_client.record()
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local state = { session = { id = "failed-submission" }, queue = {} }
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, false)
  input.attach(state, function() end)
  requests[1].callback({ revision = 0, suspended = false, messages = {} })
  state.composer_buf = buffer.scratch()
  local context = { document = "composer", buffer = state.composer_buf, is_current = function() return true end }

  -- The composer is still free, so the text returns there and no failed row duplicates it.
  buffer.set(state.composer_buf, { "Restart failed" })
  submission.start(state, { context = context }, function() end)
  requests[#requests].callback(nil, "provider restart failed")
  eq(buffer.line(state.composer_buf, 1), "Restart failed")
  eq(#state.queue, 0)
  eq(#errors, 1)

  -- Newer typing keeps the composer; the text stays in a failed row with the host's reason.
  submission.start(state, { context = context }, function() end)
  local second = requests[#requests]
  buffer.set(state.composer_buf, { "newer typing" })
  second.callback({ revision = 1, upsert = {}, removed = {}, error = "Session unavailable" })
  eq(buffer.line(state.composer_buf, 1), "newer typing")
  eq(vim.tbl_map(function(entry) return { entry.text, entry.error } end, state.queue),
    { { "Restart failed", "Session unavailable" } })

  -- A session that became unavailable while the request was in flight still keeps the text.
  input.discard_rejected(state, state.queue[1].id)
  buffer.set(state.composer_buf, { "Lost in the restart" })
  submission.start(state, { context = context }, function() end)
  local third = requests[#requests]
  buffer.set(state.composer_buf, { "typed meanwhile" })
  state.host_error = "Provider restart failed"
  third.callback(nil, "Provider restart failed")
  eq(vim.tbl_map(function(entry) return { entry.text, entry.draft_state } end, state.queue),
    { { "Lost in the restart", "rejected" } })
end

T["unknown_submission_stays_out_of_an_empty_composer"] = function()
  local input = require("forge.views.harness.input_state")
  local submission = require("forge.views.harness.prompt_submission")
  local requests = mock_client.record()
  notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local state = { session = { id = "unknown-submission" }, queue = {}, composer_buf = buffer.scratch() }
  input.attach(state, function() end)
  requests[1].callback({ revision = 0, suspended = false, messages = {} })
  local context = { document = "composer", buffer = state.composer_buf, is_current = function() return true end }
  buffer.set(state.composer_buf, { "The host may have accepted this" })
  submission.start(state, { context = context }, function() end)
  requests[#requests].callback(nil, "outcome unconfirmed", { code = "outcome_unknown" })
  eq(buffer.line(state.composer_buf, 1), "")
  eq(vim.tbl_map(function(entry) return entry.draft_state end, state.queue), { "unknown" })
end

T["input_during_idle_compaction_waits_as_a_follow_up"] = function()
  local deferred = dofile("nvim/lua/forge/tests/support/deferred.lua")
  local fixture = placement_fixture("compaction-placement", "working")
  local state, input = fixture.state, fixture.input
  local timers = deferred.install({ input.submission_notice_delay_ms })
  state.status = { kind = "compacting", turn_waiting = false }
  input.submit(state, "After compaction", {}, "auto")
  fixture.commit()
  eq(timers.fire(input.submission_notice_delay_ms), 1)
  eq(#state.pending_steer, 0)
  eq(vim.tbl_map(function(entry) return entry.text end, state.queue), { "After compaction" })
end

-- A steer sent while the provider is still starting its turn cannot be claimed yet. Held undrawn for
-- the notice delay, it was in neither the composer nor the status split for half a second. A running
-- turn takes the message as steering, so the steering section lists it from the start. Progress
-- labels still wait for the delay, so a submission that settles promptly never shows one for a frame.
T["steer_text_stays_unchanged_after_the_notice_delay"] = function()
  local deferred = dofile("nvim/lua/forge/tests/support/deferred.lua")
  local fixture = placement_fixture("early-steer", "working")
  local state, input = fixture.state, fixture.input
  local timers = deferred.install({ input.submission_notice_delay_ms })
  local staging = require("forge.views.harness.queue_editor").staging
  local function texts(entries)
    return vim.tbl_map(function(staged) return staged.text end, staging(state, nil, entries))
  end

  input.submit(state, "Also mention cache locality.", {}, "auto")
  eq(texts(state.pending_steer), { "Also mention cache locality." })
  eq(#state.pending_submit, 0)
  local steer = fixture.commit()
  eq(texts(state.pending_steer), { "Also mention cache locality." })
  -- The heading already explains that delivery is pending.
  eq(timers.fire(input.submission_notice_delay_ms), 1)
  eq(texts(state.pending_steer), { "Also mention cache locality." })
  fixture.deliver(steer, "delivering", "steering")
  eq(texts(state.pending_steer), { "Also mention cache locality." })
  for _, render in ipairs(fixture.renders) do eq(render.queue + render.handoff, 0) end

  -- A follow-up the host confirms within the delay never reads `[submitting]`.
  input.submit(state, "Confirmed follow-up", {}, "queue")
  eq(texts(state.queue), { "Confirmed follow-up" })
  fixture.commit()
  eq(texts(state.queue), { "Confirmed follow-up" })
  -- One the host has not answered when the delay passes does.
  input.submit(state, "Unanswered follow-up", {}, "queue")
  eq(texts(state.queue), { "Confirmed follow-up", "Unanswered follow-up" })
  timers.fire(input.submission_notice_delay_ms)
  eq(texts(state.queue), { "Confirmed follow-up", "[submitting] Unanswered follow-up" })
  local draft = state.input.drafts[1]
  input.received(state, { id = draft.id, operation_id = "another-operation" })
  eq(texts(state.queue), { "Confirmed follow-up", "[submitting] Unanswered follow-up" })
  input.received(state, { id = draft.id, operation_id = draft.operation_id })
  eq(texts(state.queue), { "Confirmed follow-up", "Unanswered follow-up" })
  eq(draft.draft_state, "pending")
  fixture.commit()
  eq(#state.input.drafts, 0)
end

-- A prompt the owner claimed for its own turn is shown by that turn's exchange. Staging it as a
-- follow-up once the notice delay passed gave the host a row it hid only while the exchange
-- existed, so a Stop that removed the exchange to return the prompt drew the row under "Queued
-- follow-up inputs" for a frame. Every input render is sampled, because the row lived one frame.
T["claimed_prompt_stays_unstaged_through_an_early_stop"] = function()
  local deferred = dofile("nvim/lua/forge/tests/support/deferred.lua")
  local fixture = placement_fixture("early-stop", "idle")
  local state, input, requests = fixture.state, fixture.input, fixture.requests
  local timers = deferred.install({ input.submission_notice_delay_ms })
  local function texts(entries)
    return vim.tbl_map(function(entry) return entry.text end, entries)
  end

  -- A claimed prompt that returns to the queue unsent after the delay is drawn at once.
  input.submit(state, "Returned unsent", {}, "auto")
  local returned = fixture.commit()
  state.status = { kind = "working" }
  fixture.deliver(returned, "delivering", "turn")
  eq(timers.fire(input.submission_notice_delay_ms), 1)
  eq({ texts(state.queue), texts(state.pending_handoff) }, { {}, {} })
  fixture.deliver(returned, "queued")
  eq(texts(state.queue), { "Returned unsent" })
  input.receive(state, { revision = state.input.revision + 1, suspended = false, upsert = {}, removed = { returned.id } })
  fixture.renders = {}

  -- The next prompt opens a turn of its own, from an idle session.
  state.status = { kind = "idle" }
  state.composer_buf = buffer.scratch()
  input.submit(state, "Stop me early", {}, "auto", nil, nil, function(check_only)
    if not check_only then buffer.set(state.composer_buf, { "Stop me early" }) end
    return true
  end)
  local message = fixture.commit()
  fixture.deliver(message, "delivering", "turn")
  -- The provider is still starting the turn when the notice delay passes.
  timers.fire(input.submission_notice_delay_ms)
  -- The Stop retracts the prompt and then pauses the queue. The host's unsent copy is the only
  -- copy: the editor sends nothing more and leaves the composer alone.
  local unsent = { id = "retracted:early-stop", revision = 1, text = "Stop me early", attachments = {},
    purpose = { kind = "user" }, intent = "queue", delivery = "failed",
    error = "Interrupted before the model replied. Retry to send it again." }
  local revision, count = state.input.revision, #requests
  input.receive(state, { revision = revision + 1, suspended = false, upsert = { unsent },
    removed = { message.id }, retracted = message.id })
  input.receive(state, { revision = revision + 2,
    snapshot = { revision = revision + 2, control_revision = 1, suspended = true, messages = { unsent } } })
  eq(#requests, count)
  eq(buffer.line(state.composer_buf, 1), "")
  eq(texts(state.queue), { "Stop me early" })
end

-- A Stop that meets a send in flight queues a resend copy and keeps the provider, which can still
-- acknowledge the send. The host marks the copy unsettled until the Stop's interrupt settles and
-- then withdraws it or publishes it as final. Drawn from the Stop on, the copy showed as a
-- `delivery unknown` row under a paused queue heading and vanished a moment later. Every input
-- render is sampled, because the row lived for a fraction of a second.
T["unsettled_resend_copy_stays_undrawn_until_the_host_settles_it"] = function()
  local fixture = placement_fixture("unsettled-resend", "idle")
  local state, input = fixture.state, fixture.input
  local function stop_in_flight(text)
    input.submit(state, text, {}, "auto")
    local message = fixture.commit()
    fixture.deliver(message, "delivering", "turn")
    fixture.renders = {}
    local copy = { id = "resend:" .. message.id, revision = message.revision + 1, text = text, attachments = {},
      purpose = { kind = "user" }, intent = "queue", delivery = "queued", resend_of = "submission-" .. message.id,
      resend_unsettled = true }
    local revision = state.input.revision + 1
    input.receive(state, { revision = revision,
      snapshot = { revision = revision, control_revision = state.input.control_revision + 1, suspended = true,
        messages = { vim.deepcopy(copy) } } })
    return copy
  end

  -- The provider acknowledges the stopped send, and the host withdraws the copy.
  local acknowledged = stop_in_flight("Acknowledged after the Stop")
  -- The copy is no pending submission either, which would change what a second interrupt stops.
  eq({ #state.queue, #state.pending_submit }, { 0, 0 })
  input.receive(state, { revision = state.input.revision + 1, suspended = true, upsert = {},
    removed = { acknowledged.id } })
  eq({ #state.queue, #state.pending_submit }, { 0, 0 })
  for _, render in ipairs(fixture.renders) do
    eq(render, { queue = 0, handoff = 0, steering = 0 })
  end

  -- The interrupt settles without an acknowledgment, and the host publishes the copy as final.
  local unknown = stop_in_flight("Never acknowledged")
  eq({ #state.queue, #state.pending_submit }, { 0, 0 })
  unknown.resend_unsettled, unknown.revision = nil, unknown.revision + 1
  input.receive(state, { revision = state.input.revision + 1, suspended = true, upsert = { unknown }, removed = {} })
  eq({ #state.queue, #state.pending_submit }, { 1, 0 })
  eq(state.queue[1].text, "Never acknowledged")
end

-- A rejected prompt stays as a draft only the editor holds. Retrying it submits it again as a
-- follow-up, which does not resume a queue a Stop paused, so the first press of the retry key
-- left it waiting in the paused queue and only a second press ran it. One retry must queue the
-- draft and resume the queue.
T["retrying_a_returned_draft_resumes_the_paused_queue"] = function()
  local fixture = placement_fixture("returned-draft-retry", "idle")
  local state, input, requests = fixture.state, fixture.input, fixture.requests
  state.composer_buf = buffer.scratch()
  notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  input.receive(state, { revision = state.input.revision + 1, suspended = true, control_revision = 1,
    upsert = {}, removed = {} })
  input.submit(state, "Stopped early", {}, "queue")
  requests[#requests].callback({ revision = state.input.revision + 1, suspended = true, control_revision = 1,
    upsert = {}, removed = {}, error = "Session unavailable" })
  local draft = state.queue[1]
  eq({ draft.text, draft.local_only, draft.draft_state }, { "Stopped early", true, "rejected" })

  local count = #requests
  input.retry(state, draft)
  eq(#requests, count + 1)
  local submit = requests[#requests]
  eq({ submit.spec.params.action.kind, submit.spec.params.action.message.intent }, { "submit", "queue" })
  -- The host queues the follow-up and leaves the queue paused.
  local queued = vim.deepcopy(submit.spec.params.action.message)
  queued.revision, queued.delivery = 1, "queued"
  submit.callback({ operation_id = submit.spec.params.id, revision = state.input.revision + 1,
    suspended = true, control_revision = 1, upsert = { queued }, removed = {} })
  eq(#requests, count + 2)
  local resume = requests[#requests].spec.params
  eq({ resume.action, resume.control_revision }, { { kind = "resume" }, 1 })

  -- A retry the host rejects resumes nothing: the draft stays for another attempt.
  local function reject_newest()
    requests[#requests].callback({ revision = state.input.revision + 1, suspended = true, control_revision = 1,
      upsert = {}, removed = {}, error = "Session unavailable" })
  end
  input.submit(state, "Rejected prompt", {}, "queue")
  reject_newest()
  local rejected = vim.tbl_filter(function(entry) return entry.draft_state == "rejected" end, state.queue)[1]
  eq(rejected.text, "Rejected prompt")
  count = #requests
  input.retry(state, rejected)
  reject_newest()
  eq(#requests, count + 1)
end

return T
