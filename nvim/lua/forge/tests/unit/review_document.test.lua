local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

-- Replace the description renderer for cases that open an Overview but do not test its styling, so
-- they need no `markdown.source_style` host reply.
local function stub_description_markdown()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local markdown = require("forge.description_markdown")
  stub(markdown, "attach", function(options) return { options = options, active = true } end)
  stub(markdown, "refresh", function() end)
  stub(markdown, "detach", function(handle) if handle then handle.active = false end end)
end

-- Draft cases use a mock host runner. Each case answers the requests it sends through `callback`.
local function draft_harness()
  local review = require("forge.review_document")
  local requests, notices = {}, {}
  review._set_runner_for_test(function(method, params, callback)
    requests[#requests + 1] = { method = method, params = params, callback = callback }
  end)
  review.sync_editing = function() end
  review.sync_dirty = function() end
  review.refresh = function() end
  local state = {
    active = true,
    shown = true,
    explicit_repository = true,
    document = "review-draft",
    notice = function(message) notices[#notices + 1] = message end,
    draft = { revision = "rev-1", summary = "", comment = {} },
  }
  return review, state, requests, notices
end

T["review_capture"] = function()
  local comments = require("forge.review_comments")
  -- Without a card view there is nothing to carry across a rebind; draft cards come back from the host.
  eq(comments.capture({ comment_by_region = {}, replica = { editable = { region = {} } } }), nil)
end

T["draft_apply_adopts_the_committed_draft"] = function()
  local review, state, requests = draft_harness()
  assert(review.apply_draft(state, { operation = "summary", text = "Looks good" }))
  eq(requests[1].method, "github.review.document.batch.draft.apply")
  eq(requests[1].params.revision, "rev-1")
  eq(requests[1].params.draft.operation, "summary")
  local committed = { revision = "rev-2", summary = "Looks good", comment = {} }
  requests[1].callback({ outcome = "saved", draft = committed })
  wait_until(function() return not state.draft_running end, "draft write did not settle")
  eq(state.draft.revision, "rev-2")
  assert(review.apply_draft(state, { operation = "summary", text = "Again" }))
  eq(requests[2].params.revision, "rev-2")
end

T["draft_apply_conflict_keeps_composer_text"] = function()
  local review, state, requests, notices = draft_harness()
  local stored = { revision = "rev-stored", summary = "Stored", comment = {} }
  local reported
  assert(review.apply_draft(state, { operation = "upsert", text = "Typed" }, function(_, failure)
    reported = failure or "none"
  end))
  requests[1].callback({ outcome = "conflict", draft = stored })
  wait_until(function() return reported ~= nil end, "conflict callback did not run")
  assert(reported ~= "none", "a conflict must report failure so the composer keeps its text")
  eq(state.draft.revision, "rev-stored")
  assert(notices[#notices]:find("draft changed", 1, true), notices[#notices])
end

T["submit_sends_latest_summary_and_revision_only"] = function()
  local review, state, requests = draft_harness()
  local buf = vim.api.nvim_create_buf(false, true)
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, { "Latest summary" })
  state.replica = { buffer = buf, editable = { native = { anchor = { review_summary = {
    start = { row = 0, column = 0 }, finish = { row = 0, column = 14 } } } } } }
  state.draft = { revision = "rev-7", summary = "", comment = { { comment = 1, anchor = {}, text = "Body" } } }
  state.verdict_provider = function(callback) callback("comment") end
  assert(review.submit_batched(state))
  local submitted = requests[1]
  eq(submitted.method, "github.review.document.batch.submit")
  eq(submitted.params.revision, "rev-7")
  eq(submitted.params.summary, "Latest summary")
  eq(submitted.params.verdict, "comment")
  eq(submitted.params.capture, nil)
  eq(submitted.params.draft_comment, nil)
  submitted.callback({ outcome = "confirmed", draft = { revision = "rev-8", summary = "", comment = {} } })
  wait_until(function() return not state.submission_running end, "review submission did not settle")
  eq(state.draft.revision, "rev-8")
  vim.api.nvim_buf_delete(buf, { force = true })
end

T["submission_does_not_share_the_pr_save_flag"] = function()
  local review, state, requests = draft_harness()
  state.saving = { kind = "save", text = {} }
  state.verdict_provider = function(callback) callback("comment") end
  assert(review.submit_batched(state))
  eq(requests[1].method, "github.review.document.batch.submit")
  requests[1].callback({ outcome = "confirmed", draft = { revision = "rev-2", summary = "", comment = {} } })
  wait_until(function() return not state.submission_running end, "review submission did not settle")
end

T["frozen_draft_exposes_gb_recovery_on_open"] = function()
  local review, state, requests = draft_harness()
  state.mode = "overview"
  assert(review.begin_batched(state))
  eq(requests[1].method, "github.review.document.batch.begin")
  requests[1].callback({ mode = "batched", viewed_file = {}, draft = {
    revision = "rev-frozen", summary = "", comment = {},
    submission = { operation_id = "op-1", phase = "outcome_unknown" },
  } })
  wait_until(function() return not state.batched_running end, "batch begin did not settle")
  eq(state.submission_recovery, "op-1")
  assert(not review.submit_batched(state), "a frozen draft must not offer a second submission")
end

T["review_operation_queue"] = function()
  local review = require("forge.review_document")
  local editable = require("forge.editable")
  local request = {}
  review._set_runner_for_test(function(method, params, callback)
    request[#request + 1] = { method = method, params = vim.deepcopy(params), callback = callback }
  end)
  review.sync_editing = function() end
  review.sync_dirty = function() end
  review.refresh = function() end
  review.read_section = function() end
  local function field(text)
    return { revision = 0, pending = { sequence = 1, text = { text } } }
  end
  local comment_region = "comment-1/body"
  local state = {
    active = true, explicit_repository = true, document = "queue-review", fields = {}, notice = error,
    replica = { buffer = buffer.scratch(), editable = {
      document = "queue-review", sequence = 1, native = { anchor = {} }, suspended = true,
      region = { title = field("Title"), body = field("Description"), summary = field("Summary"),
        [comment_region] = field("Comment") },
    } },
    comment_by_region = { [comment_region] = { comment = 1 } },
    verdict_provider = function(callback) callback("comment") end,
  }
  review.save(state)
  assert(#request == 1 and request[1].method == "github.review.document.save")
  local superseded_comment, superseded_submission, superseded_lifecycle
  review.comment(state, { operation = "save", comment = 1, action = "save" }, function(result, failure)
    assert(not result) superseded_comment = failure
  end)
  -- Submission runs under its own state and never joins the PR publication queue.
  assert(not review.submit_batched(state), "submission without a host draft must not start")
  superseded_submission = true
  review.transition(state, "CLOSED", function(result, failure)
    assert(not result) superseded_lifecycle = failure
  end)
  review.save(state)
  assert(superseded_comment and superseded_submission and superseded_lifecycle)
  assert(state.pending_operation.kind == "save" and #request == 1)
  editable.record(state.replica.editable, comment_region, { "Frozen comment" })
  local callback_ran
  review.comment(state, { operation = "save", comment = 1, action = "save" }, function(result, failure)
    assert(result and not failure, failure)
    review.transition(state, "OPEN")
    assert(#request == 2, "completion callback dispatched a concurrent operation")
    callback_ran = true
  end)
  editable.record(state.replica.editable, comment_region, { "Newer unsaved comment" })
  assert(state.pending_operation.kind == "comment" and #request == 1)
  request[1].callback({ snapshot = { uncertain = false, field = {} }, remote = { outcome = "confirmed" } })
  wait_until(function() return #request == 2 end, "save completion did not dispatch the queued comment")
  eq(request[2].method, "github.review.document.comment")
  assert(request[2].params.capture[1].text == "Frozen comment", "dispatch recaptured later typing")
  local superseded_close
  review.transition(state, "CLOSED", function(result, failure)
    assert(not result) superseded_close = failure
  end)
  request[2].callback({})
  wait_until(function() return #request == 3 end, "comment completion did not dispatch the queued lifecycle transition")
  assert(callback_ran and superseded_close)
  assert(request[3].method == "github.review.document.transition" and request[3].params.desired == "OPEN")
  eq(editable.capture_draft(state.replica.editable, { [comment_region] = true })[1].text, "Newer unsaved comment")
  request[3].callback({ lifecycle = { state = "OPEN" } })
  wait_until(function() return not state.lifecycle_running end, "lifecycle transition did not settle")
  state.submission_recovery = "unknown-review-submission"
  review.transition(state, "CLOSED")
  assert(#request == 3 and state.pending_operation.kind == "lifecycle",
    "unresolved review submission admitted a later publication")
  local recovery_callback_ran
  assert(review.recover_batched_submission(state, { resolution = "not_dispatched" }, function(result, failure)
    assert(result and not failure, failure)
    review.transition(state, "OPEN")
    assert(#request == 4, "recovery callback dispatched before completion settled")
    recovery_callback_ran = true
  end))
  assert(#request == 4 and request[4].method == "github.review.document.batch.recover")
  request[4].callback({ submission = {}, fresh_required = false })
  wait_until(function() return #request == 5 end, "recovery completion did not dispatch the queued lifecycle transition")
  assert(not state.submission_recovery and request[5].method == "github.review.document.transition")
  assert(recovery_callback_ran and request[5].params.desired == "OPEN")
  request[5].callback({ lifecycle = { state = "OPEN" } })
  wait_until(function() return not state.lifecycle_running end, "lifecycle transition after recovery did not settle")
  assert(not state.pending_operation)
  state.submission_recovery = "failed-review-recovery"
  state.notice = function() end
  review.transition(state, "CLOSED")
  local failed_recovery_callback
  assert(review.recover_batched_submission(state, { resolution = "not_dispatched" }, function(result, failure)
    failed_recovery_callback = failure
  end))
  eq(#request, 6)
  request[6].callback({})
  wait_until(function() return failed_recovery_callback ~= nil end, "malformed recovery delivery did not fail its callback")
  eq(failed_recovery_callback, "Missing native review recovery delivery")
  eq(state.submission_recovery, "failed-review-recovery")
  assert(state.pending_operation.kind == "lifecycle" and #request == 6)
  eq(editable.capture_draft(state.replica.editable, { [comment_region] = true })[1].text, "Newer unsaved comment")
  failed_recovery_callback = nil
  assert(review.recover_batched_submission(state, { resolution = "not_dispatched" }, function(result, failure)
    failed_recovery_callback = failure
  end))
  request[7].callback(nil, "Recovery transport failed")
  wait_until(function() return failed_recovery_callback ~= nil end, "recovery transport failure did not reach its callback")
  eq(failed_recovery_callback, "Recovery transport failed")
  assert(state.submission_recovery and state.pending_operation and #request == 7)
  state.submission_recovery = nil
  state.comment_by_region[comment_region].uncertain = true
  review.transition(state, "OPEN")
  assert(#request == 7 and state.pending_operation.params.desired == "OPEN")
  local retained_operation = state.pending_operation
  assert(review.comment(state, { operation = "recover", comment = 1 }))
  assert(#request == 8 and state.pending_operation == retained_operation)
  request[8].callback(nil, "Comment recovery failed")
  wait_until(function() return not state.comment_running end, "failed comment recovery did not settle")
  assert(#request == 8 and state.pending_operation == retained_operation)
  local malformed_recovery_failure
  assert(review.comment(state, { operation = "recover", comment = 1 }, function(result, failure)
    malformed_recovery_failure = failure
  end))
  request[9].callback({})
  wait_until(function() return malformed_recovery_failure ~= nil end, "malformed comment recovery did not fail its callback")
  eq(malformed_recovery_failure, "Missing native comment recovery snapshot")
  assert(#request == 9 and state.pending_operation == retained_operation)
  assert(review.comment(state, { operation = "recover", comment = 1 }))
  request[10].callback({ snapshot = { region = comment_region, comment = 1, uncertain = false } })
  wait_until(function() return #request == 11 end, "comment recovery did not dispatch the retained lifecycle transition")
  assert(request[11].method == "github.review.document.transition" and request[11].params.desired == "OPEN")
  eq(editable.capture_draft(state.replica.editable, { [comment_region] = true })[1].text, "Newer unsaved comment")
  request[11].callback({ lifecycle = { state = "OPEN" } })
  wait_until(function() return not state.lifecycle_running end, "retained lifecycle transition did not settle")
end

local function review_host()
  stub_description_markdown()
  dofile("nvim/lua/forge/tests/support/stub.lua")(require("forge.text.service"), "initialize", function() end)
  local adapter = require("forge.review_document")
  local host = { fallback_review = 0, pending = {}, closed = {}, save_count = 0,
    comment_request = {}, action_request = {}, lifecycle_request = {},
    section_request = {}, materialize_count = 0, errors = {} }
  vim.keymap.set("n", "or", function() host.fallback_review = host.fallback_review + 1 end)
  MiniTest.finally(function() pcall(vim.keymap.del, "n", "or") end)
  local revision, current = 0, "initial"
  local restored_sequence = 100
  local diff_view = { visibility = "all", presentation = "full" }
  local function metadata(text, accepted)
    return { target = { { id = "body-action", range = {
      start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #text } } } },
      decoration = {}, visible_decoration = {}, fold = { { id = "fixture:body", start = { row = 0, column = 0 },
        ["end"] = { block = "body", position = { row = 1, column = 0 } }, closed = true } }, gutter = {},
      editable_region = { { id = "body", revision = accepted, sequence = restored_sequence,
        range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #text } } } } }
  end
  local function snapshot(document)
    return { document = document, revision = revision,
      block = { { id = "body", text = { current }, metadata = metadata(current, revision) } } }
  end
  adapter._set_runner_for_test(function(method, params, callback)
    if method == "github.review.document.open" then
      if not params.target then
        host.discovery_request = params
        if params.number == 9 then host.delayed_discovery = callback
        else callback({ document = "review-discovered" }) end
      elseif params.target.number == 8 then host.delayed_open = callback
      else callback({ document = "review-adapter" }) end
    elseif method == "github.actor.get" then callback({ login = "viewer" })
    elseif method == "github.review.document.header.load" then
      host.header_request = params
      if host.hold_header then host.hold_header = false host.delayed_header = callback else callback({ ready = true }) end
    elseif method == "github.review.document.render" then
      host.materialize_count = host.materialize_count + 1
      if host.hold_materialize then
        host.hold_materialize = false
        host.delayed_materialize = function() callback({ snapshot = snapshot(params.document), patch = vim.NIL }) end
      else callback({ snapshot = snapshot(params.document), patch = vim.NIL }) end
    elseif method == "github.review.document.load" then
      host.section_request[#host.section_request + 1] = params.document
      callback({ diagnostic = {} })
    elseif method == "review.region_edit" then error("typing sent a per-edit request")
    elseif method == "github.review.document.view.set" then callback(vim.NIL)
    elseif method == "github.review.document.thread.get" then
      local previous = revision
      revision = revision + 1
      callback({ thread = { node_id = params.thread_node_id, loaded_comments = 2, total_comments = 2 },
        patch = { document = params.document, base = previous, next = revision,
          base_rows = 1, next_rows = 2, base_blocks = 1, next_blocks = 2, removed_block = {},
          text_edit = { { start_row = 1, removed_rows = 0, text = { "next thread comment" } } },
          metadata_edit = { { block = "thread-continuation", row_count = 1, metadata = {
            target = {}, decoration = {}, visible_decoration = {}, fold = {}, gutter = {}, editable_region = {},
          } } },
          block_edit = { { start_block = 1, removed_blocks = 0, inserted = { "thread-continuation" } } } } })
    elseif method == "github.review.document.input.apply" then
      host.action_request[#host.action_request + 1] = params.input
      if host.hold_action then
        host.hold_action = false
        host.delayed_action = function()
          local effect = vim.deepcopy(params.input)
          effect.id, effect.kind, effect.position = "review-test-focus", "cursor", { row = 0, column = 0 }
          callback({ patch = {}, effect = effect, diagnostic = vim.NIL })
        end
      else
        if params.input.action == "toggle_visibility" then
          diff_view.visibility = diff_view.visibility == "all" and "public" or "all"
        elseif params.input.action == "toggle_presentation" then
          diff_view.presentation = diff_view.presentation == "full" and "semantic" or "full"
        end
        callback({ patch = {}, effect = vim.NIL, diagnostic = vim.NIL, diff_view = vim.deepcopy(diff_view) })
      end
    elseif method == "github.review.document.transition" then
      host.lifecycle_request[#host.lifecycle_request + 1] = params.desired
      callback({ lifecycle = { state = params.desired == "CLOSED" and "CLOSED" or "OPEN", is_draft = params.desired == "DRAFT" },
        recovery = vim.NIL, fresh_required = false })
    elseif method == "github.review.document.lifecycle.reconcile" then
      host.lifecycle_request[#host.lifecycle_request + 1] = "reconcile"
      callback({ lifecycle = { state = "OPEN", is_draft = false }, recovery = vim.NIL, fresh_required = false })
    elseif method == "github.review.document.batch.begin" then
      callback({ mode = "batched", viewed_file = {}, snapshot = {},
        draft = { revision = "rev-1", summary = "", comment = {} } })
    elseif method == "github.review.document.file.viewed.set" then
      callback({ mode = "batched", viewed_file = params.viewed and { params.path } or {}, snapshot = {} })
    elseif method == "github.review.document.batch.submit" then
      callback({ mode = "batched", viewed_file = {}, snapshot = {}, outcome = "outcome_unknown", operation_id = "submission-1",
        draft = { revision = "rev-1", summary = "", comment = {},
          submission = { operation_id = "submission-1", phase = "outcome_unknown" } } })
    elseif method == "github.review.document.batch.recover" then
      eq(params.operation_id, "submission-1")
      callback({ submission = { mode = "batched", viewed_file = {}, snapshot = {}, outcome = "confirmed", operation_id = vim.NIL,
        draft = { revision = "rev-2", summary = "", comment = {} } }, fresh_required = false })
    elseif method == "github.review.document.save" then
      host.save_count = host.save_count + 1
      host.pending[#host.pending + 1] = { capture = vim.deepcopy(params.capture), callback = callback }
    elseif method == "github.review.document.comment" then
      host.comment_request[#host.comment_request + 1] = params.command
      if params.capture and params.capture[1] then current = params.capture[1].text end
      local parent = params.command.parent
      callback({ snapshot = { comment = parent and 2 or 1, parent = parent, region = "body", text = current }, patch = vim.NIL })
    elseif method == "github.review.document.close" then host.closed[#host.closed + 1] = params.document callback({ closed = true })
    else error("unexpected route " .. method) end
  end)
  function host.confirm(index)
    local selected = assert(host.pending[index])
    local captured = assert(selected.capture[1])
    current, revision = captured.text, revision + 1
    selected.callback({ snapshot = { uncertain = false, field = {
      { region = "body", baseline = current, text = current, revision = captured.base + 1 },
    } }, remote = { outcome = "confirmed" } })
  end
  return adapter, host
end

local function overview()
  local adapter, host = review_host()
  host.hold_header = true
  local origin = vim.api.nvim_get_current_buf()
  local state = adapter.open({ directory = vim.fn.getcwd(), target = { number = 7 },
    on_error = function(message) host.errors[#host.errors + 1] = message end })
  wait_until(function() return host.delayed_header ~= nil end, "review open did not request header metadata")
  assert(vim.api.nvim_get_current_buf() == origin and not state.shown and not state.replica,
    "review displayed before required header metadata arrived")
  host.delayed_header({ ready = true })
  wait_until(function() return state.shown end, "native presentation did not open")
  MiniTest.finally(function()
    if state.active then pcall(adapter.close, state) end
  end)
  return adapter, state, host
end

T["overview_browse_works_from_editable_fields"] = function()
  local _, state, host = overview()
  assert(vim.wo.wrap and vim.wo.linebreak and not vim.wo.breakindent and vim.wo.statuscolumn == "",
    "PR header did not retain native wrapping without a margin")
  assert(vim.fn.maparg("S", "n", false, true).buffer ~= 1, "overview exposed batched viewed action")
  eq(vim.fn.maparg("or", "n", false, true).buffer, 1)
  assert(not state.replica.physical and not state.replica.generated)
  for _, mode in ipairs({ "n", "x" }) do
    local browse = keymap.get("b", { mode = mode })
    assert(browse.buffer == 1, "editable PR field lost its browse mapping")
    browse.callback()
    wait_until(function() return not state.action_running end, "browse action did not settle")
    assert(host.action_request[#host.action_request].action == "browse", "browse invoked generic row activation")
  end
end

T["busy_diff_controls_coalesce_each_toggle_independently"] = function()
  local adapter, state, host = overview()
  local visibility_map = keymap.get("ov")
  local presentation_map = keymap.get("ox")
  assert(visibility_map.buffer == 1 and presentation_map.buffer == 1,
    "editable PR fields omitted independent diff controls")
  visibility_map.callback()
  wait_until(function() return not state.action_running end, "visibility toggle did not settle")
  assert(state.diff_view.visibility == "public" and state.diff_view.presentation == "full")
  presentation_map.callback()
  wait_until(function() return not state.action_running end, "presentation toggle did not settle")
  assert(state.diff_view.visibility == "public" and state.diff_view.presentation == "semantic")
  state.action_running = true
  visibility_map.callback()
  visibility_map.callback()
  presentation_map.callback()
  assert(#host.action_request == 2, "busy controls started overlapping requests")
  state.action_running = false
  assert(adapter.drain_diff_controls(state))
  wait_until(function() return not state.action_running end, "coalesced diff controls did not settle")
  assert(#host.action_request == 3 and host.action_request[3].action == "toggle_presentation",
    "busy controls did not coalesce independent toggle parity")
  assert(state.diff_view.visibility == "public" and state.diff_view.presentation == "full")
  state.lifecycle_running = true
  visibility_map.callback()
  visibility_map.callback()
  presentation_map.callback()
  assert(#host.action_request == 3, "diff controls overlapped a native mutation")
  state.lifecycle_running = false
  assert(adapter.drain_diff_controls(state))
  wait_until(function() return not state.action_running end, "diff controls deferred behind a mutation did not settle")
  assert(#host.action_request == 4 and state.diff_view.presentation == "semantic")
end

T["updated_comparison_reloads_sections_but_title_changes_do_not"] = function()
  local adapter, state, host = overview()
  wait_until(function() return #host.section_request == 1 end,
    "native review did not request Rust-owned initial loading")
  local shared_snapshot = { id = "PR_shared", number = 7, title = "Refreshed title" }
  adapter.refresh_snapshot(state, shared_snapshot)
  wait_until(function() return not state.snapshot_refreshing and not state.rendering end, "shared snapshot refresh did not settle")
  assert(vim.deep_equal(host.header_request.initial, shared_snapshot), "status refresh did not supply its shared snapshot")
  assert(#host.section_request == 1, "an unchanged comparison reloaded the PR sections")
  host.hold_header = true
  local updated_snapshot = vim.tbl_extend("force", shared_snapshot, { headRefOid = string.rep("a", 40) })
  adapter.refresh_snapshot(state, updated_snapshot)
  wait_until(function() return not host.hold_header end, "updated comparison did not request the header")
  host.delayed_header({ ready = true, comparison_changed = true })
  wait_until(function()
    return #host.section_request == 2 and not state.initial_section_loading and not state.rendering
  end, "updated comparison did not reload files and commits")
end

T["comment_recovery_only_resolves_on_confirmation"] = function()
  local _, state, host = overview()
  for _, key in ipairs({ "<C-S>", "<Tab>", "gR", "q" }) do
    assert(keymap.get(key).buffer == 1, "native review omitted " .. key .. " action")
  end
  state.comment_by_region = { body = { comment = 1, uncertain = true } }
  keymap.invoke("gR")
  eq(vim.bo.filetype, "ForgeReviewRecovery")
  eq(buffer.line(0, 1), "o  Observe remote state")
  keymap.invoke("q")
  assert(#host.comment_request == 0 and state.comment_by_region.body.uncertain)
  keymap.invoke("gR")
  keymap.invoke("r")
  wait_until(function() return not state.comment_running end, "comment recovery did not settle")
  assert(host.comment_request[1].operation == "recover" and host.comment_request[1].comment == 1)
  eq(host.comment_request[1].resolution.resolution, "not_dispatched")
end

T["escaping_submission_recovery_preserves_the_pending_submission"] = function()
  local _, state = overview()
  state.submission_recovery = "unresolved-submission"
  keymap.invoke("gB")
  eq(buffer.line(0, 1), "l  Link confirmed review ID")
  keymap.invoke("<Esc>")
  eq(state.submission_recovery, "unresolved-submission")
  state.submission_recovery = nil
  assert(vim.fn.maparg("l", "n", false, true).buffer ~= 1, "l must retain cursor movement, not open a lifecycle picker")
end

T["starting_review_from_editable_text_keeps_native_editing"] = function()
  local adapter, state, host = overview()
  assert(state.replica.fold.record["fixture:body"].fold.closed,
    "native review did not retain the stable default fold metadata")
  vim.api.nvim_win_set_cursor(state.window, { 1, 0 })
  adapter.sync_editing(state)
  eq(adapter.editable_region(state), "body")
  keymap.feed("or")
  wait_until(function() return state.mode == "batched" and not state.batched_running end, "or did not start review from editable text")
  eq(host.fallback_review, 0)
  assert(vim.fn.maparg("S", "n", false, true).buffer ~= 1, "viewed action overrides native editing")
  assert(vim.fn.maparg("or", "n", false, true).buffer ~= 1, "batched review retained overview start action")
  local viewed = false
  assert(adapter.set_viewed(state, "src/lib.rs", true, function(delivery, failure)
    assert(not failure and vim.deep_equal(delivery.viewed_file, { "src/lib.rs" }))
    viewed = true
  end))
  wait_until(function() return viewed and state.mode == "batched" end, "viewed state did not settle")
end

T["review_verdict_cancel_returns_focus_then_uncertain_submission_can_recover"] = function()
  local adapter, state = overview()
  keymap.feed("or")
  wait_until(function() return state.mode == "batched" and not state.batched_running end, "or did not start review from editable text")
  local submitted = false
  state.notice = function() end
  local review_window = vim.api.nvim_get_current_win()
  assert(adapter.submit_batched(state), "review verdict popup did not open")
  local verdict_buffer = vim.api.nvim_get_current_buf()
  assert(vim.bo[verdict_buffer].filetype == "ForgeChoicePopup", "review verdict bypassed the shared choice presentation")
  assert(vim.deep_equal(buffer.lines(verdict_buffer), {
    "", "  [c]  Comment (no verdict)", "  [a]  Approve", "  [r]  Request changes", "  [q]  cancel", "",
  }), "review verdict lost the legacy option order or labels")
  keymap.feed("q", "x")
  wait_until(function() return vim.api.nvim_get_current_win() == review_window end, "review verdict cancel lost its origin")
  state.verdict_provider = function(callback) callback("comment") end
  assert(adapter.submit_batched(state, function(delivery, failure)
    assert(not failure and delivery.outcome == "outcome_unknown")
    submitted = true
  end))
  wait_until(function() return submitted and state.submission_recovery == "submission-1" end, "unknown submission did not retain recovery identity")
  local recovered = false
  assert(adapter.recover_batched_submission(state, { resolution = "not_dispatched" }, function(delivery, failure)
    assert(not failure and delivery.submission.outcome == "confirmed")
    recovered = true
  end))
  wait_until(function() return recovered and state.submission_recovery == nil end, "submission recovery did not settle")
end

T["draft_transition_reconciles_with_the_remote_lifecycle"] = function()
  local adapter, state, host = overview()
  local transitioned = false
  assert(adapter.transition(state, "draft", function(delivery, failure)
    assert(not failure and delivery.lifecycle.is_draft)
    transitioned = true
  end))
  wait_until(function() return transitioned end, "native lifecycle transition did not settle")
  assert(host.lifecycle_request[1] == "DRAFT", "lifecycle transition changed the selected target")
  local reconciled = false
  assert(adapter.reconcile_lifecycle(state, function(delivery, failure)
    assert(not failure and delivery.lifecycle.state == "OPEN")
    reconciled = true
  end))
  wait_until(function() return reconciled end, "native lifecycle reconciliation did not settle")
  eq(host.lifecycle_request[2], "reconcile")
end

T["overlapping_review_refreshes_keep_the_newest_request"] = function()
  local adapter, state, host = overview()
  host.hold_materialize = true
  local before_refresh = host.materialize_count
  adapter.refresh(state)
  adapter.refresh(state)
  assert(host.materialize_count == before_refresh + 1, "overlapping refresh was not coalesced")
  host.delayed_materialize()
  wait_until(function() return host.materialize_count == before_refresh + 2 and not state.rendering end,
    "newer section refresh was lost behind an unchanged presentation")
end

local function editable_overview()
  local adapter, state, host = overview()
  local editable = require("forge.editable")
  local function type_text(text)
    vim.bo[state.replica.buffer].modifiable = true
    local previous = buffer.line(state.replica.buffer, 1)
    vim.api.nvim_buf_set_text(state.replica.buffer, 0, 0, 0, #previous, { text })
    editable.capture(state.replica.editable, "body")
  end
  state.fields = { { region = "body", baseline = "initial", text = "initial", revision = 0 } }
  return adapter, state, host, type_text, editable
end

T["queued_review_save_retains_its_capture_when_the_user_types_again"] = function()
  local adapter, state, host, type_text, editable = editable_overview()
  type_text("first")
  assert(#host.pending == 0, "typing sent a per-edit request")
  assert(editable.capture_draft(state.replica.editable)[1].sequence > 100,
    "restored durable capture sequence was not adopted")
  adapter.save(state)
  assert(host.save_count == 1 and #host.pending == 1)
  type_text("queued")
  adapter.save(state)
  assert(host.save_count == 1, "queued save overlapped publication")
  type_text("newer")
  host.confirm(1)
  wait_until(function() return host.save_count == 2 end, "save completion did not dispatch the queued save")
  assert(host.pending[2].capture[1].text == "queued", "queued save recaptured later typing")
  host.confirm(2)
  wait_until(function() return not state.saving end, "queued save did not settle")
  eq(buffer.line(state.replica.buffer, 1), "newer")
  assert(vim.bo[state.replica.buffer].modified, "queued completion cleared newer typing")
  adapter.save(state)
  host.confirm(3)
  wait_until(function() return not state.saving and not state.rendering end, "explicit save did not settle")
  assert(not vim.bo[state.replica.buffer].modified)
end

T["saving_a_comment_uses_the_latest_body_without_dispatching_activation"] = function()
  local adapter, state, host, type_text = editable_overview()
  type_text("comment capture")
  vim.api.nvim_win_set_cursor(state.window, { 1, 0 })
  assert(not adapter.add_comment(state), "absent local comment view created a host draft")
  local comment_delivered = false
  state.comment_by_region = { body = { comment = 1, region = "body" } }
  assert(adapter.comment(state, { operation = "save", comment = 1, action = "save" },
    function(delivery, failure)
      assert(not failure and delivery.snapshot.text == "comment capture")
      comment_delivered = true
    end))
  wait_until(function() return comment_delivered end, "comment save did not deliver")
  assert(#host.action_request == 0, "comment save dispatched generic activation")
  eq(host.comment_request[1].action, "save")
end

T["a_delayed_native_focus_effect_cannot_move_a_newer_cursor"] = function()
  local adapter, state, host = overview()
  host.hold_action = true
  assert(adapter.activate(state), vim.inspect({ active = state.active, view_ready = state.view_ready,
    running = state.action_running, pending = state.activation_pending, cursor = vim.api.nvim_win_get_cursor(state.window),
    errors = host.errors }))
  assert(host.delayed_action)
  vim.api.nvim_win_set_cursor(state.window, { 1, 2 })
  host.delayed_action()
  wait_until(function() return not state.action_running end, "late native focus action did not settle")
  assert(vim.api.nvim_win_get_cursor(state.window)[2] == 2, "late native focus moved a newer user cursor")
end

T["closing_hides_a_local_draft_until_the_buffer_is_deleted"] = function()
  local adapter, state, host, type_text, editable = editable_overview()
  type_text("close with accepted text")
  assert(#host.pending == 0, "typing sent a request before close")
  adapter.close(state)
  assert(state.active and state.hidden and #host.closed == 0, "close discarded a local draft")
  eq(editable.capture_draft(state.replica.editable)[1].text, "close with accepted text")
  vim.api.nvim_buf_delete(state.replica.buffer, { force = true })
  wait_until(function() return not state.active end, "deleting the hidden review buffer did not close the document")
  eq(host.closed[1], "review-adapter")
  assert(#host.errors == 0, table.concat(host.errors, "\n"))
end

T["late_open_and_discovery_release_their_remote_documents"] = function()
  local adapter, host = review_host()
  local closing = adapter.open({ directory = vim.fn.getcwd(), target = { number = 8 }, on_error = error })
  assert(vim.api.nvim_get_current_buf() == closing.origin and not closing.shown,
    "review displayed before the remote response")
  adapter.close(closing)
  host.delayed_open({ document = "late-review" })
  wait_until(function() return host.closed[1] == "late-review" end, "late native open leaked its document")
  local repository = { hostname = "github.example", owner = "owner", name = "repo" }
  local current = true
  local late = adapter.open({ directory = vim.fn.getcwd(), repository = repository, number = 9,
    is_current = function() return current end, on_error = error })
  current = false
  host.delayed_discovery({ document = "late-discovered" })
  wait_until(function() return host.closed[2] == "late-discovered" end, "superseded native discovery leaked its document")
  assert(not late.active and not late.shown)
end

T["cached_review_retains_loaded_thread_and_survives_failed_revalidation"] = function()
  local adapter, host = review_host()
  local repository = { hostname = "github.example", owner = "owner", name = "repo" }
  local cache = require("github.repo_cache")
  local previous_hostname = cache.hostname
  local discovered = adapter.open({ directory = vim.fn.getcwd(), repository = repository, number = 7, on_error = error })
  repository.hostname = "changed.example"
  cache.hostname = function() return "unrelated.example" end
  wait_until(function() return discovered.shown end, "captured host was replaced by ambient hostname")
  eq(host.discovery_request.repository.hostname, "github.example")
  local before_thread = host.materialize_count
  local thread_loaded = false
  adapter.read_thread(discovered, "THREAD_1", "next", function(delivery, failure)
    assert(not failure and delivery.thread.loaded_comments == 2)
    thread_loaded = true
  end)
  wait_until(function() return thread_loaded end, "thread continuation did not load")
  assert(host.materialize_count == before_thread, "thread continuation re-materialized the entire document")
  eq(buffer.line(discovered.replica.buffer, 2), "next thread comment")
  vim.api.nvim_win_set_cursor(discovered.window, { 2, 0 })
  local browse_count = #host.action_request
  keymap.invoke("b")
  wait_until(function() return #host.action_request == browse_count + 1 end, "browse on plain text did not dispatch")
  assert(host.action_request[#host.action_request].action == "browse" and not host.action_request[#host.action_request].target,
    "browse on plain text required an interactive row target")
  cache.hostname = previous_hostname
  adapter.close(discovered)
  assert(discovered.hidden and discovered.active and not host.closed[1], "close discarded cached PR state")
  eq(vim.api.nvim_get_current_buf(), discovered.origin)
  local cached_view_id = discovered.closed_view.id
  local cached_buffer = discovered.replica.buffer
  local old_request = host.discovery_request
  host.hold_header = true
  local reopened = adapter.open({ directory = vim.fn.getcwd(),
    repository = { hostname = "github.example", owner = "owner", name = "repo" }, number = 7, on_error = error })
  assert(reopened == discovered and vim.api.nvim_get_current_buf() == cached_buffer,
    "cached PR did not reopen synchronously")
  assert(host.discovery_request == old_request, "cached PR repeated document discovery")
  assert(reopened.view.id == cached_view_id, "cache reopen leaked a native view")
  assert(buffer.line(cached_buffer, 2) == "next thread comment",
    "cached PR lost loaded sections")
  wait_until(function() return reopened.revalidating end, "cached PR reopen did not start revalidation")
  host.delayed_header({ ready = true })
  wait_until(function() return not reopened.revalidating end, "cached PR revalidation did not settle")
  adapter.close(reopened)
  local refresh_failure
  host.hold_header = true
  local stale = adapter.open({ directory = vim.fn.getcwd(),
    repository = { hostname = "github.example", owner = "owner", name = "repo" }, number = 7,
    on_error = function(message) refresh_failure = message end })
  assert(stale == reopened and vim.api.nvim_get_current_buf() == cached_buffer)
  wait_until(function() return not host.hold_header end, "stale reopen did not request header metadata")
  host.delayed_header(nil, "refresh unavailable")
  wait_until(function() return not stale.revalidating end, "failed revalidation did not settle")
  assert(refresh_failure == "refresh unavailable" and stale.active,
    "refresh failure discarded cached PR or omitted notification")
  adapter.close(stale)
  vim.api.nvim_buf_delete(cached_buffer, { force = true })
  wait_until(function() return host.closed[1] == "review-discovered" end, "deleting the cached buffer did not close the discovered document")
end

local function editing_review()
  stub_description_markdown()
  local adapter = require("forge.review_document")
  dofile("nvim/lua/forge/tests/support/stub.lua")(require("forge.text.service"), "initialize", function() end)
  dofile("nvim/lua/forge/tests/support/mock_client.lua").respond({
    ["markdown.preview"] = function(spec, reply)
      local params = spec.params
      reply({ generation = params.generation,
        block = { id = params.id, text = vim.split(params.source, "\n", { plain = true }), metadata = {} } })
    end,
  })
  local cache = require("github.repo_cache")
  local index = require("github.issue_index")
  local edit = { warmed_users = 0, warmed_issues = 0, saves = 0, actions = 0 }
  cache.ensure_metadata = function(_, repo) assert(repo == "owner/repo") edit.warmed_users = edit.warmed_users + 1 end
  index.ensure_repo = function(_, repo) assert(repo == "owner/repo") edit.warmed_issues = edit.warmed_issues + 1 end
  cache.contributors = function(repo) assert(repo == "owner/repo") return { { login = "alice", name = "Alice" }, { login = "viewer" } } end
  index.search = function(repo, query)
    assert(repo == "owner/repo" and query == "issue")
    return { { number = 42, title = "Issue search", repo = repo, state = "OPEN" } }
  end
  local field = {
    { region = "title", text = "PR title", baseline = "PR title", revision = 0, sequence = 0 },
    { region = "reviewers", text = "@alice", baseline = "@alice", revision = 0, sequence = 0 },
    { region = "body", text = "Description text", baseline = "Description text", revision = 0, sequence = 0 },
  }
  local revision = 0
  local function block(identity, text, metadata)
    return { id = identity, text = vim.split(text, "\n", { plain = true }), metadata = vim.tbl_extend("force", {
      target = {}, decoration = {}, visible_decoration = {}, fold = {}, gutter = {}, editable_region = {},
    }, metadata or {}) }
  end
  local function field_block(value)
    local rows = vim.split(value.text, "\n", { plain = true })
    local label = ({ title = "Title:  ", reviewers = "Review: " })[value.region]
    return block("region:" .. value.region, value.text, { gutter = label and {
      { position = { row = 0, column = 0 }, chunk = { { text = label, capture = "ForgeStatusLabel" } }, priority = 110 },
    } or {}, editable_region = { {
      id = value.region, revision = value.revision, sequence = value.sequence,
      range = { start = { row = 0, column = 0 }, ["end"] = { row = #rows - 1, column = #rows[#rows] } },
    } } })
  end
  local function snapshot()
    return { document = "editing", revision = revision, block = {
      field_block(field[1]), block("repo", "Repo:   owner/repo"), field_block(field[2]),
      block("label:body", "Description:"), field_block(field[3]), block("checks", "Checks:"),
    } }
  end
  adapter._set_runner_for_test(function(method, params, callback)
    if method == "github.review.document.open" then callback({ document = "editing", field = vim.deepcopy(field) })
    elseif method == "github.actor.get" then callback({ login = "viewer" })
    elseif method == "github.review.document.reconcile" then edit.reconcile = callback
    elseif method == "github.review.document.header.load" then callback({ ready = true })
    elseif method == "github.review.document.render" then callback({ snapshot = snapshot(), field = vim.deepcopy(field) })
    elseif method == "github.review.document.view.set" or method == "github.review.document.close" then callback({})
    elseif method == "github.review.document.load" then callback({ diagnostic = {} })
    elseif method == "github.review.document.input.apply" then edit.actions = edit.actions + 1 error("editable text dispatched an action")
    elseif method == "review.region_edit" then error("typing sent a per-edit request")
    elseif method == "github.review.document.save" then
      edit.saves = edit.saves + 1
      assert(#(params.capture or {}) > 0, "explicit save omitted its field capture")
      local before_capture = vim.deepcopy(field)
      for _, captured in ipairs(params.capture or {}) do
        local selected
        for _, value in ipairs(field) do if value.region == captured.region then selected = value end end
        assert(selected and captured.base == selected.revision)
        selected.text, selected.sequence, selected.revision = captured.text, captured.sequence, captured.base + 1
      end
      local captured = vim.deepcopy(field)
      edit.saved = function(failure, outcome)
        if failure or outcome == "missing" then
          field = before_capture
          if failure then callback(nil, failure) else callback({}) end
          return
        end
        outcome = outcome or "confirmed"
        if outcome == "confirmed" then
          for position, value in ipairs(field) do value.baseline = captured[position].text end
        end
        callback({ snapshot = { field = vim.deepcopy(field), uncertain = outcome == "outcome_unknown" },
          remote = { outcome = outcome } })
      end
    else error(method) end
  end)
  local errors = {}
  local state = adapter.open({ directory = vim.fn.getcwd(), number = 7,
    repository = { hostname = cache.hostname(), owner = "owner", name = "repo" },
    on_error = function(message) errors[#errors + 1] = message end })
  wait_until(function() return state.shown and state.view_ready end, "editing review did not open its view")
  assert(edit.warmed_users == 1 and edit.warmed_issues == 1 and cache.user_completion_enabled(state.replica.buffer))
  local function cursor(row, column)
    vim.api.nvim_win_set_cursor(0, { row, column or 0 })
    vim.api.nvim_exec_autocmds("CursorMoved", { buffer = state.replica.buffer })
  end
  local function keys(value)
    keymap.feed(value)
    vim.api.nvim_exec_autocmds("TextChanged", { buffer = state.replica.buffer })
  end
  local function marker_rows()
    local result = {}
    for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(state.replica.buffer,
      vim.api.nvim_get_namespaces().ForgeReviewDirty, 0, -1, { details = true })) do
      local line = buffer.line(state.replica.buffer, mark[2] + 1)
      if line == "Description:" then
        assert(mark[3] == #"Description" and mark[4].virt_text_pos == "inline")
        assert(mark[4].virt_text[1][1] == "*", "description marker must render before its colon")
      else
        eq(mark[4].virt_text[1][1], " *")
      end
      result[#result + 1] = mark[2] + 1
    end
    for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(state.replica.buffer,
      state.replica.namespace, 0, -1, { details = true })) do
      if mark[4].virt_text and mark[4].virt_text[1][1]:find("*: ", 1, true) then
        assert(mark[4].virt_text_pos == "inline" and mark[3] == 0)
        result[#result + 1] = mark[2] + 1
      end
    end
    table.sort(result)
    return result
  end
  local function completion(row, text, source)
    cursor(row)
    keys("$a " .. text .. " <Esc>")
    local line = vim.api.nvim_get_current_line()
    vim.api.nvim_win_set_cursor(0, { row, #line - 1 })
    assert(source:enabled(), "completion source disabled in editable field")
    local result
    source:get_completions({}, function(value) result = value end)
    wait_until(function() return result ~= nil end, "completion source did not answer")
    return result.items
  end
  edit.completion, edit.state, edit.adapter = completion, state, adapter
  edit.fields = function() return vim.deepcopy(field) end
  edit.cursor, edit.keys, edit.markers, edit.errors = cursor, keys, marker_rows, errors
  MiniTest.finally(function()
    pcall(adapter.close, state)
    pcall(vim.api.nvim_buf_delete, state.replica.buffer, { force = true })
  end)
  return edit
end

T["active_field_marker_disappears_without_dirtying_unchanged_text"] = function()
  local edit = editing_review()
  local cursor, keys, state, marker_rows = edit.cursor, edit.keys, edit.state, edit.markers
  assert(vim.wo.virtualedit == "", "review enabled cursor movement past field text")
  assert(vim.fn.maparg("i", "n", false, true).buffer ~= 1, "review overrides normal-mode i")
  for _, entry in ipairs({ { row = 1, label = "Title" }, { row = 3, label = "Review" } }) do
    cursor(entry.row)
    keys("<End>")
    local column = #vim.api.nvim_get_current_line() - 1
    eq(vim.api.nvim_win_get_cursor(0)[2], column)
    assert(vim.fn.getcurpos()[4] == 0, "End moved into virtual whitespace")
    local entered, insert_failure = false, nil
    vim.api.nvim_create_autocmd("InsertEnter", { buffer = state.replica.buffer, once = true, callback = function()
      entered = true
      local success, failure = pcall(function()
        eq(vim.api.nvim_win_get_cursor(0)[2], column)
        assert(vim.deep_equal(marker_rows(), { entry.row }), "editing marker missing")
        local marks = vim.api.nvim_buf_get_extmarks(state.replica.buffer, state.replica.namespace,
          { entry.row - 1, 0 }, { entry.row - 1, -1 }, { details = true })
        local heading
        for _, mark in ipairs(marks) do
          if mark[4].virt_text then
            for _, chunk in ipairs(mark[4].virt_text) do
              if chunk[1] == entry.label .. "*: " then heading = chunk[1] end
            end
          end
        end
        assert(heading, "editable heading did not show its active marker")
        assert(not vim.bo.modified, "entering insert mode dirtied the value")
      end)
      if not success then insert_failure = failure end
    end })
    keys("i<Esc>")
    assert(not insert_failure, insert_failure)
    assert(entered and #marker_rows() == 0, "unchanged field retained editing marker")
  end
end

T["backspace_cannot_join_a_field_to_read_only_metadata"] = function()
  local edit = editing_review()
  local cursor, keys, state, marker_rows, errors = edit.cursor, edit.keys, edit.state, edit.markers, edit.errors
  cursor(1)
  assert(vim.bo.modifiable)
  vim.opt.backspace = { "indent", "eol", "start" }
  for _, row in ipairs({ 3, 5 }) do
    cursor(row)
    local before = buffer.lines(state.replica.buffer)
    keys("i<BS><Esc>")
    wait_until(function() return not state.replica.editable.native.rejecting end, "rejected backspace did not settle")
    assert(not state.replica.editable.fault, state.replica.editable.fault)
    assert(vim.deep_equal(buffer.lines(state.replica.buffer), before),
      "backspace moved a heading into the preceding row")
    assert(vim.api.nvim_win_get_cursor(0)[1] == row, "rejected backspace left the cursor on protected metadata")
    assert(#marker_rows() == 0 and not vim.bo.modified, "rejected edit left an unchanged field dirty")
    assert(table.remove(errors) == "edit crosses a read-only boundary", vim.inspect(errors))
  end
end

T["rejected_save_restores_markers_for_every_submitted_field"] = function()
  local edit = editing_review()
  local cursor, keys, state, adapter, marker_rows, errors = edit.cursor, edit.keys, edit.state, edit.adapter, edit.markers, edit.errors
  cursor(1)
  keys("A changed<CR><Esc>")
  assert(vim.api.nvim_get_current_line() == "PR title changed", "title accepted a newline or remained locked")
  cursor(3)
  keys("A @bob<CR><Esc>")
  assert(vim.api.nvim_get_current_line() == "@alice @bob", "reviewer editing failed")
  cursor(5)
  for _, key in ipairs({ "C", "J", "R", "<CR>" }) do
    assert(vim.fn.maparg(key, "n", false, true).buffer ~= 1, "native editing was overridden: " .. key)
  end
  keys("ASecond line<Esc>")
  assert(not state.replica.editable.fault, state.replica.editable.fault)
  assert(vim.api.nvim_get_current_line() == "Second line", "A did not open a new description line")
  assert(vim.deep_equal(marker_rows(), { 1, 3, 4 }), vim.inspect(marker_rows()))
  assert(vim.bo.modified)
  assert(require("forge.editable").suspend_generated_text(state.replica.editable), "local typing lost its pending capture")
  cursor(2)
  assert(not vim.bo.modifiable, "read-only metadata was unlocked")
  cursor(6)
  keys("<C-S>")
  assert(not vim.bo.modified and #marker_rows() == 0, "save waited for GitHub before clearing markers")
  wait_until(function() return edit.saves == 1 end, "explicit save was not dispatched")
  assert(state.saving and not state.pending_operation, "in-flight save was not retained locally")
  adapter.refresh(state)
  assert(state.refresh_pending and not state.rendering, "refresh raced a pending save")
  edit.saved("injected save rejection")
  wait_until(function() return not state.saving and not state.rendering end, "rejected save did not settle")
  assert(vim.bo.modified and #marker_rows() == 3, "rejection cleared unsaved state")
  eq(errors, { "injected save rejection" })
end

T["save_completion_keeps_newer_typing_until_insert_mode_save"] = function()
  local edit = editing_review()
  local cursor, keys, state, marker_rows, errors = edit.cursor, edit.keys, edit.state, edit.markers, edit.errors
  cursor(1)
  keys("A changed<Esc>")
  keys("<C-S>")
  assert(not vim.bo.modified and #marker_rows() == 0)
  wait_until(function() return edit.saves == 1 end, "save was not dispatched")
  cursor(1)
  keys("A newer<Esc>")
  assert(vim.bo.modified and vim.deep_equal(marker_rows(), { 1 }), "new typing stayed optimistically clean")
  edit.saved()
  wait_until(function() return not state.saving and not state.rendering end, "save did not settle")
  assert(vim.bo.modified and vim.deep_equal(marker_rows(), { 1 }), vim.inspect({
    message = "save cleared text typed after submission", modified = vim.bo.modified,
    marker = marker_rows(), text = buffer.lines(state.replica.buffer), field = state.fields, errors = errors,
  }))
  keys("A<C-S><Esc>")
  wait_until(function() return edit.saves == 2 end, "insert-mode save was not dispatched")
  edit.saved()
  wait_until(function() return not vim.bo.modified and #marker_rows() == 0 end, "insert-mode save did not clear markers")
end

T["write_clears_submitted_markers_before_the_host_answers"] = function()
  local edit = editing_review()
  local cursor, keys, state, marker_rows = edit.cursor, edit.keys, edit.state, edit.markers
  cursor(1)
  keys("A write<Esc>")
  vim.cmd("write")
  assert(not vim.bo.modified and #marker_rows() == 0, ":w waited for its response")
  wait_until(function() return edit.saves == 1 end, ":write save was not dispatched")
  edit.saved()
  wait_until(function() return not vim.bo.modified and #marker_rows() == 0 end, ":write save did not clear markers")
  wait_until(function() return not state.saving and not state.reconciling end, ":write save did not settle")
end

T["queued_saves_coalesce_and_keep_newer_unsaved_typing"] = function()
  local edit = editing_review()
  local cursor, keys, state, adapter, marker_rows = edit.cursor, edit.keys, edit.state, edit.adapter, edit.markers
  cursor(1)
  keys("A delayed<Esc>")
  adapter.save(state)
  assert(not vim.bo.modified and #marker_rows() == 0, "explicit capture did not clear its submitted markers")
  assert(state.saving and not state.pending_operation)
  wait_until(function() return edit.saves == 1 end, "delayed save was not dispatched")
  adapter.save(state)
  assert(edit.saves == 1 and not state.pending_operation, "unchanged save duplicated an in-flight request")
  keys("A queued<Esc>")
  adapter.save(state)
  assert(state.pending_operation and edit.saves == 1 and not vim.bo.modified and #marker_rows() == 0)
  keys("A latest<Esc>")
  adapter.save(state)
  assert(state.pending_operation and edit.saves == 1 and not vim.bo.modified)
  edit.saved()
  wait_until(function() return edit.saves == 2 end, "queued save was dropped")
  assert(not vim.bo.modified and #marker_rows() == 0, "older completion restored queued markers")
  keys("A unsaved<Esc>")
  edit.saved()
  wait_until(function() return not state.saving and not state.reconciling end, "queued save did not settle")
  assert(vim.bo.modified and vim.deep_equal(marker_rows(), { 1 }), "queued completion cleared newer typing")
end

T["queued_capture_survives_rejection_and_uncertain_outcome_recovery"] = function()
  local edit = editing_review()
  local cursor, keys, state, adapter, marker_rows, errors = edit.cursor, edit.keys, edit.state, edit.adapter, edit.markers, edit.errors
  cursor(1)
  keys("A changed<Esc>")
  for _, outcome in ipairs({ "rejected", "outcome_unknown", "missing" }) do
    adapter.save(state)
    assert(not vim.bo.modified and #marker_rows() == 0)
    wait_until(function() return state.saving ~= nil end, "retry save was not dispatched")
    keys("A retry<Esc>")
    adapter.save(state)
    assert(state.pending_operation and not vim.bo.modified)
    local before = edit.saves
    edit.saved(nil, outcome)
    if outcome == "outcome_unknown" then
      wait_until(function() return edit.reconcile ~= nil end, "uncertain save did not start reconciliation")
      assert(state.save_recovering and vim.bo.modifiable, "recovery disabled native editing")
      edit.reconcile(nil, "injected observation failure")
      wait_until(function() return not state.save_recovering end, "failed reconciliation did not settle")
      assert(state.save_uncertain and vim.bo.modifiable, "failed recovery disabled editing")
      edit.reconcile = nil
      keys("A pending recovery<Esc>")
      local recovery_capture = vim.api.nvim_get_current_line()
      adapter.save(state)
      assert(state.pending_operation.text.title == recovery_capture, "save during recovery lost its explicit capture")
      wait_until(function() return edit.reconcile ~= nil end, "explicit save did not retry field recovery")
      edit.reconcile({ field = edit.fields(), uncertain = false })
      wait_until(function() return not state.save_recovering end, "retried reconciliation did not settle")
    end
    wait_until(function() return edit.saves == before + 1 end, "explicit queued capture was discarded")
    assert(state.saving and not state.pending_operation)
    keys("A retained<Esc>")
    edit.saved()
    wait_until(function() return not state.saving and not state.reconciling end, "retried save did not settle")
    assert(vim.bo.modified and vim.deep_equal(marker_rows(), { 1 }), "failure lost unsaved state")
  end
  eq(errors, { "Review save was rejected", "injected observation failure. Press gR to retry recovery. Your edits are retained.",
    "Missing native review save result" })
end

T["rollback_reconciliation_preserves_local_text"] = function()
  local edit = editing_review()
  local cursor, keys, state, adapter, marker_rows = edit.cursor, edit.keys, edit.state, edit.adapter, edit.markers
  cursor(1)
  keys("A rollback<Esc>")
  local retained_recovery_text = vim.api.nvim_get_current_line()
  adapter.save(state)
  wait_until(function() return state.saving ~= nil end, "rollback save was not dispatched")
  edit.reconcile = nil
  edit.saved(nil, "outcome_unknown")
  wait_until(function() return edit.reconcile ~= nil end, "rollback save did not start reconciliation")
  edit.reconcile({ field = edit.fields(), uncertain = false })
  wait_until(function() return not state.save_recovering end, "rollback reconciliation did not settle")
  assert(vim.api.nvim_get_current_line() == retained_recovery_text, "save recovery replaced locally owned text")
  assert(vim.bo.modified and vim.deep_equal(marker_rows(), { 1 }))
end

T["save_preserves_blank_lines_in_the_description"] = function()
  local edit = editing_review()
  local cursor, keys, state, adapter, marker_rows = edit.cursor, edit.keys, edit.state, edit.adapter, edit.markers
  cursor(5)
  keys("ASecond line<Esc>")
  cursor(6)
  keys("$a<CR><CR><Esc>")
  local description_anchor = state.replica.editable.native.anchor.body
  local description = table.concat(vim.api.nvim_buf_get_text(state.replica.buffer,
    description_anchor.start.row, description_anchor.start.column,
    description_anchor.finish.row, description_anchor.finish.column, {}), "\n")
  assert(description:sub(-2) == "\n\n", "fixture omitted trailing empty description rows")
  local before_save_text = buffer.lines(state.replica.buffer)
  adapter.save(state)
  assert(not vim.bo.modified and #marker_rows() == 0, "explicit capture delayed submitted markers")
  assert(vim.deep_equal(buffer.lines(state.replica.buffer), before_save_text),
    "save transformed locally owned buffer text")
  local anchor = state.replica.editable.native.anchor.body
  assert(table.concat(vim.api.nvim_buf_get_text(state.replica.buffer, anchor.start.row, anchor.start.column,
    anchor.finish.row, anchor.finish.column, {}), "\n") == description, "save changed trailing description rows")
  wait_until(function() return state.saving ~= nil end, "trailing-row save was not dispatched")
  assert(edit.fields()[3].text == description and description:find("\nSecond line", 1, true), "save changed internal paragraphs")
  edit.saved()
  wait_until(function() return not state.saving and not state.reconciling end, "trailing-row save did not settle")
end

T["reviewer_completion_excludes_self_only_from_the_reviewer_field"] = function()
  local edit = editing_review()
  local cursor, keys, state, adapter, errors, completion = edit.cursor, edit.keys, edit.state, edit.adapter, edit.errors, edit.completion
  local users = require("forge.views.pr.reviewer_source").new()
  eq(completion(1, "@al", users)[1].textEdit.newText, "@alice")
  assert(#completion(1, "@vi", users) == 2, "self mention was hidden outside reviewer input")
  assert(#completion(3, "@al", users) == 1, "self reviewer remained selectable")
  cursor(3)
  keys("A @ViEwEr<Esc>")
  local before_self = edit.saves
  adapter.save(state)
  assert(edit.saves == before_self and not state.pending_operation and vim.bo.modified, "self reviewer was submitted")
  eq(errors, { "You cannot request a review from yourself (@viewer)" })
end

T["accepted_mentions_and_issues_delete_as_one_unit_but_manual_text_does_not"] = function()
  local edit = editing_review()
  local cursor, keys, state, completion = edit.cursor, edit.keys, edit.state, edit.completion
  local users = require("forge.views.pr.reviewer_source").new()
  eq(completion(5, "@al", users)[1].textEdit.newText, "@alice")
  local issues = require("github.issue_source").new()
  eq(completion(5, "#issue", issues)[1].textEdit.newText, "#42")
  vim.opt.backspace = { "indent", "eol", "start" }
  local function accept(source, query, expected)
    local item = completion(5, query, source)[1]
    local range = item.textEdit.range
    local prefix = vim.api.nvim_get_current_line():sub(1, range.start.character)
    local buffer_id = state.replica.buffer
    local accepted = false
    source:execute({ bufnr = buffer_id }, item, function() accepted = true end, function()
      vim.api.nvim_buf_set_text(buffer_id, range.start.line, range.start.character,
        range["end"].line, range["end"].character, { item.textEdit.newText })
    end)
    eq(accepted, true)
    eq(vim.api.nvim_get_current_line(), prefix .. expected .. " ")
    return prefix
  end
  for _, mode in ipairs({ "overview", "batched" }) do
    state.mode = mode
    state.bind_commands()
    local prefix = accept(issues, "#issue", "#42")
    cursor(5, #prefix + 3)
    keys("i<BS><Esc>")
    eq(vim.api.nvim_get_current_line(), prefix .. " ")
    keys("u")
    eq(vim.api.nvim_get_current_line(), prefix .. "#42 ")

    prefix = accept(users, "@al", "@alice")
    cursor(5, #prefix + 5)
    keys("q")
    eq(vim.api.nvim_get_current_line(), prefix .. " ")
  end
  local body_before_typing = vim.api.nvim_get_current_line()
  keys("$a#123<BS><Esc>")
  eq(vim.api.nvim_get_current_line(), body_before_typing .. "#12")
  assert(edit.warmed_users == 1 and edit.warmed_issues == 1, "completion performed another remote refresh")
  eq(edit.actions, 0)
  assert(require("forge.editable").suspend_generated_text(state.replica.editable), "unsaved completion text lost its local capture")
end

T["browse_distinguishes_issues_from_the_current_pull_request"] = function()
  local edit = editing_review()
  local cursor, keys, state = edit.cursor, edit.keys, edit.state
  local cache = require("github.repo_cache")
  local original_open, opened = vim.ui.open, {}
  vim.ui.open = function(url) opened[#opened + 1] = url end
  local bounds = state.replica.editable.native.anchor.body
  cursor(bounds.start.row + 1)
  vim.api.nvim_buf_set_text(state.replica.buffer, bounds.start.row, bounds.start.column,
    bounds.finish.row, bounds.finish.column, { "See #2 and #7" })
  cursor(bounds.start.row + 1, 5)
  keys("b")
  cursor(bounds.start.row + 1, 11)
  keys("b")
  vim.ui.open = original_open
  eq(opened, {
    ("https://%s/owner/repo/issues/2"):format(cache.hostname()),
    ("https://%s/owner/repo/pull/7"):format(cache.hostname()),
  })
  eq(edit.actions, 0)
  keys("q")
  eq(vim.api.nvim_get_current_buf() == state.replica.buffer, false)
end

--- Overview attaches rendered Markdown to the PR description's `body` region,
--- a render without a description releases it, and closing the document
--- releases it.
T["PR description renders Markdown only in Overview"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local markdown = require("forge.description_markdown")
  local attached, detached = {}, {}
  stub(markdown, "attach", function(options)
    local handle = { options = options, active = true }
    attached[#attached + 1] = handle
    return handle
  end)
  stub(markdown, "detach", function(handle)
    if handle and handle.active then handle.active = false detached[#detached + 1] = handle end
  end)
  stub(markdown, "refresh", function() end)
  stub(require("forge.text.service"), "initialize", function() end)
  dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  local cache = require("github.repo_cache")
  local index = require("github.issue_index")
  stub(cache, "ensure_metadata", function() end)
  stub(index, "ensure_repo", function() end)
  local adapter = require("forge.review_document")
  local overview, revision = true, 0
  local function block(identity, text, metadata)
    return { id = identity, text = vim.split(text, "\n", { plain = true }), metadata = vim.tbl_extend("force", {
      target = {}, decoration = {}, visible_decoration = {}, fold = {}, gutter = {}, editable_region = {},
    }, metadata or {}) }
  end
  local function fields()
    return overview and { { region = "body", text = "## Heading", baseline = "## Heading", revision = 0, sequence = 0 } } or {}
  end
  local function snapshot()
    local blocks = { block("repo", "Repo:   owner/repo") }
    if overview then
      blocks[#blocks + 1] = block("label:body", "Description:")
      blocks[#blocks + 1] = block("region:body", "## Heading", { editable_region = { {
        id = "body", revision = 0, sequence = 0,
        range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #"## Heading" } },
      } } })
    else
      blocks[#blocks + 1] = block("summary", "Review summary")
    end
    return { document = "markdown", revision = revision, block = blocks }
  end
  adapter._set_runner_for_test(function(method, _, callback)
    if method == "github.review.document.open" then callback({ document = "markdown", field = fields() })
    elseif method == "github.actor.get" then callback({ login = "viewer" })
    elseif method == "github.review.document.header.load" then callback({ ready = true })
    elseif method == "github.review.document.render" then callback({ snapshot = snapshot(), field = fields() })
    elseif method == "github.review.document.load" then callback({ diagnostic = {} })
    elseif method ~= "github.review.document.reconcile" then callback({}) end
  end)
  MiniTest.finally(function() adapter._set_runner_for_test(nil) end)
  local state = adapter.open({ directory = vim.fn.getcwd(), number = 7,
    repository = { hostname = cache.hostname(), owner = "owner", name = "repo" }, on_error = error })
  wait_until(function() return state.shown and #attached == 1 end, "Overview did not attach the description renderer")
  local options = attached[1].options
  eq({ options.buffer, options.region, options.reveal_cursor, options.editable },
    { state.replica.buffer, "body", true, state.replica.editable })

  -- Each following render replaces the whole presentation, as a mode switch does.
  overview, revision = false, revision + 1
  state.snapshot_required = true
  adapter.refresh(state)
  wait_until(function() return detached[1] == attached[1] end, "a render without a description kept the renderer")
  eq(#attached, 1)

  overview, revision = true, revision + 1
  state.snapshot_required = true
  adapter.refresh(state)
  wait_until(function() return #attached == 2 end, "the description renderer did not return with Overview")
  -- Closing a cached document only hides it; unloading its buffer disposes it.
  vim.api.nvim_buf_delete(state.replica.buffer, { force = true })
  wait_until(function() return detached[2] == attached[2] end, "disposing the document did not release the renderer")
end

T["a second Tab cancels a cold PR opening and keeps the delivered body for reuse"] = function()
  stub_description_markdown()
  local adapter = require("forge.review_document")
  local document, prefix = "cold-review", "section:Files:abc"
  local id = "review:item:" .. prefix
  local first, last = { row = 0, column = 0 }, { row = 1, column = 0 }
  local title = { id = prefix .. ":title", text = { "first.ts" }, metadata = {
    target = { { id = "file:first", range = { start = first, ["end"] = last } } },
    fold = { { id = id, start = first, closed = true,
      ["end"] = { block = prefix .. ":deferred", position = last } } },
    decoration = {}, editable_region = {},
  } }
  local empty = { target = {}, decoration = {}, editable_region = {} }
  local endpoint = { id = prefix .. ":deferred", text = { "" }, metadata = empty }
  local reply, requests, renders = nil, 0, 0
  adapter._set_runner_for_test(function(method, params, callback)
    if method == "github.review.document.open" then callback({ document = document, field = {} })
    elseif method == "github.review.document.render" then
      renders = renders + 1
      callback({ snapshot = { document = document, revision = 1, block = { title, endpoint } },
        field = {}, comment = {}, inline_anchor = {} })
    elseif method == "github.review.document.input.apply" then
      eq(params.input.target, "file:first")
      eq(params.input.action, "expand")
      reply, requests = callback, requests + 1
    elseif method == "github.review.document.view.set" then callback(vim.NIL)
    else callback({}) end
  end)
  local state = adapter.open({ directory = vim.fn.getcwd(), target = { number = 9 }, on_error = error })
  wait_until(function() return state.view_ready and state.initial_sections_complete and not state.rendering end,
    "review did not open")
  local initial = renders
  local tab = keymap.get("<Tab>").callback
  tab()
  wait_until(function() return reply ~= nil end, "first page was not requested")
  eq(buffer.lines(state.replica.buffer), { "first.ts" })
  tab()
  reply({ patch = { { document = document, base = 1, next = 2, base_rows = 2, next_rows = 3,
    base_blocks = 2, next_blocks = 3,
    text_edit = { { start_row = 1, removed_rows = 0, text = { "loaded" } } },
    block_edit = { { start_block = 1, removed_blocks = 0, inserted = { "row" } } },
    metadata_edit = { { block = "row", row_count = 1, metadata = empty } }, removed_block = {},
  } }, inline_anchor = {} })
  wait_until(function() return state.replica.revision == 2 end, "cold file patch did not settle")
  eq(buffer.lines(state.replica.buffer), { "first.ts" })
  tab()
  wait_until(function() return buffer.find_row(state.replica.buffer, "loaded") end, "cached file did not reopen")
  eq({ requests, renders }, { 1, initial })
end

T["file expansion preserves the newest multiline draft"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(require("forge.markdown_preview"), "request", function() end)
  stub(require("forge.text.service"), "initialize", function() end)
  stub_description_markdown()
  local adapter = require("forge.review_document")
  local editable = require("forge.editable")
  local document = "draft-review"
  local function block(id, text, target, field)
    return { id = id, text = { text }, metadata = {
      target = target and { { id = target, range = { start = { row = 0, column = 0 },
        ["end"] = { row = 1, column = 0 } } } } or {},
      decoration = {}, visible_decoration = {}, gutter = {}, fold = {},
      editable_region = field and { { id = field, revision = 0, sequence = 0, range = {
        start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #text } } } } or {},
    } }
  end
  local body = block("region:body", "Description", nil, "body")
  local first = block("first", "first.ts", "file:first")
  local second = block("second", "second.ts", "file:second")
  local first_diff = block("first-diff", "+ first change", "inline:first")
  local second_diff = block("second-diff", "+ second change")
  local inline = { revision = string.rep("a", 40), path = "first.ts", side = "right", first_line = 4, last_line = 4 }
  local function presentation(revision, blocks)
    return { snapshot = { document = document, revision = revision, block = blocks },
      field = { { region = "body", baseline = "Description", revision = 0 } },
      comment = {}, inline_anchor = {} }
  end
  local current = presentation(1, { body, first, second })
  local render_count, action, send, errors = 0, nil, nil, {}
  adapter._set_runner_for_test(function(method, params, callback)
    if method == "github.review.document.open" then callback({ document = document, field = current.field })
    elseif method == "github.review.document.render" then render_count = render_count + 1 callback(current)
    elseif method == "github.review.document.input.apply" then
      assert(not action)
      action = { input = params.input, reply = callback }
    elseif method == "github.review.document.comment" then
      send = { capture = params.capture, reply = callback }
    elseif method == "github.review.document.header.load" or method == "github.review.document.load" then callback({})
    elseif method == "github.review.document.view.set" then callback(vim.NIL)
    elseif method == "github.review.document.close" then callback({})
    else error("unexpected route " .. method) end
  end)
  local state = adapter.open({ directory = vim.fn.getcwd(), target = { number = 9 },
    on_error = function(message) errors[#errors + 1] = message end })
  wait_until(function() return state.view_ready and state.initial_sections_complete and not state.rendering end,
    "review did not open")
  local buffer_id = state.replica.buffer
  local attached, initial_renders = state.local_comment_view, render_count
  local function move(text)
    for row, line in ipairs(buffer.lines(buffer_id)) do
      if line == text then
        vim.api.nvim_win_set_cursor(state.window, { row, 0 })
        vim.api.nvim_exec_autocmds("CursorMoved", { buffer = buffer_id })
        return
      end
    end
    error("missing row " .. text)
  end
  local function edit(rows)
    move("Description")
    local bounds = state.replica.editable.native.anchor.body
    vim.api.nvim_buf_set_text(buffer_id, bounds.start.row, bounds.start.column, bounds.finish.row, bounds.finish.column, rows)
  end
  local function tab(target, revision)
    local mapping = keymap.get("<Tab>")
    assert(mapping.buffer == 1 and mapping.callback)
    mapping.callback()
    wait_until(function() return action ~= nil end, "Tab did not dispatch")
    eq(action.input.target, target)
    eq(action.input.revision, revision)
  end
  local function delivery(base, index, entry)
    return { patch = { { document = document, base = base, next = base + 1,
      base_rows = base + 2, next_rows = base + 3, base_blocks = base + 2, next_blocks = base + 3,
      text_edit = { { start_row = index, removed_rows = 0, text = entry.text } },
      block_edit = { { start_block = index, removed_blocks = 0, inserted = { entry.id } } },
      metadata_edit = { { block = entry.id, row_count = 1, metadata = entry.metadata } }, removed_block = {},
    } }, inline_anchor = { ["inline:first"] = inline } }
  end
  edit({ "Description", "local draft" })
  move("first.ts")
  tab("file:first", 1)
  edit({ "Description", "local draft", "typed while loading" })
  vim.api.nvim_win_set_cursor(state.window, { 3, 7 })
  action.reply(delivery(1, 2, first_diff))
  action = nil
  wait_until(function() return state.replica.revision == 2 or #errors > 0 end, "diff patch did not settle")
  assert(#errors == 0, table.concat(errors, "\n"))
  eq(vim.api.nvim_win_get_cursor(state.window), { 3, 7 })
  -- Overview no longer creates inline comments; the unsaved description must survive later expansions.
  assert(not adapter.add_comment(state), "Overview must not start an inline comment")
  move("second.ts")
  tab("file:second", 2)
  local second_delivery = delivery(2, 4, second_diff)
  action.reply(second_delivery)
  action = nil
  wait_until(function() return state.replica.revision == 3 or #errors > 0 end, "diff patch did not settle")
  assert(#errors == 0, table.concat(errors, "\n"))
  eq(render_count, initial_renders)
  assert(state.local_comment_view == attached and vim.bo[buffer_id].modified)
  assert(buffer.text(buffer_id):find("+ first change", 1, true) and buffer.text(buffer_id):find("+ second change", 1, true))
  eq(editable.capture_draft(state.replica.editable)[1].text, "Description\nlocal draft\ntyped while loading")
  move("second.ts")
  tab("file:second", 3)
  current = presentation(5, { body, first, first_diff, second, second_diff })
  current.inline_anchor = { ["inline:first"] = inline }
  action.reply(delivery(4, 4, second_diff))
  wait_until(function() return state.replica.revision == 5 end, "missing revision did not recover")
  eq(render_count, initial_renders + 1)
  local before_duplicate = buffer.lines(buffer_id)
  local duplicate = require("forge.review_comments").apply_patch(state, second_delivery.patch[1], second_delivery.inline_anchor)
  eq(duplicate.revision, 5)
  eq(buffer.lines(buffer_id), before_duplicate)
  assert(state.local_comment_view == attached and #errors == 0, table.concat(errors, "\n"))
  eq(editable.capture_draft(state.replica.editable, { body = true })[1].text,
    "Description\nlocal draft\ntyped while loading")
  assert(send == nil, "no comment request may be sent")
  vim.api.nvim_buf_delete(buffer_id, { force = true })
end

T["rebind"] = function()
  local rpc = require("forge.rpc")
  local forge_buffer = require("forge.buffer")
  local comments = require("forge.review_comments")
  local review = require("forge.review_document")
  local editable = require("forge.editable")
  local request = {}
  review._set_runner_for_test(function(method, params, callback)
    request[#request + 1] = { method = method, params = params, callback = callback }
  end)
  local function metadata()
    return { target = {}, decoration = {}, visible_decoration = {}, gutter = {}, fold = {}, editable_region = {} }
  end
  local title = metadata()
  title.editable_region = { { id = "title", revision = 0, sequence = 0,
    range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = 8 } } } }
  local code = metadata()
  code.target = { { id = "inline:assets", range = { start = { row = 0, column = 0 }, ["end"] = { row = 1, column = 0 } } } }
  local snapshot = { document = "review-local-comments", revision = 0, block = {
    { id = "region:title", text = { "Original" }, metadata = title },
    { id = "diff:assets", text = { "+ pub mod assets;" }, metadata = code },
  } }
  local replica = forge_buffer.open(snapshot.document, { editable = {} })
  eq(forge_buffer.apply_snapshot(replica, snapshot).kind, "Applied")
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, replica.buffer)
  local state = { active = true, shown = true, explicit_repository = true, document = snapshot.document,
    window = window, replica = replica, view = { id = "local-view" },
    notice = function(message) error(message) end }
  local anchor = { revision = string.rep("a", 40), path = "src/assets.rs", side = "right", first_line = 44, last_line = 44 }
  comments.attach(state, { snapshot = snapshot, comment = {}, inline_anchor = { ["inline:assets"] = anchor } })
  -- Draft cards are host-owned, so the replacement carries no local draft regions; only PR fields survive.
  vim.api.nvim_buf_set_text(replica.buffer, 0, 0, 0, 8, { "Unsaved title" })
  assert(#request == 0, "typing must not send a host request")
  assert(buffer.line(replica.buffer, 1) == "Unsaved title")

  state.directory, state.number = vim.fn.getcwd(), 7
  state.repository = { hostname = "github.com", owner = "owner", name = "repo" }
  state.fields = { { region = "title", baseline = "Original", revision = 0 } }
  state.host_lost = true
  state.mode = "batched"
  state.actor = "viewer"
  state.pending_operation = { kind = "save", text = { title = "Unsaved title" },
    capture = editable.capture_draft(state.replica.editable, { title = true }) }
  local delayed, replacement_document, closed
  local queued_save, complete_save
  local entered_batched, transitioned
  local replacement_anchor = anchor
  local uncertain = false
  local baseline = "Original"
  state.notice = function() end
  review._set_runner_for_test(function(method, params, callback)
    if method == "github.review.document.open" then
      entered_batched = false
      replacement_document = "replacement-" .. tostring(vim.uv.hrtime())
      callback({ document = replacement_document, uncertain = uncertain, field = {
        { region = "title", baseline = baseline, revision = 0, uncertain = uncertain } } })
    elseif method == "github.review.document.header.load" or method == "github.review.document.load" or method == "github.review.document.view.set" or method == "github.review.document.section.get" then callback({})
    elseif method == "github.review.document.render" then
      assert(entered_batched, "replacement presentation omitted batched-review restoration")
      delayed = function()
        local replacement = vim.deepcopy(snapshot)
        replacement.document = replacement_document
        callback({ snapshot = replacement, field = {
          { region = "title", baseline = baseline, revision = 0, uncertain = uncertain } },
          comment = {}, inline_anchor = { ["inline:assets"] = replacement_anchor } })
      end
    elseif method == "github.review.document.close" then closed = params.document callback({})
    elseif method == "github.review.document.batch.begin" then
      entered_batched = true
      callback({ mode = "batched", draft = { revision = "rev-1", summary = "", comment = {} } })
    elseif method == "github.review.document.transition" then
      assert(params.document == state.document, "queued lifecycle retained the obsolete host identity")
      transitioned = params.document
      callback({ lifecycle = { state = "CLOSED", is_draft = false }, fresh_required = false })
    elseif method == "github.review.document.save" then queued_save, complete_save = vim.deepcopy(params), callback
    else error("unexpected recovery request " .. method) end
  end)
  local retained_buffer = state.replica.buffer
  local recovered
  assert(review.rebind(state, function(value, failure) assert(not failure, failure) recovered = value end))
  wait_until(function() return delayed ~= nil end, "rebind did not render the replacement document")
  vim.bo[retained_buffer].modifiable = true
  vim.api.nvim_buf_set_text(retained_buffer, 0, 0, 0, #"Unsaved title", { "Latest title" })
  delayed()
  wait_until(function() return recovered ~= nil end, "rebind did not complete")
  assert(state.replica.buffer == retained_buffer and state.document == replacement_document)
  assert(not state.host_lost and not state.rebinding)
  wait_until(function() return state.view_ready end, "replacement host view did not attach")
  eq(buffer.line(retained_buffer, 1), "Latest title")
  local capture_by_region = {}
  for _, capture in ipairs(editable.capture_draft(state.replica.editable)) do capture_by_region[capture.region] = capture end
  eq(capture_by_region.title.text, "Latest title")
  assert(vim.bo[retained_buffer].modified)
  wait_until(function() return queued_save ~= nil end, "replacement host did not resume the queued capture")
  assert(queued_save.capture[1].text == "Unsaved title", "recovery recaptured newer typing for the queued save")
  assert(queued_save.document == state.document and queued_save.capture[1].document == state.document)
  assert(queued_save.capture[1].sequence < capture_by_region.title.sequence)
  complete_save({ snapshot = { uncertain = false, field = {
    { region = "title", baseline = "Unsaved title", revision = 1 } } }, remote = { outcome = "confirmed" } })
  wait_until(function() return not state.saving end, "resumed save did not settle")
  state.host_lost, delayed, recovered = true, nil, nil
  baseline = "Unsaved title"
  state.pending_operation = { kind = "lifecycle", operation = rpc.github.review_document_transition,
    params = { document = state.document, desired = "CLOSED" } }
  assert(review.rebind(state, function(value, failure) assert(not failure, failure) recovered = value end))
  wait_until(function() return delayed ~= nil end, "lifecycle rebind did not render the replacement document")
  delayed()
  wait_until(function() return recovered and transitioned == state.document end, "rebind did not resume the queued lifecycle transition")
  eq(editable.capture_draft(state.replica.editable, { title = true })[1].text, "Latest title")
  assert(vim.bo[retained_buffer].modified)
  local previous_document = state.document
  local previous_text = buffer.lines(retained_buffer)
  baseline, delayed = "Remote changed", nil
  local conflict
  assert(review.rebind(state, function(value, failure) assert(not value) conflict = failure end))
  wait_until(function() return delayed ~= nil end, "conflicting rebind did not render the replacement document")
  delayed()
  wait_until(function() return conflict ~= nil end, "baseline conflict did not fail the rebind")
  assert(closed == replacement_document and state.document == previous_document)
  assert(vim.deep_equal(buffer.lines(retained_buffer), previous_text))
  assert(vim.bo[retained_buffer].modified)
  -- Draft cards are no longer editable regions, so a moved inline anchor no longer blocks a rebind.
  baseline = "Unsaved title"
  replacement_anchor, uncertain, delayed, queued_save = anchor, true, nil, nil
  state.pending_operation = { kind = "save", text = { title = "Latest title" },
    capture = editable.capture_draft(state.replica.editable, { title = true }) }
  recovered = nil
  assert(review.rebind(state, function(value, failure) assert(not failure, failure) recovered = value end))
  wait_until(function() return delayed ~= nil end, "uncertain rebind did not render the replacement document")
  delayed()
  wait_until(function() return recovered and state.view_ready end, "uncertain rebind did not attach its view")
  assert(state.save_uncertain and state.pending_operation and not queued_save,
    "uncertain replacement host published a queued capture")
  eq(state.pending_operation.capture[1].text, "Latest title")
  assert(vim.bo[retained_buffer].modified)
  local original_attach = comments.attach
  local protected_document = state.document
  local protected_text = buffer.lines(retained_buffer)
  vim.wo[window].number, vim.wo[window].relativenumber = false, true
  local protected_cursor = vim.api.nvim_win_get_cursor(window)
  comments.attach = function(candidate, delivery, recovery)
    if candidate.replica.buffer ~= retained_buffer then
      original_attach(candidate, delivery, recovery)
      error("replacement comment renderer rejected metadata")
    end
    return original_attach(candidate, delivery, recovery)
  end
  delayed, conflict = nil, nil
  assert(review.rebind(state, function(value, failure) assert(not value) conflict = failure end))
  wait_until(function() return delayed ~= nil end, "renderer-failure rebind did not render the replacement document")
  delayed()
  wait_until(function() return conflict ~= nil end, "renderer failure did not fail the rebind")
  assert(state.document == protected_document and state.replica.buffer == retained_buffer)
  assert(vim.deep_equal(buffer.lines(retained_buffer), protected_text))
  assert(vim.bo[retained_buffer].modified)
  assert(not vim.wo[window].number and vim.wo[window].relativenumber)
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(window), protected_cursor))
end

T["semantic"] = function()
  stub_description_markdown()
  local commit_fixture = vim.g.forge_commit_semantic_fixture == true
  local fixture_path = "nvim/lua/forge/tests/fixtures/protocol/"
    .. (commit_fixture and "review-commit-semantic.json" or "review-semantic.json")
  local fixture = vim.json.decode(table.concat(vim.fn.readfile(fixture_path), "\n"))
  local adapter = require("forge.review_document")
  local nodes = require("forge.nodes")
  local stage = 0
  local current = fixture.initial
  local errors = {}
  adapter._set_runner_for_test(function(method, params, callback)
    if method == "github.review.document.open" then
      callback({ document = current.snapshot.document, diff_view = current.diff_view })
    elseif method == "github.actor.get" then callback({ login = "viewer" })
    elseif method == "github.review.document.header.load" then callback({ ready = true })
    elseif method == "github.review.document.render" then callback(current)
    elseif method == "github.review.document.view.set" then callback(vim.NIL)
    elseif method == "github.review.document.load" then callback({ diagnostic = {} })
    elseif method == "github.review.document.input.apply" then
      local transition = assert(fixture.transition[stage + 1], "unexpected source action")
      assert(params.input.action == transition.action, params.input.action .. " differs from " .. transition.action)
      stage, current = stage + 1, transition.expected
      callback(transition.delivery)
    elseif method == "github.review.document.close" then callback({ closed = true })
    else error("unexpected route " .. method) end
  end)
  local state = adapter.open({ directory = vim.fn.getcwd(), target = { number = 7 },
    on_error = function(message) errors[#errors + 1] = message end })
  wait_until(function() return state.shown and state.view_ready end, "semantic review did not open its view")
  for identity, record in pairs(state.replica.fold.record) do
    if record.owner:match("section:Files:.*:title$") or (commit_fixture and record.owner == "section:Commits:heading") then
      assert(nodes.set_open(state.replica, state.window, identity, true), table.concat(errors, "\n"))
    end
  end
  wait_until(function() return not state.replica.update_pending end, "opened file sections did not render")
  local function source_cursor()
    local fallback
    for row, text in ipairs(buffer.lines(state.replica.buffer)) do
      local location = require("forge.buffer").locate(state.replica, row - 1, 0)
      local desired = not commit_fixture or (location and location.block:find("commit:" .. string.rep("f", 40) .. ":", 1, true) == 1)
      if desired and text:find("pub fn visible() {", 1, true) then
        vim.api.nvim_win_set_cursor(state.window, { row, 0 })
        return
      end
      if desired and text:find(commit_fixture and "first_commit()" or "updated()", 1, true) then fallback = row end
    end
    if fallback then vim.api.nvim_win_set_cursor(state.window, { fallback, 0 }) return end
    error("public declaration is absent " .. vim.inspect({ folds = state.replica.fold.record,
      choices = state.replica.projection.choice,
      rendered = buffer.lines(state.replica.buffer) }))
  end
  local function run_source_action(key, expected)
    local mapping = keymap.get(key)
    assert(mapping.buffer == 1 and mapping.callback, "missing " .. key)
    mapping.callback()
    wait_until(function() return stage == expected and not state.action_running end, "source action did not settle")
    assert(state.replica.status == "Applied" and #errors == 0, table.concat(errors, "\n"))
    assert(vim.deep_equal(state.diff_view, current.diff_view))
  end
  source_cursor()
  run_source_action("ox", 1)
  assert(buffer.text(state.replica.buffer):find("{ … 1 change }", 1, true),
    "comment projection omitted the shared semantic summary")
  local visible_heading
  for identity, record in pairs(state.replica.fold.record) do
    local entry = state.replica.block[record.owner]
    if entry and entry.metadata.content_node == identity and nodes.closed(state.replica, identity) then
      visible_heading = true
    end
  end
  assert(visible_heading, "semantic declarations did not start closed")
  local first_window = state.window
  vim.cmd("vsplit")
  wait_until(function() return state.window == vim.api.nvim_get_current_win() and state.view_ready end, "second window did not acquire a native input view")
  assert(state.window ~= first_window and vim.tbl_count(state.window_view) == 2,
    "a second window did not acquire its own native input view")
  source_cursor()
  run_source_action("<Tab>", 2)
  assert(vim.api.nvim_get_current_line():find("pub fn visible() {", 1, true),
    "source expansion moved the cursor away from its retained declaration")
  run_source_action("ov", 3)
  -- The winbar no longer pins the visibility toggle, so the shared diff view carries the state.
  assert(state.diff_view.visibility == "public", "visibility did not switch to public declarations")
  assert(#vim.fn.win_findbuf(state.replica.buffer) == 2, "visibility change dropped a document window")
  assert(not buffer.text(state.replica.buffer):find("hidden", 1, true))
  run_source_action("ox", 4)
  run_source_action("ov", 5)
  local rendered = buffer.text(state.replica.buffer)
  assert(rendered:find(commit_fixture and "first_commit()" or "updated()", 1, true)
    and rendered:find(commit_fixture and "first_private()" or "new_private()", 1, true))
  if commit_fixture then
    assert(rendered:find("second_commit()", 1, true) and rendered:find("pr_current()", 1, true))
  end
  adapter.close(state)
  assert(state.hidden and not vim.bo[state.replica.buffer].modified)
  vim.api.nvim_buf_delete(state.replica.buffer, { force = true })
  wait_until(function() return not state.active end, "deleting the review buffer did not close the document")
end

--- Open a pull request review whose file list holds two unloaded files, answering host requests
--- from `routes`. A route receives the request parameters and the reply callback.
---@param routes table<string, fun(params: table, reply: fun(result: any, failure: string?))>
---@param walkthrough? ForgeReviewWalkthrough
local function open_walkthrough_review(routes, walkthrough)
  dofile("nvim/lua/forge/tests/support/mock_client.lua").respond({ ["thread.list"] = {} })
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(require("forge.markdown_preview"), "request", function() end)
  stub_description_markdown()
  local adapter = require("forge.review_document")
  local document = "walkthrough-review"
  local function block(id, text, rows)
    return { id = id, text = { text }, metadata = {
      target = {}, decoration = {}, visible_decoration = {}, gutter = {}, fold = {}, editable_region = {},
      source_anchor = rows and { owner = "comparison", after = { start = rows[1], ["end"] = rows[2] } } or nil,
    } }
  end
  local fixture = {
    document = document,
    errors = {},
    scope = { "file:00000000000000aa", "file:00000000000000bb" },
    signature = block("file:00000000000000aa:source:3:3", "fn run() {", { 3, 4 }),
    first_row = block("file:00000000000000bb:source:0:0", "export const limit = 4", { 0, 1 }),
  }
  local presentation = { snapshot = { document = document, revision = 1, block = {
    block("title", "Pull request"), block("first", "src/worker.rs"), block("second", "config.ts"),
  } }, field = {}, comment = {}, inline_anchor = {}, walkthrough = walkthrough }
  adapter._set_runner_for_test(function(method, params, reply)
    if routes[method] then routes[method](params, reply)
    elseif method == "github.review.document.open" then reply({ document = document, field = {} })
    elseif method == "github.review.document.render" then reply(presentation)
    elseif method == "github.review.document.header.load" or method == "github.review.document.load"
      or method == "github.review.document.close" then reply({})
    elseif method == "github.review.document.view.set" then reply(vim.NIL)
    else error("unexpected route " .. method) end
  end)
  local state = adapter.open({ directory = vim.fn.getcwd(), target = { number = 9 },
    on_error = function(message) fixture.errors[#fixture.errors + 1] = message end })
  wait_until(function()
    return state.view_ready and state.initial_sections_complete and not state.rendering and state.local_comment_view
  end, "review did not open", { errors = fixture.errors })
  fixture.state = state
  --- Build the delivery that publishes one more diff row at a block index.
  function fixture.reveal(index, entry)
    local base = state.replica.revision
    return { patch = { { document = document, base = base, next = base + 1,
      base_rows = base + 2, next_rows = base + 3, base_blocks = base + 2, next_blocks = base + 3,
      text_edit = { { start_row = index, removed_rows = 0, text = entry.text } },
      block_edit = { { start_block = index, removed_blocks = 0, inserted = { entry.id } } },
      metadata_edit = { { block = entry.id, row_count = 1, metadata = entry.metadata } }, removed_block = {},
    } }, diagnostic = {}, walkthrough = walkthrough }
  end
  --- Find the one-based buffer row whose text contains `text`.
  function fixture.row(text)
    for row, line in ipairs(buffer.lines(state.replica.buffer)) do
      if line:find(text, 1, true) then return row end
    end
  end
  function fixture.card_heading(row)
    local position = { row - 1, 0 }
    local marks = vim.api.nvim_buf_get_extmarks(state.replica.buffer, state.local_comment_view.namespace,
      position, position, { details = true })
    for _, mark in ipairs(marks) do
      local details = mark[4]
      if details.virt_lines_above then
        return table.concat(vim.tbl_map(function(chunk) return chunk[1] end, details.virt_lines[1]))
      end
    end
    return ""
  end
  function fixture.winbar()
    return vim.wo[state.window].winbar
  end
  return fixture
end

T["PR diff discussion names a removed range without a visual selection"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(require("forge.text"), "attach", function() end)
  local fixture = open_walkthrough_review({})
  local state = fixture.state
  state.repository = { hostname = "github.com", owner = "Owner", name = "Project" }
  state.comparison = { base_commit = "base", head_commit = "head" }
  local session = require("forge.session")
  session.harness.session = { id = "pr-origin", provider = "mock", model = "mock-model" }
  session.harness_by_id["pr-origin"] = session.harness
  session.activate_session("pr-origin", "Mock")
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").respond({
    ["thread.list"] = {},
    ["thread.open"] = function(spec, reply) reply({ fork_session_id = spec.params.fork_session_id }) end,
    ["session.active.input.get"] = { control_revision = 0 },
    ["session.active.input.apply"] = {},
  })
  local removed = fixture.signature
  removed.metadata.target = {
    { id = "inline:removed", range = { start = { row = 0, column = 0 }, ["end"] = { row = 1, column = 0 } } },
  }
  local delivery = fixture.reveal(2, removed)
  require("forge.review_comments").apply_patch(state, delivery.patch[1], {
    ["inline:removed"] = { revision = "head", path = "src/worker.rs", side = "left", first_line = 8, last_line = 12 },
  })
  vim.api.nvim_win_set_cursor(state.window, { assert(fixture.row("fn run() {")), 0 })
  keymap.invoke("A", { buffer = state.replica.buffer })
  local composer = vim.api.nvim_get_current_buf()
  eq(vim.bo[composer].filetype, "ForgePlanCommentInput")
  vim.api.nvim_buf_set_lines(composer, 0, -1, false, { "Why was this removed?" })
  keymap.invoke("<C-s>", { buffer = composer })
  local input
  wait_until(function()
    input = vim.iter(requests):find(function(request) return request.spec.method == "session.active.input.apply" end)
    return input
  end, "PR diff discussion did not submit")
  local opening = vim.iter(requests):find(function(request) return request.spec.method == "thread.open" end)
  eq(opening.spec.params.source_label, "pr#9@worker.rs:base:8-12")
  assert(input.spec.params.action.message.text:find("fn run() {", 1, true))
end

T["PR Overview and Review share local discussions and only Review binds C"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(require("forge.text"), "attach", function() end)
  local walkthrough = { stale = false, step = {
    { path = "src/worker.rs", symbol = "Worker::run", title = "Ownership", comment = "The worker owns the queue.",
      side = "after", anchor = 3, first = 3, last = 5, scope = "file:00000000000000aa" },
  } }
  local reveal
  local fixture = open_walkthrough_review({
    ["github.review.document.walkthrough.reveal"] = function(_, reply) reveal = reply end,
    ["github.review.document.batch.begin"] = function(_, reply) reply({ mode = "batched" }) end,
    ["github.actor.get"] = function(_, reply) reply({}) end,
  }, walkthrough)
  local state = fixture.state
  local buf = state.replica.buffer
  state.repository = { hostname = "github.com", owner = "Owner", name = "Project" }
  state.comparison = { base_commit = "base", head_commit = "head" }
  vim.api.nvim_win_set_cursor(state.window, { assert(fixture.row("Pull request")), 0 })
  keymap.invoke("A", { buffer = buf })
  eq(fixture.errors, {})
  eq(vim.api.nvim_get_current_buf(), buf)
  local session = require("forge.session")
  session.harness.session = { id = "pr-origin", provider = "mock", model = "mock-model" }
  session.harness_by_id["pr-origin"] = session.harness
  session.activate_session("pr-origin", "Mock")
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  state.discussion_projection()
  eq(requests[1].spec.params, { kind = "pull_request", host = "github.com", repository = "owner/project",
    number = 9, base = "base", head = "head" })
  requests[1].callback({})
  wait_until(function() return not state.rendering end, "PR discussion scope did not settle")
  eq(vim.fn.maparg("C", "n", false, true).buffer, nil)
  keymap.invoke("z", { buffer = buf })
  wait_until(function() return reveal end, "PR walkthrough did not request its source")
  reveal(fixture.reveal(2, fixture.signature))
  wait_until(function() return fixture.row("The worker owns the queue.") end, "PR walkthrough did not render")
  local excerpt = "The worker owns the queue."
  local row = assert(fixture.row(excerpt))
  local column = assert(buffer.line(buf, row):find(excerpt, 1, true)) - 1
  vim.api.nvim_win_set_cursor(state.window, { row, column })
  keymap.feed("v" .. (#excerpt - 1) .. "l")
  keymap.invoke("A", { buffer = buf, mode = "x" })
  local composer = vim.api.nvim_get_current_buf()
  eq(vim.wo.winhighlight:find("FloatBorder:", 1, true), nil)
  eq(buffer.lines(composer), { "> The worker owns the queue.", "", "" })
  vim.api.nvim_buf_set_lines(composer, 2, -1, false, { "Why is this owned here?" })
  keymap.invoke("<C-s>", { buffer = composer })
  local opening
  wait_until(function()
    opening = vim.iter(requests):find(function(request) return request.spec.method == "thread.open" end)
    return opening
  end, "PR did not open a local fork")
  eq(opening.spec.session_id, "pr-origin")
  eq(opening.spec.params.reservation.anchor.walkthrough.step, 1)
  eq(opening.spec.params.source_label, "pr#9@worker.rs:step-1")
  local fork = opening.spec.params.fork_session_id
  opening.callback({ fork_session_id = fork })
  requests[#requests].callback({ control_revision = 0 })
  local delivery = requests[#requests]
  eq(delivery.spec.session_id, fork)
  eq(delivery.spec.params.action.message.authored.text, "> The worker owns the queue.\n\nWhy is this owned here?")
  assert(delivery.spec.params.action.message.text:find("The worker owns the queue.", 1, true))
  delivery.callback({})
  eq(vim.api.nvim_get_current_buf(), buf)
  eq(vim.api.nvim_buf_is_valid(composer), false)
  eq(state.comment_by_region, {})

  require("forge.review_document").begin_batched(state)
  wait_until(function() return state.mode == "batched" and not state.rendering end, "PR review did not start")
  eq(vim.fn.maparg("C", "n", false, true).buffer, 1)
  vim.api.nvim_win_set_cursor(state.window, { assert(fixture.row("The worker owns the queue.")), 0 })
  keymap.invoke("A", { buffer = buf })
  local followup = vim.api.nvim_get_current_buf()
  vim.api.nvim_buf_set_lines(followup, 0, -1, false, { "How does it release the queue?" })
  local previous_count = #requests
  keymap.invoke("<C-s>", { buffer = followup })
  local resumed
  wait_until(function()
    resumed = vim.iter(vim.list_slice(requests, previous_count + 1))
      :find(function(request) return request.spec.method == "thread.open" end)
    return resumed
  end, "PR Review did not resume the walkthrough discussion")
  eq(resumed.spec.params.fork_session_id, fork)
  eq(state.comment_by_region, {})
end

T["walkthrough keys reveal each step and move to its card"] = function()
  local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
  local warnings = notify.capture({ notifications = true })
  local walkthrough = { stale = false, step = {
    { path = "src/worker.rs", symbol = "Worker::run", title = "Start the run", comment = "Runs once.",
      side = "after", anchor = 3, first = 3, last = 5, scope = "file:00000000000000aa" },
    { path = "config.ts", symbol = "", title = vim.NIL, comment = "Raises the limit.",
      side = "after", anchor = vim.NIL, first = 0, last = 0, scope = "file:00000000000000bb" },
  } }
  local reveal
  local fixture = open_walkthrough_review({
    ["github.review.document.walkthrough.reveal"] = function(params, reply)
      assert(not reveal, "a second reveal started before the first settled")
      reveal = { step = params.step, directory = params.directory, reply = reply }
    end,
  }, walkthrough)
  local state = fixture.state
  local function press(key, step)
    keymap.invoke(key, { buffer = state.replica.buffer })
    wait_until(function() return reveal ~= nil end, key .. " did not ask the host to reveal a step")
    eq(reveal.step, step)
    local pending = reveal
    reveal = nil
    return pending
  end
  local function settle(index)
    wait_until(function() return state.walkthrough_step == index and not state.action_running end,
      "walkthrough step did not settle", { errors = fixture.errors })
  end

  -- Neither file is loaded, so the buffer holds no card and the title bar counts from zero.
  assert(not fixture.row("Runs once."), "an unloaded file showed its walkthrough card")
  assert(fixture.winbar():find("Walkthrough 0/2", 1, true), fixture.winbar())

  press("z", 0).reply(fixture.reveal(2, fixture.signature))
  settle(1)
  local signature, card = fixture.row("fn run() {"), fixture.row("Runs once.")
  eq(card, signature + 1)
  assert(fixture.card_heading(card):find("1/2 Start the run", 1, true), "card did not show its title")
  assert(fixture.card_heading(card):find("Worker::run", 1, true), "card did not name its symbol")
  eq(vim.api.nvim_win_get_cursor(state.window)[1], card)
  assert(fixture.winbar():find("Walkthrough 1/2", 1, true), fixture.winbar())
  assert(not vim.bo[state.replica.buffer].modified, "a walkthrough card marked the review as modified")
  eq(require("forge.draft_comments").capture(state.replica.buffer), {})

  press("]w", 1).reply(fixture.reveal(4, fixture.first_row))
  settle(2)
  card = fixture.row("Raises the limit.")
  eq(card, fixture.row("export const limit = 4") + 1)
  assert(fixture.card_heading(card):find("2/2 Walkthrough", 1, true), "card did not show its title")
  assert(fixture.card_heading(card):find("config.ts", 1, true), "card did not name its file")
  eq(vim.api.nvim_win_get_cursor(state.window)[1], card)
  assert(fixture.row("Runs once."), "revealing a later step dropped an earlier card")

  -- Next stops at the last step. Previous moves relative to the card under the cursor.
  press("z", 1).reply({ patch = {}, diagnostic = {}, walkthrough = walkthrough })
  wait_until(function() return not state.action_running end, "repeated step did not settle")
  eq(vim.api.nvim_win_get_cursor(state.window)[1], card)
  state.walkthrough_step = nil
  press("y", 0).reply({ patch = {}, diagnostic = {}, walkthrough = walkthrough })
  settle(1)
  eq(vim.api.nvim_win_get_cursor(state.window)[1], fixture.row("Runs once."))
  press("[w", 0).reply(nil, "The walkthrough describes an earlier head commit. Generate it again.")
  wait_until(function() return #fixture.errors == 1 end, "a failed reveal was not reported")
  assert(not state.action_running)
  eq(#warnings, 0)

  -- A stale walkthrough has no steps to move through, and says how to replace it.
  walkthrough = { stale = true, step = {} }
  press("z", 1).reply({ patch = {}, diagnostic = {}, walkthrough = walkthrough })
  wait_until(function() return state.walkthrough.stale end, "stale walkthrough was not adopted")
  assert(not fixture.row("Runs once."), "a stale walkthrough kept its cards")
  assert(fixture.winbar():find("Walkthrough outdated", 1, true), fixture.winbar())
  keymap.invoke("z", { buffer = state.replica.buffer })
  eq(warnings:messages(),
    { "The walkthrough describes an earlier commit of this pull request. Press ow to have the active session write one." })
  assert(not reveal, "a stale walkthrough asked the host to reveal a step")
  vim.api.nvim_buf_delete(state.replica.buffer, { force = true })
end

T["walkthrough generation asks the active session and returns rejected answers to it"] = function()
  local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local warnings = notify.capture({ notifications = true })
  local session = { harness_by_id = {} }
  function session.active_session_id() return session.active end
  local asked, unavailable, stopped = {}, nil, 0
  stub(package.loaded, "forge.session", session)
  stub(package.loaded, "forge.views.harness.prompt_answer", {
    unavailable = function() return unavailable end,
    submit = function(harness, text, changed)
      asked[#asked + 1] = { harness = harness, text = text, changed = changed }
      changed({ model = {}, label = "Queued" })
      return function() stopped = stopped + 1 end
    end,
  })
  local prompted, stored = 0, {}
  local fixture = open_walkthrough_review({
    ["github.review.document.walkthrough.prompt"] = function(params, reply)
      prompted = prompted + 1
      eq(params.directory, vim.fn.getcwd())
      reply({ head = "head-commit", prompt = "Write a review walkthrough." })
    end,
    ["github.review.document.walkthrough.set"] = function(params, reply)
      stored[#stored + 1] = { head = params.head, text = params.text, reply = reply }
    end,
  })
  local state = fixture.state
  local function generate()
    keymap.invoke("ow", { buffer = state.replica.buffer })
  end
  local function answer(text, delivery)
    local turn, count = asked[#asked], #stored
    turn.changed({ model = {}, text = text })
    wait_until(function() return #stored == count + 1 end, "answer was not sent to the host")
    eq({ stored[#stored].head, stored[#stored].text }, { "head-commit", text })
    stored[#stored].reply(delivery)
  end
  local rejected = { patch = {}, diagnostic = { "entry 1: `run` names no single changed declaration" } }

  -- Generation needs an active, available session before it asks the host for anything.
  generate()
  unavailable = "Reopen the active Harness session before sending a question."
  session.active, session.harness_by_id.active = "active", { session = { id = "active" } }
  generate()
  eq(warnings:messages(), { "Activate a Harness session before generating a walkthrough.", unavailable })
  eq({ prompted, #asked }, { 0, 0 })
  warnings:clear()
  unavailable = nil

  generate()
  wait_until(function() return #asked == 1 end, "the prompt did not reach the session", { errors = fixture.errors })
  eq({ asked[1].harness, asked[1].text }, { session.harness_by_id.active, "Write a review walkthrough." })
  assert(fixture.winbar():find("Walkthrough: Queued", 1, true), fixture.winbar())
  asked[1].changed({ model = {} })
  assert(fixture.winbar():find("Walkthrough: Writing", 1, true), fixture.winbar())
  generate()
  eq(warnings:messages(), { "A session is already writing this walkthrough." })
  eq(prompted, 1)

  -- The host's diagnostics go back to the same session, twice at most.
  answer("[first]", rejected)
  wait_until(function() return #asked == 2 end, "the rejection did not return to the session")
  assert(asked[2].text:find("- entry 1: `run` names no single changed declaration", 1, true), asked[2].text)
  asked[2].changed({ model = {} })
  assert(fixture.winbar():find("Walkthrough: Correcting", 1, true), fixture.winbar())
  answer("[second]", rejected)
  wait_until(function() return #asked == 3 end, "the second rejection did not return to the session")
  answer("[third]", rejected)
  wait_until(function() return #fixture.errors == 1 end, "the final rejection was not reported")
  assert(fixture.errors[1]:find("entry 1: `run` names no single changed declaration", 1, true), fixture.errors[1])
  eq({ #asked, state.walkthrough_run, state.walkthrough }, { 3, nil, nil })
  assert(not fixture.winbar():find("Walkthrough", 1, true), fixture.winbar())

  -- A failed turn ends the run, and an accepted answer becomes the pull request's walkthrough.
  generate()
  wait_until(function() return #asked == 4 end, "a second run did not start")
  asked[4].changed({ model = {}, failure = "The exchange was interrupted." })
  eq({ fixture.errors[2], state.walkthrough_run }, { "The exchange was interrupted.", nil })
  generate()
  wait_until(function() return #asked == 5 end, "a third run did not start")
  local walkthrough = { stale = false, step = { { path = "src/worker.rs", symbol = "Worker::run", title = "Start the run",
    comment = "Runs once.", side = "after", anchor = 3, first = 3, last = 5, scope = "file:00000000000000aa" } } }
  state.walkthrough_step = 1
  local delivery = fixture.reveal(2, fixture.signature)
  delivery.walkthrough = walkthrough
  answer("[accepted]", delivery)
  wait_until(function() return state.walkthrough ~= nil end, "the accepted walkthrough was not adopted")
  eq({ state.walkthrough, state.walkthrough_run, state.walkthrough_step }, { walkthrough, nil, nil })
  local card = fixture.row("Runs once.")
  eq(card, fixture.row("fn run() {") + 1)
  assert(fixture.card_heading(card):find("1/1 Start the run", 1, true), "the generated card did not show its title")
  assert(fixture.winbar():find("Walkthrough 0/1", 1, true), fixture.winbar())
  assert(not vim.bo[state.replica.buffer].modified, "a generated walkthrough marked the review as modified")
  eq({ prompted, #fixture.errors, stopped }, { 3, 2, 3 })
  vim.api.nvim_buf_delete(state.replica.buffer, { force = true })
end

return T
