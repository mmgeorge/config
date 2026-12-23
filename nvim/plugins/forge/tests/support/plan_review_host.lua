-- A mock plan host for PlanReview cases that need review state without the real Forge host. It
-- answers `forge.client` for the rest of the current case: `plan_open` presents the plan lines and
-- saved feedback, and `plan_save_annotations` stores the feedback.
-- each `plan_action` visibility toggle waits in `actions` until `complete_action` answers it the way
-- the real host does: an input captured at an older document revision is rejected, and an
-- accepted toggle returns a patch that advances the revision. A `rename_entity` action answers at
-- once with `options.rename`, the host's rename proposal and its preview. Each review decision and
-- each review edit (`session.active.plan.accept`, `session.active.plan.changes.request`, `session.active.plan.cancel`,
-- `session.active.plan.check.update`, `session.active.plan.entity.rename`) waits in `requests` until the case
-- delivers its reply with `complete_request`.
--
--   local plan_review_host = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua")
--   local plan_host = plan_review_host.start({ lines = { "pub fn requested_change();" } })
--   local review = plan_host.open()
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local encode_delivery = dofile("nvim/plugins/forge/tests/support/plan_delivery.lua")

local plan_review_host = {}

---@class PlanReviewHostOptions
---@field lines string[] the plan's source lines, one presentation row each
---@field block_id? table<integer, string> canonical identity of a presentation row
---@field markdown? boolean mark the fixture's source rows as Markdown
---@field metadata? table<integer, table> recorded host decorations by source line
---@field preview? fun(source: string): string[], table?
---@field session_id? string defaults to "plan-session"
---@field rename? table the `rename` result of a `rename_entity` action
---@field open_path? table<string, string> workspace files by their heading block ID
---@field file_path? table<integer, string> Canonical paths by file heading or walkthrough row.
---@field use_live_harness? boolean Keep the real Harness synchronization while mocking host requests.
---@field freshness? fun(request: ScriptedRequest)
---@field workspace_symbol? table the workspace symbol query for a `jump_entity` action
---@field review_threads? ForgeReviewThread[]
---@field discussion_exchanges? ForgeInlineThreadExchange[]
---@field walkthrough? table<integer, {heading: string, body: string}>

---@param options PlanReviewHostOptions
function plan_review_host.start(options)
  require("forge.views.harness")
  stub(require("forge.text"), "attach", function() end)
  local session_id = options.session_id or "plan-session"
  local host = { annotation = {}, actions = {}, requests = {}, saves = 0, revision = 0,
    public_only = false, show_tests = false, show_imports = false,
    version = 1 }
  local client = mock_client.new({ wrap_callback = encode_delivery })
  host.client = client
  local state = require("forge.session").harness
  state.session = { id = session_id, model = "mock-model", effort = "high" }
  state.transcript_win = vim.api.nvim_get_current_win()
  if not options.use_live_harness then
    stub(require("forge.views.harness.winbar"), "refresh", function() end)
    stub(require("forge.views.harness.winbar"), "render", function() end)
    stub(require("forge.views.harness.session_sync"), "synchronize_state", function() end)
    stub(require("forge.views.harness.session_sync"), "present_plan_question", function() end)
  end
  host.plan = { id = "plan", state = "awaiting_review", model_revision = 1, document_version = 1, review_digest = "digest:1",
    working_path = temp.file("plan.md", options.lines) }

  local function presentation(document)
    local source_row, block = {}, {}
    for index, text in ipairs(options.lines) do
      local id = options.block_id and options.block_id[index] or "plan:" .. index
      local metadata = { decoration = {}, editable_region = {}, markdown = options.markdown, target = {
        { id = id, range = { start = { row = 0, column = 0 }, ["end"] = { row = 1, column = 0 } } } } }
      if options.metadata and options.metadata[index] then
        metadata = vim.tbl_extend("force", metadata, options.metadata[index])
      end
      source_row[index] = { id = id, target = id, text = text, source_line = index, block = id,
        position = { row = 0, column = 0 }, metadata = metadata,
        file_path = options.file_path and options.file_path[index],
        walkthrough_note = options.walkthrough and options.walkthrough[index] }
      block[index] = { id = id, text = { text }, metadata = metadata }
    end
    return { version = host.version, saved_source_digest = "saved:" .. host.version, annotation = vim.deepcopy(host.annotation),
      public_only = host.public_only, show_tests = host.show_tests, show_imports = host.show_imports, source_row = source_row,
      snapshot = { document = document, revision = host.revision, block = block } }
  end

  local rpc = require("forge.rpc")
  client:respond(rpc.review_thread_list, options.review_threads or {})
  client:handle(rpc.review_thread_update, function(request)
    local params = request.spec.params
    local action = params.action
    assert(action.kind == "append")
    request:reply({ thread_id = params.thread_id, source_scope = action.source_scope, anchor = action.anchor,
      entries = { action.entry }, archived = false })
  end)
  client:respond("thread.exchange.list", options.discussion_exchanges or {})
  client:handle("thread.open", function(request)
    host.discussion_opening = request.spec
    request:reply({ fork_session_id = request.spec.params.fork_session_id })
  end)
  client:respond("session.active.input.get", { control_revision = 0 })
  client:handle("session.active.input.apply", function(request)
    host.discussion_submission = request.spec
    request:reply({})
  end)
  if options.freshness then
    client:handle("session.active.plan.freshness", options.freshness)
  else
    client:respond("session.active.plan.freshness", { paths = {} })
  end
  client:handle("markdown.preview", function(request)
    local params = request.spec.params
    local lines, metadata
    if options.preview then lines, metadata = options.preview(params.source) end
    request:reply({ generation = params.generation, block = { id = params.id,
      text = lines or vim.split(params.source, "\n", { plain = true }), metadata = metadata or {},
    } })
  end)
  client:handle("session.active.document", function(request)
    local params = request.spec.params
    if params.operation == "plan_open" then
      host.revision = 0
      request:reply(presentation(params.document))
    elseif params.operation == "plan_action" then
      local action = params.input.action
      if action == "rename_entity" and options.rename then
        request:reply({ rename = vim.tbl_extend("force", options.rename, { expected_version = host.version }) })
      elseif action == "open" and options.open_path then
        local path = assert(options.open_path[params.input.block], "unexpected file heading")
        request:reply({ source = { path = path, line = 1, column = 0 } })
      elseif action == "jump_entity" and options.workspace_symbol then
        request:reply({ workspace_symbol = options.workspace_symbol })
      else
        assert(action == "toggle_visibility" or action == "toggle_tests" or action == "toggle_imports"
          or action == "viewed" or action == "unviewed", "unexpected plan action " .. tostring(action))
        host.actions[#host.actions + 1] = request
      end
    elseif params.operation == "plan_close" or params.operation == "plan_view" then
      request:reply({})
    else
      assert(params.operation == "plan_save_annotations", "unexpected plan document operation " .. tostring(params.operation))
      host.annotation = vim.deepcopy(params.annotation)
      host.saves = host.saves + 1
      request:reply({ saved = true })
    end
  end)
  local function hold_decision(request)
    host.requests[#host.requests + 1] = request
  end
  for _, method in ipairs({ "session.active.plan.accept", "session.active.plan.changes.request", "session.active.plan.cancel",
    "session.active.plan.check.update", "session.active.plan.entity.rename" }) do
    client:handle(method, hold_decision)
  end

  ---Opens the review through the native controller and returns `session.harness.plan_review`.
  function host.open()
    require("forge.views.plan_review.native_controller").open(host.plan)
    return assert(state.plan_review, "PlanReview did not open")
  end

  ---Answers the `index`th visibility toggle as the host would, rejecting an input captured at an
  ---older revision.
  ---@param index integer
  function host.complete_action(index)
    local pending = assert(host.actions[index], "no plan action " .. index)
    local input = pending.spec.params.input
    if input.revision ~= host.revision then
      pending:fail("plan review input revision changed")
      return
    end
    local field = ({ toggle_visibility = "public_only", toggle_tests = "show_tests", toggle_imports = "show_imports" })[input.action]
    host[field] = not host[field]
    host.revision = host.revision + 1
    local result = presentation(input.document)
    result.patch = {}
    pending:reply(result)
  end

  ---Deliver a file move in the supplied block order, retaining canonical source lines.
  function host.complete_move(index, order)
    local pending = assert(host.actions[index])
    host.revision = host.revision + 1
    local result = presentation(pending.spec.params.input.document)
    local blocks = result.snapshot.block
    result.snapshot.block = vim.tbl_map(function(row) return blocks[row] end, order)
    pending:reply(result)
  end

  ---Submits a new plan revision with `lines`, as a model revision would: the plan record gets a new
  ---review digest and the next `plan_open` presents the new lines. Saved annotations are kept, as
  ---the host keeps them on rows whose text survives.
  ---@param lines string[]
  ---@return table plan the new plan record
  function host.revise(lines)
    options.lines = lines
    host.version = host.version + 1
    host.plan = vim.tbl_extend("force", host.plan, { model_revision = host.plan.model_revision + 1,
      document_version = host.version, review_digest = "digest:" .. host.version })
    return host.plan
  end

  ---Answers the `index`th waiting decision or edit request. `failure` refuses it with that reason;
  ---otherwise an edit commits as `host.edit` does and replies with the edited plan and its review,
  ---and a decision replies with the plan.
  ---@param index integer
  ---@param failure? string
  function host.complete_request(index, failure)
    local pending = assert(host.requests[index], "no plan request " .. index)
    if failure then pending:fail(failure) return end
    local spec = pending.spec
    if spec.method == "session.active.plan.check.update" or spec.method == "session.active.plan.entity.rename" then
      pending:reply({ plan = host.edit(), review = presentation(spec.params.review.document) })
      return
    end
    pending:reply({ plan = host.plan })
  end

  ---Commits a review edit, such as a check toggle or a rename, as the host does: the plan record
  ---gets a new document version and review digest within the same model revision.
  ---@return table plan the edited plan record
  function host.edit()
    host.version = host.version + 1
    host.plan = vim.tbl_extend("force", host.plan, { document_version = host.version,
      review_digest = "digest:" .. host.version })
    return host.plan
  end


  return host
end

return plan_review_host
