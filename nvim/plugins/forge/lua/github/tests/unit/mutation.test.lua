local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local eq = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function intent()
  return {
    resource = {
      repository = { hostname = require("github.repo_cache").hostname(), owner = "owner", name = "repo" },
      kind = "pull_request", number = 7,
    },
    parent_node_id = "parent",
    mutation = { operation = "conversation_create", body = "Reply" },
  }
end

local function receipt(phase)
  return {
    version = 1, resource = intent().resource,
    capture = { actor = "viewer", operation_id = "comment", operation = "conversation_create" },
    state = { phase = phase },
  }
end

T["a submitted comment uses the host's recorded capture"] = function()
  local github = require("forge.rpc").github
  local host = mock_client.new()
  local response = mock_client.recording("github-conversation-created.json")
  local submitted = response.record.capture.submitted
  local comment = {
    resource = submitted.resource,
    parent_node_id = submitted.parent_node_id,
    mutation = submitted.mutation,
  }
  host:defer(github.review_mutate)
  local result, failure
  require("github.mutation").run(comment, function(record, diagnostic)
    result, failure = record, diagnostic
  end)
  local request = host:take(github.review_mutate)
  eq(request.spec.params, { creation = comment })
  request:reply(response)
  eq(failure, nil)
  eq(result, response.record)
  eq(#host.requests, 1)
end

T["a lost response cannot adopt an earlier comment's receipt"] = function()
  local github = require("forge.rpc").github
  local host = mock_client.new()
  host:defer(github.review_mutate)
  local result, failure
  require("github.mutation").run(intent(), function(record, diagnostic)
    result, failure = record, diagnostic
  end)
  host:take(github.review_mutate):fail("connection lost")
  eq(result, nil)
  assert(failure:find("connection lost", 1, true))
  eq(#host.requests, 1)
end

T["a prior confirmation cannot complete a new comment"] = function()
  local github = require("forge.rpc").github
  local host = mock_client.new()
  host:respond(github.review_mutate, { outcome = "recovery_required", record = receipt("confirmed") })
  local prior, failure
  require("github.mutation").run(intent(), function(_, diagnostic, retained)
    failure, prior = diagnostic, retained
  end)
  eq(prior, "previous")
  assert(failure:find("earlier", 1, true))
  eq(#host.requests, 1)
end

T["recovery choices send one decision and never replay the write"] = function()
  local github = require("forge.rpc").github
  local host = mock_client.new()
  local mutation = require("github.mutation")
  host:defer(github.recovery_resolve)
  local function resolve(phase)
    mutation.resolve(receipt(phase), function() end)
  end
  resolve("prepared")
  eq(vim.bo.filetype, "ForgeChoicePopup")
  keymap.feed("q", "x")
  eq(#host.requests, 0)
  resolve("prepared")
  keymap.feed("c", "x")
  local close = host:take(github.recovery_resolve)
  eq(close.spec.params.decision, { resolution = "not_dispatched" })
  close:reply(receipt("rejected"))
  resolve("outcome_unknown")
  eq(buffer.line(0, 3), "  [l]  Link an existing remote result")
  keymap.feed("k", "x")
  eq(#host.requests, 1)
  resolve("confirmed")
  keymap.feed("r", "x")
  local retry = host:take(github.recovery_resolve)
  eq(retry.spec.params.decision, { resolution = "retry_settlement" })
  retry:reply(receipt("confirmed"))
  eq(#host.requests, 2)
end

return T
