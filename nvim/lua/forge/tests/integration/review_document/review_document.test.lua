local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["reopening a PR shows Overview and preserves the review summary"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
  local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
  local repository_cache = require("github.repo_cache")
  stub(repository_cache, "enable_user_completion", function() end)
  stub(repository_cache, "ensure_metadata", function() end)
  stub(require("github.issue_index"), "ensure_repo", function() end)
  stub(require("forge.text"), "attach", function() end)
  local document = "review-mode-fixture"
  local summary = "Saved finding"
  local batched, revision = true, 0
  local metadata = { target = {}, decoration = {}, gutter = {}, fold = {}, editable_region = {} }
  mock_client.respond({
    ["github.actor.get"] = { login = "fixture" },
    ["github.review.document.open"] = { document = document, field = {} },
    ["github.review.document.header.load"] = {},
    ["github.review.document.load"] = {},
    ["github.review.document.view.set"] = vim.NIL,
    ["github.review.document.close"] = {},
    ["github.review.document.batch.begin"] = function(_, reply)
      batched = true
      reply({ mode = "batched", viewed_file = { "file.lua" },
        draft = { revision = "r1", summary = summary, comment = {} } })
    end,
    ["github.review.document.render"] = function(spec, reply)
      if spec.params.overview then batched = false end
      revision = revision + 1
      local blocks = { { id = "title", text = { "Pull request" }, metadata = metadata } }
      local fields = {}
      if batched then
        local summary_metadata = vim.deepcopy(metadata)
        summary_metadata.editable_region = { { id = "review_summary", revision = 1, sequence = 1,
          range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #summary } } } }
        blocks[#blocks + 1] = { id = "summary", text = { summary }, metadata = summary_metadata }
        fields[1] = { region = "review_summary", baseline = summary }
      end
      reply({ snapshot = { document = document, revision = revision, block = blocks },
        field = fields, comment = {}, inline_anchor = {} })
    end,
  })
  local commands = require("forge.views.commands")
  local review = require("forge.review_document")
  local pr = { number = 9, repo = "owner/project" }
  local state = commands.open_pr(pr)
  local function ready()
    return state.shown and state.view_ready and state.initial_sections_complete
      and not state.revalidating and not state.refresh_pending and not state.rendering
  end
  wait_until(ready, "PR Overview did not open")
  local buf = state.replica.buffer
  MiniTest.expect.equality(buffer.lines(buf), { "Pull request" })
  keymap.feed("or")
  wait_until(function() return state.mode == "batched" and ready() end, "PR Review did not open")
  local anchor = assert(state.replica.editable.native.anchor.review_summary)
  vim.bo[buf].modifiable = true
  vim.api.nvim_buf_set_text(buf, anchor.start.row, anchor.start.column, anchor.finish.row, anchor.finish.column,
    { "Unsaved finding", "Follow-up" })
  review.close(state)
  MiniTest.expect.equality(commands.open_pr(pr) == state, true)
  wait_until(function() return ready() and not state.overview_requested end, "PR did not return to Overview")
  MiniTest.expect.equality(state.mode, "overview")
  MiniTest.expect.equality(buffer.lines(buf), { "Pull request" })
  keymap.feed("or")
  wait_until(function() return state.mode == "batched" and ready() end, "PR Review did not resume")
  local draft = require("forge.editable").capture_draft(state.replica.editable, { review_summary = true })
  MiniTest.expect.equality(draft[1] and draft[1].text, "Unsaved finding\nFollow-up")
  MiniTest.expect.equality(state.viewed_file, { "file.lua" })
  MiniTest.expect.equality(state.draft.summary, summary)
end

--- Attaches a Review document with one published thread on the diff row, without a host.
local function review_fixture(draft)
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(require("forge.markdown_preview"), "request", function() end)
  local forge_buffer = require("forge.buffer")
  local comments = require("forge.review_comments")
  local review = require("forge.review_document")
  local request = {}
  review._set_runner_for_test(function(method, params, callback)
    request[#request + 1] = { method = method, params = params, callback = callback }
  end)
  local function metadata()
    return { target = {}, decoration = {}, visible_decoration = {}, gutter = {}, fold = {}, editable_region = {} }
  end
  local code = metadata()
  code.target = { { id = "inline:assets", range = { start = { row = 0, column = 0 }, ["end"] = { row = 1, column = 0 } } } }
  local snapshot = { document = "review-local-comments", revision = 0, block = {
    { id = "title", text = { "Original" }, metadata = metadata() },
    { id = "diff:assets", text = { "+ pub mod assets;" }, metadata = code },
  } }
  local replica = forge_buffer.open(snapshot.document, { editable = {} })
  assert(forge_buffer.apply_snapshot(replica, snapshot).kind == "Applied")
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, replica.buffer)
  local anchor = { revision = string.rep("a", 40), path = "src/assets.rs", side = "right", first_line = 44, last_line = 44 }
  local state = { active = true, shown = true, explicit_repository = true, document = snapshot.document, mode = "batched",
    window = window, replica = replica, view = { id = "local-view" }, draft = draft, notices = {} }
  state.notice = function(message) state.notices[#state.notices + 1] = message end
  comments.attach(state, { snapshot = snapshot, comment = {}, draft = draft,
    inline_anchor = { ["inline:assets"] = anchor } })
  MiniTest.finally(function()
    pcall(comments.detach, state)
    pcall(forge_buffer.close, replica)
  end)
  return state, request, anchor
end

T["review_comments"] = function()
  local review = require("forge.review_document")
  local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
  local state, request, anchor = review_fixture({ revision = "r1", summary = "", comment = {} })
  vim.api.nvim_win_set_cursor(state.window, { 2, 0 })
  assert(review.add_comment(state), "C must open the shared composer")
  local composer = vim.api.nvim_get_current_buf()
  assert(vim.bo[composer].filetype == "ForgeReviewCommentInput")
  assert(#request == 0, "opening the composer must not contact the host")
  vim.cmd("stopinsert")
  vim.api.nvim_buf_set_lines(composer, 0, -1, false, { "Draft finding" })
  keymap.invoke("<CR>", { buffer = composer })
  assert(#request == 1 and request[1].method == "github.review.document.batch.draft.apply")
  MiniTest.expect.equality(request[1].params.revision, "r1")
  MiniTest.expect.equality(request[1].params.draft.operation, "upsert")
  MiniTest.expect.equality(request[1].params.draft.text, "Draft finding")
  assert(vim.deep_equal(request[1].params.draft.anchor, anchor))
  request[1].callback(nil, "Fixture draft write failed")
  wait_until(function() return not state.draft_running end, "failed draft save did not settle")
  assert(vim.api.nvim_get_current_buf() == composer and buffer.line(composer, 1) == "Draft finding",
    "a failed draft save must keep the composer text")
  keymap.invoke("<CR>", { buffer = composer })
  request[2].callback({ outcome = "saved", comment = 3, draft = { revision = "r2", summary = "",
    comment = { { comment = 3, anchor = anchor, text = "Draft finding" } } } })
  wait_until(function() return vim.api.nvim_get_current_buf() == state.replica.buffer end,
    "successful draft save did not close the composer")
  MiniTest.expect.equality(state.draft.revision, "r2")
  assert(buffer.find_row(state.replica.buffer, "Draft finding"), "the saved draft must draw as a card")
end

T["review_save_keys_save_the_summary_locally"] = function()
  local review = require("forge.review_document")
  local state, request = review_fixture({ revision = "r1", summary = "", comment = {} })
  state.parked_review_summary = { revision = 0, text = { "Local summary" } }
  assert(review.save(state))
  MiniTest.expect.equality(#request, 1)
  MiniTest.expect.equality(request[1].method, "github.review.document.batch.draft.apply")
  MiniTest.expect.equality(request[1].params.draft, { operation = "summary", text = "Local summary" })
end

T["submitted_cards_disappear_after_confirmation"] = function()
  local state, _, anchor = review_fixture({ revision = "r1", summary = "", comment = {} })
  require("forge.review_comments").project_drafts(state, { revision = "r1", summary = "",
    comment = { { comment = 3, anchor = anchor, text = "Card body" } } })
  assert(buffer.find_row(state.replica.buffer, "Card body"))
  require("forge.review_comments").project_drafts(state, { revision = "r2", summary = "", comment = {} })
  assert(not buffer.find_row(state.replica.buffer, "Card body"), "confirmed submission must remove draft cards")
end

T["draft_card_keeps_its_width_as_the_cursor_moves"] = function()
  local state, _, anchor = review_fixture({ revision = "r1", summary = "", comment = {} })
  require("forge.review_comments").project_drafts(state, { revision = "r1", summary = "",
    comment = { { comment = 3, anchor = anchor, text = "Card body" } } })
  local before = buffer.lines(state.replica.buffer)
  local row = assert(buffer.find_row(state.replica.buffer, "Card body"))
  vim.api.nvim_win_set_cursor(state.window, { row, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = state.replica.buffer })
  vim.api.nvim_win_set_cursor(state.window, { 1, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = state.replica.buffer })
  MiniTest.expect.equality(buffer.lines(state.replica.buffer), before)
end

T["reference_titles_follow_the_cursor"] = function()
  local child = MiniTest.new_child_neovim()
  child.start()
  MiniTest.finally(function() pcall(child.stop) end)
  child.api.nvim_ui_attach(100, 20, { rgb = true })
  child.lua([[
    vim.opt.runtimepath:prepend(vim.fn.getcwd() .. "/nvim")
    local buffer = require("forge.buffer")
    local replica = buffer.open("reference-fixture", { editable = {} })
    local line = "See #4 and #7 or #99 and other/repo#4"
    local metadata = { editable_region = {}, target = {}, decoration = {}, gutter = {}, fold = {} }
    local body = vim.deepcopy(metadata)
    body.editable_region = { { id = "body", revision = 0, sequence = 0,
      range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #line } } } }
    assert(buffer.apply_snapshot(replica, { document = "reference-fixture", revision = 1, block = {
      { id = "body", text = { line }, metadata = body },
      { id = "diff", text = { "+ #4" }, metadata = metadata },
    } }).kind == "Applied")
    vim.api.nvim_win_set_buf(0, replica.buffer)
    require("forge.review_references").attach({ replica = replica }, function(number)
      return ({ [4] = "Cached issue", [7] = "Cached pull request" })[number]
    end)
    local function screen(row)
      vim.cmd("redraw!")
      local settled = false
      vim.schedule(function() settled = true end)
      assert(vim.wait(1000, function() return settled end))
      vim.cmd("redraw!")
      local screen_row = vim.fn.screenpos(vim.api.nvim_get_current_win(), row, 1).row
      local cells = {}
      for column = 1, 100 do cells[column] = vim.fn.screenstring(screen_row, column) end
      return vim.trim(table.concat(cells))
    end
    assert(screen(1) == "See #4 (Cached issue) and #7 (Cached pull request) or #99 and other/repo#4", screen(1))
    assert(screen(2) == "+ #4", screen(2))
    vim.api.nvim_win_set_cursor(0, { 1, 5 })
    vim.api.nvim_exec_autocmds("CursorMoved", { buffer = replica.buffer })
    assert(screen(1) == "See #4 and #7 (Cached pull request) or #99 and other/repo#4", screen(1))
    vim.api.nvim_win_set_cursor(0, { 1, 11 })
    vim.api.nvim_exec_autocmds("CursorMoved", { buffer = replica.buffer })
    assert(screen(1) == "See #4 (Cached issue) and #7 or #99 and other/repo#4", screen(1))
    assert(vim.api.nvim_get_current_line() == line and not vim.bo.modified)
  ]])
end

return T
