local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })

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

T["review_comments"] = function()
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
  assert(forge_buffer.apply_snapshot(replica, snapshot).kind == "Applied")
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, replica.buffer)
  local state = { active = true, shown = true, explicit_repository = true, document = snapshot.document,
    window = window, replica = replica, view = { id = "local-view" },
    notice = function(message) error(message) end }
  local anchor = { revision = string.rep("a", 40), path = "src/assets.rs", side = "right", first_line = 44, last_line = 44 }
  comments.attach(state, { snapshot = snapshot, comment = {}, inline_anchor = { ["inline:assets"] = anchor } })
  vim.api.nvim_win_set_cursor(window, { 2, 0 })
  assert(review.add_comment(state), "inline comment creation must use the local renderer")
  vim.wait(20, function() return false end, 5)
  vim.cmd("stopinsert")
  assert(#request == 0, "creation must not send a host request")
  local region = state.comment_focus.region
  local bounds = replica.editable.native.anchor[region]
  assert(bounds and editable.capture_draft(replica.editable)[1].text == "")
  vim.api.nvim_buf_set_text(replica.buffer, bounds.start.row, 0, bounds.finish.row, bounds.finish.column,
    { "Sp", "second line αβ", "" })
  vim.api.nvim_buf_set_text(replica.buffer, 0, 0, 0, 8, { "Unsaved title" })
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = replica.buffer })
  assert(#request == 0, "collapse must not send a host request")
  assert(buffer.line(replica.buffer, 1) == "Unsaved title",
    "comment transitions must preserve other unsaved fields")
  local range = state.local_comment_view.range_list[1]
  vim.api.nvim_win_set_cursor(window, { range.first_row + 2, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = replica.buffer })
  review.sync_comment_focus(state)
  assert(#request == 0 and state.comment_focus.region == region, "re-entry must focus the same local draft")
  assert(review.save_comment(state, "save"))
  assert(#request == 1 and request[1].method == "github.review.document.comment")
  assert(request[1].params.command.operation == "save_draft")
  assert(#request[1].params.capture == 1 and request[1].params.capture[1].region == region)
  assert(request[1].params.capture[1].text == "Sp\nsecond line αβ\n")
  assert(vim.deep_equal(request[1].params.draft_comment[1].anchor, anchor))
  assert(replica.editable.region.title.pending, "comment save must leave the title unsent")
  bounds = replica.editable.native.anchor[region]
  vim.api.nvim_buf_set_text(replica.buffer, bounds.start.row, 2, bounds.start.row, 2, { " newer" })
  assert(request[1].params.capture[1].text == "Sp\nsecond line αβ\n", "newer typing must not change a submitted capture")
  assert(editable.capture_draft(replica.editable)[1].text == "Sp newer\nsecond line αβ\n")
  assert(not review.save_comment(state, "delete"), "an in-flight creation must retain its draft identity")
  request[1].callback({ snapshot = { document = snapshot.document, comment = 1, region = region,
    revision = 1, sequence = request[1].params.capture[1].sequence,
    text = request[1].params.capture[1].text, baseline = request[1].params.capture[1].text,
    anchor = anchor, viewer_did_author = true, dirty = false } })
  wait_until(function() return not state.comment_running end, "comment save completion did not settle")
  assert(replica.editable.region[region].revision == 1 and replica.editable.region[region].pending,
    "save completion must adopt the accepted revision and retain newer typing")
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = replica.buffer })
  assert(not replica.editable.native.anchor[region], "accepted compact comments must not leave editable box rows")
  vim.api.nvim_win_set_cursor(window, { replica.physical_row(1) + 1, 0 })
  assert(review.add_comment(state))
  vim.wait(20, function() return false end, 5)
  vim.cmd("stopinsert")
  local discarded = state.comment_focus.region
  assert(review.save_comment(state, "delete"), "unsaved local comments must delete locally")
  assert(#request == 1 and not state.comment_by_region[discarded] and not replica.editable.region[discarded],
    "local deletion must release the draft without a host request")
  vim.api.nvim_win_set_cursor(window, { replica.physical_row(1) + 1, 0 })
  assert(review.add_comment(state))
  vim.wait(20, function() return false end, 5)
  vim.cmd("stopinsert")
  local empty = state.comment_focus.region
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = replica.buffer })
  assert(not state.comment_by_region[empty] and not replica.editable.region[empty],
    "abandoned empty drafts must not leave a body queued for submission")
  assert(#request == 1)
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
  assert(review.add_comment(state), "conversation drafts must create locally")
  vim.wait(20, function() return false end, 5)
  vim.cmd("stopinsert")
  assert(state.comment_focus.local_draft and not state.comment_focus.anchor)
  assert(#request == 1, "conversation creation must not contact Rust")
  assert(review.save_comment(state, "delete"))
  local parent = state.comment_by_region[region]
  state.comment_focus = parent
  state.mode = "overview"
  assert(review.reply_comment(state), "reply drafts must create locally")
  vim.wait(20, function() return false end, 5)
  vim.cmd("stopinsert")
  local reply = state.comment_focus
  assert(reply.reply_to == parent.comment and vim.deep_equal(reply.anchor, parent.anchor))
  state.comment_focus = parent
  assert(review.reply_comment(state) and state.comment_focus == reply, "repeated reply creation must reuse one draft")
  assert(#request == 1, "reply creation and re-entry must not contact Rust")
  state.comment_focus = reply
  assert(review.save_comment(state, "delete"))
  state.mode = "batched"
  local parent_range = assert(vim.iter(state.local_comment_view.range_list):find(function(item)
    return item.annotation.id == parent.region
  end))
  local mark = vim.api.nvim_buf_get_extmark_by_id(replica.buffer, state.local_comment_view.namespace, parent_range.header_mark, {})
  vim.api.nvim_win_set_cursor(window, { mark[1] + 1, 0 })
  assert(review.add_comment(state), "the batched comment action must reply to the selected GitHub thread")
  local composer = vim.api.nvim_get_current_buf()
  assert(vim.bo[composer].filetype == "ForgeReviewCommentInput")
  assert(#request == 1, "opening the composer must leave the draft local")
  local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
  local body = "Reply from the shared composer"
  vim.cmd("stopinsert")
  vim.api.nvim_buf_set_lines(composer, 0, -1, false, { body })
  keymap.invoke("<CR>", { buffer = composer })
  assert(request[2].params.capture[1].text == body)
  local draft = request[2].params.draft_comment[1]
  assert(draft.reply_to == parent.comment and vim.deep_equal(draft.anchor, parent.anchor))
  request[2].callback({ draft_write_failure = "Fixture draft write failed", snapshot = { revision = 1 } })
  wait_until(function() return not state.comment_running end, "failed reply save did not settle")
  assert(vim.api.nvim_get_current_buf() == composer and buffer.line(composer, 1) == body)
  keymap.invoke("<CR>", { buffer = composer })
  assert(request[3].params.draft_comment[1].region == draft.region)
  assert(request[3].params.capture[1].base == 1)
  request[3].callback({ snapshot = { comment = 2, region = draft.region, revision = 2,
    text = body, anchor = draft.anchor, reply_to = draft.reply_to, local_draft = true, viewer_did_author = true } })
  wait_until(function() return vim.api.nvim_get_current_buf() == replica.buffer end, "successful reply save did not close the composer")
  assert(buffer.find_row(replica.buffer, body))
  comments.detach(state)
  forge_buffer.close(replica)
end

return T
