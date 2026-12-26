local control_keys = require("forge.shared.keymaps").controls
local M = {}
local popup = require("forge.infra.popup_window")
local prompt = require("forge.shared.prompt")

--- Open the composer directly below the selected card or source line. A buffer-relative
--- anchor follows the parent viewport as Neovim scrolls it to reveal the insertion point.
---@class ForgeCommentComposerOptions
---@field heading? string
---@field filetype? string
---@field session_model? boolean Use the main session settings and submit on Enter.
---@field is_current? fun(): boolean
---@field replica? ForgeStatusReplica Include diff gutters in quotes selected with the gutter command.
---@field source_caption? string Captured selection shown instead of quoting the source into the draft.
---@field discussion? ForgeInlineThread
---@field discussion_quote? string[] Selected discussion text to prefill as a Markdown quote.
---@field discussion_sent? fun(sent: ForgePromptDraft, input_id: string, done: fun(failure?: string))
---@field prepare_send? fun(done: fun(failure?: string)) Capture the reviewed source before first submission.
---@field confirm? fun(draft: ForgePromptDraft, done: fun(failure?: string, keep_open?: boolean))
---@field confirm_label? string
---@field plain? boolean Edit GitHub comment text without agent prompt commands.
---@field image_document? table Owner of dropped GitHub images.
---@field initial_text? string
---@field edit? ForgePromptDraft Saved prompt text and attachments to change. Normal-mode Enter saves them.
---@field save_view? string
---@field save_action? string

---@param target ForgeCommentInputTarget
---@param question boolean
---@param save fun()
---@param harness? ForgeHarnessViewState
---@param options? ForgeCommentComposerOptions
function M.open(target, question, save, harness, options)
  options = options or {}
  local parent = target.window
  local row, indent, width, offset = target.placement()
  if not row or not indent or not width then return end
  local quoted_lines = options.discussion_quote
  if vim.api.nvim_get_mode().mode:match("^[vV\22]") then
    if not quoted_lines and not options.source_caption then
      quoted_lines = require("forge.document_selection").selection_lines(options.replica)
    end
    vim.cmd("normal! " .. vim.keycode("<Esc>"))
  end
  if target.expand() then row, indent, width, offset = target.placement() end
  local heading = options.heading or (question and "Plan question" or target.heading)
  local function popup_height()
    return math.max(1, math.min(4, vim.api.nvim_win_get_height(parent) - 4))
  end
  local function reveal(footer, row_offset)
    local parent_height = vim.api.nvim_win_get_height(parent)
    local height = popup_height()
    vim.api.nvim_win_set_cursor(parent, { footer + 1, 0 })
    vim.api.nvim_win_call(parent, function()
      vim.cmd("normal! zz")
      if parent_height - vim.fn.winline() < height + 1 + row_offset then vim.cmd("normal! zt") end
    end)
    return height
  end
  local height = reveal(row, offset or 1)
  local title = options.source_caption or (question and "Ask" or "Comment")
  local buf, win = popup.open({ parent_win = parent, bufpos = { row, 0 }, row = offset or 1, col = indent,
    width = width, height = height, filetype = options.filetype or "ForgePlanCommentInput", wrap = true, linebreak = true,
    title = options.plain and title or nil })
  if options.image_document then
    require("github.images").attach(buf, options.image_document)
  end
  local discussion = options.discussion
  if discussion and not options.heading then
    local state = require("forge.session").harness_by_id[discussion.link.fork_session_id]
    local access = state and state.session and state.session.access
    local read_only = access and access.write_access == "off" or not access and discussion.link.read_only ~= false
    title = read_only and "Read-only" or "Discussion"
  end
  local reposition
  local model = not options.plain and require("forge.shared.comment_model").attach({
    buffer = buf, window = win, parent = parent, title = title, harness = harness,
    kind = question and not options.session_model and "ask" or "main",
    discussion = discussion,
    is_current = function()
      return vim.api.nvim_win_is_valid(win) and vim.api.nvim_win_get_buf(win) == buf
        and (not options.is_current or options.is_current())
    end,
    resize = function() if reposition then reposition() end end,
  })
  reposition = function()
    if not vim.api.nvim_win_is_valid(win) then return end
    local footer, left, interior, below = target.placement()
    if footer and left and interior then
      vim.api.nvim_win_set_config(win, { relative = "win", win = parent, bufpos = { footer, 0 },
        col = left, row = below or 1, width = interior,
        height = options.session_model and popup_height() or reveal(footer, below or 1) })
      if model then model.refresh_header() end
    end
  end
  target.state.reposition_input = reposition
  vim.api.nvim_create_autocmd("WinClosed", { pattern = tostring(win), once = true, callback = function()
    if target.state.reposition_input == reposition then target.state.reposition_input = nil end
  end })
  local confirming = false
  local accepted_discussion
  local function deliver(draft, submit, prepared)
    if vim.api.nvim_get_current_win() ~= win then return end
    if options.prepare_send and not prepared and submit and (vim.trim(draft.text) ~= "" or #draft.attachments > 0) then
      if confirming then return end
      confirming = true
      vim.bo[buf].modifiable = false
      options.prepare_send(function(failure)
        confirming = false
        if not vim.api.nvim_buf_is_valid(buf) then return end
        vim.bo[buf].modifiable = true
        if failure then require("forge.infra.notifications").error(failure, heading) return end
        if not options.is_current or options.is_current() then deliver(draft, submit, true) end
      end)
      return
    end
    if discussion then
      if confirming or not accepted_discussion and not discussion.uncertain
        and vim.trim(draft.text) == "" and #draft.attachments == 0 then return end
      local tick = vim.api.nvim_buf_get_changedtick(buf)
      local function finish(failure, sent)
        confirming = false
        if failure then
          require("forge.infra.notifications").error(failure, "Forge discussion")
          return
        end
        accepted_discussion = nil
        if vim.api.nvim_win_is_valid(win) and vim.api.nvim_buf_is_valid(buf)
          and vim.api.nvim_buf_get_changedtick(buf) == tick
          and sent and sent.text == draft.text and vim.deep_equal(sent.attachments, draft.attachments) then
          popup.close(win, vim.api.nvim_get_current_win() == win)
        end
      end
      local function save(sent, input_id)
        if not options.discussion_sent then finish(nil, sent) return end
        if not sent or not input_id then finish("Harness did not identify the accepted discussion input.") return end
        accepted_discussion = { draft = sent, input_id = input_id }
        confirming = true
        options.discussion_sent(sent, input_id, function(failure) finish(failure, sent) end)
      end
      if accepted_discussion then save(accepted_discussion.draft, accepted_discussion.input_id) return end
      local selection = model.editor.target.selection_changed and prompt.selection(model.editor) or nil
      require("forge.shared.inline_thread").send(discussion, draft, function(failure, sent, input_id)
        if failure then finish(failure) else save(sent, input_id) end
      end, selection, model.editor.target.selected_provider)
      return
    end
    if vim.trim(draft.text) == "" and #draft.attachments == 0 then popup.close(win) return end
    if options.confirm and submit then
      confirming = true
      vim.bo[buf].modifiable = false
      options.confirm(draft, function(failure, keep_open)
        confirming = false
        if failure or keep_open then
          if vim.api.nvim_buf_is_valid(buf) then vim.bo[buf].modifiable = true end
          if failure then require("forge.infra.notifications").error(failure, heading) end
        elseif vim.api.nvim_win_is_valid(win) then
          popup.close(win)
        end
      end)
      return
    end
    target.state.reposition_input = nil
    if not target.append(draft.text, question and "question" or nil, heading, draft.attachments) then
      target.state.reposition_input = reposition
      return
    end
    popup.close(win)
    if submit then save() end
  end
  local function finish(submit)
    if confirming or (options.is_current and not options.is_current()) then return end
    if not model then
      deliver({ text = table.concat(vim.api.nvim_buf_get_lines(buf, 0, -1, false), "\n"), attachments = {} }, submit)
    elseif not prompt.run_command(model.editor) then
      prompt.submit(model.editor, function(draft) deliver(draft, submit) end)
    end
  end
  local function cancel() popup.close(win) end
  vim.bo[buf].buftype = "acwrite"
  vim.api.nvim_buf_set_name(buf, (options.session_model and "DiffQuestion://" or "PlanComment://") .. buf)
  vim.api.nvim_create_autocmd("BufWriteCmd", { buffer = buf, callback = function() finish(true) end })
  local confirm_label = options.confirm_label or options.plain and "Save GitHub review draft"
    or options.session_model and "Request changes" or "Save plan feedback"
  for _, key in ipairs(require("forge.shared.keymap_setup").view_keys_for(options.save_view or "plan_review", options.save_action or "save")) do
    vim.keymap.set({ "n", "i" }, key, function() finish(true) end, { buffer = buf,
      desc = discussion and "Send discussion prompt and close" or confirm_label })
  end
  local saves_on_enter = options.plain == true or options.session_model == true or options.edit ~= nil
  if discussion then
    vim.keymap.set("n", control_keys.confirm, function() prompt.run_command(model.editor) end,
      { buffer = buf, desc = "Run a discussion prompt command" })
  else
    vim.keymap.set("n", control_keys.confirm, function() finish(saves_on_enter) end, { buffer = buf,
      desc = saves_on_enter and confirm_label or "Keep draft in plan review" })
  end
  if model then
    local prompt_command = "<Plug>(ForgeReviewPromptCommand)"
    vim.keymap.set("i", prompt_command, function() prompt.run_command(model.editor) end, { buffer = buf })
    vim.keymap.set("i", control_keys.confirm, function()
      return prompt.supports_command(model.editor, vim.trim(vim.api.nvim_get_current_line())) and prompt_command or "<CR>"
    end, { buffer = buf, expr = true, desc = "Run a review prompt command or insert a newline" })
  end
  vim.keymap.set("n", control_keys.escape, cancel, { buffer = buf, desc = "Cancel draft" })
  vim.keymap.set({ "n", "i" }, control_keys.cancel, cancel, { buffer = buf, desc = "Cancel draft" })
  local initial_text = options.edit and options.edit.text or options.initial_text
  local lines = initial_text and vim.split(initial_text, "\n", { plain = true })
    or quoted_lines and require("forge.document_selection").quote_lines(quoted_lines)
  if lines then
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    if options.edit then require("forge.shared.prompt.attachment").restore(buf, options.edit.attachments) end
    vim.api.nvim_win_set_cursor(win, { vim.api.nvim_buf_line_count(buf), 0 })
  end
  vim.cmd("startinsert")
end

return M
