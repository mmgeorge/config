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
---@field source_caption? string Captured selection shown in the title instead of quoted into the draft.

---@param target ForgeCommentInputTarget
---@param question boolean
---@param save fun()
---@param harness? ForgeHarnessPresentationState
---@param options? ForgeCommentComposerOptions
function M.open(target, question, save, harness, options)
  options = options or {}
  local parent = target.window
  local row, indent, width, offset = target.placement()
  if not row or not indent or not width then return end
  local quote
  if vim.api.nvim_get_mode().mode:match("^[vV\22]") then
    if not options.source_caption then
      local commands = require("forge.document_commands")
      quote = commands.quote_lines(commands.selection_lines(options.replica))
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
  local buf, win = popup.open({ parent_win = parent, bufpos = { row, 0 }, row = offset or 1, col = indent,
    width = width, height = height, filetype = options.filetype or "ForgePlanCommentInput", wrap = true, linebreak = true })
  local reposition
  local model = require("forge.shared.comment_model").attach({
    buffer = buf, window = win, parent = parent, title = options.source_caption or (question and "Ask" or "Comment"), harness = harness,
    kind = question and not options.session_model and "ask" or "main",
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
      model.refresh_header()
    end
  end
  target.state.reposition_input = reposition
  vim.api.nvim_create_autocmd("WinClosed", { pattern = tostring(win), once = true, callback = function()
    if target.state.reposition_input == reposition then target.state.reposition_input = nil end
  end })
  local function finish(submit)
    if prompt.dispatch_command(model.editor) then return end
    prompt.submit(model.editor, function(draft)
      if vim.api.nvim_get_current_win() ~= win then return end
      if vim.trim(draft.text) == "" and #draft.attachments == 0 then popup.close(win) return end
      target.state.reposition_input = nil
      if not target.append(draft.text, question and "question" or nil, heading, draft.attachments) then
        target.state.reposition_input = reposition
        return
      end
      popup.close(win)
      if submit then save() end
    end)
  end
  local function cancel() popup.close(win) end
  vim.bo[buf].buftype = "acwrite"
  vim.api.nvim_buf_set_name(buf, (options.session_model and "forge://diff-question/" or "forge://plan-comment/") .. buf)
  vim.api.nvim_create_autocmd("BufWriteCmd", { buffer = buf, callback = function() finish(true) end })
  for _, key in ipairs(require("forge.shared.keymaps").view_keys_for("plan_review", "save")) do
    vim.keymap.set({ "n", "i" }, key, function() finish(true) end, { buffer = buf,
      desc = options.session_model and "Send diff question" or "Save plan feedback" })
  end
  vim.keymap.set("n", "<CR>", function() finish(options.session_model == true) end, { buffer = buf,
    desc = options.session_model and "Send diff question" or "Keep draft in plan review" })
  local prompt_command = "<Plug>(ForgeReviewPromptCommand)"
  vim.keymap.set("i", prompt_command, function() prompt.dispatch_command(model.editor) end, { buffer = buf })
  vim.keymap.set("i", "<CR>", function()
    return prompt.supports_command(model.editor, vim.trim(vim.api.nvim_get_current_line())) and prompt_command or "<CR>"
  end, { buffer = buf, expr = true, desc = "Run a review prompt command or insert a newline" })
  vim.keymap.set("n", "<Esc>", cancel, { buffer = buf, desc = "Cancel draft" })
  vim.keymap.set({ "n", "i" }, "<C-c>", cancel, { buffer = buf, desc = "Cancel draft" })
  if quote then
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, quote)
    vim.api.nvim_win_set_cursor(win, { #quote, 0 })
  end
  vim.cmd("startinsert")
end

return M
