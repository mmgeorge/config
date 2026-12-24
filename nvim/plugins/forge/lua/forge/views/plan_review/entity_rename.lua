local M = {}

local notifications = require("forge.infra.notifications")
local popup_window = require("forge.infra.popup_window")
local perf = require("forge.infra.perf")

---@class ForgePlanRenamePreview
---@field block string
---@field row? integer
---@field column integer
---@field length integer

---@class ForgePlanRenameSelection
---@field symbol string
---@field name string
---@field expected_version integer
---@field existing_names string[] names already declared or imported in the symbol's scope
---@field preview ForgePlanRenamePreview[]

--- Retain the semantic preview until the rename submission calls its idempotent finish function.
---@param review table
---@param selection ForgePlanRenameSelection
---@param submit_rename fun(name: string, finish: fun())
function M.proposed(review, selection, submit_rename)
  local origin = popup_window.capture_origin()
  local namespace = vim.api.nvim_create_namespace("ForgePlanRename")
  local window = review.win
  local conceallevel, concealcursor = vim.wo[window].conceallevel, vim.wo[window].concealcursor
  vim.wo[window].conceallevel, vim.wo[window].concealcursor = 2, "nvic"
  local function clear()
    if vim.api.nvim_buf_is_valid(review.buf) then vim.api.nvim_buf_clear_namespace(review.buf, namespace, 0, -1) end
  end
  local finished = false
  local wipeout
  local function finish()
    if finished then return end
    finished = true
    if wipeout then pcall(vim.api.nvim_del_autocmd, wipeout) end
    clear()
    if vim.api.nvim_win_is_valid(window) then
      vim.wo[window].conceallevel, vim.wo[window].concealcursor = conceallevel, concealcursor
    end
  end
  wipeout = vim.api.nvim_create_autocmd("BufWipeout", { buffer = review.buf, once = true, callback = finish })
  local function preview(value)
    if finished then return end
    local started = perf.now()
    clear()
    if value == "" or value:find("[\r\n]") or not review.owner.has_view(window) then return end
    local sequence = review.owner.replica.sequence
    for _, edit in ipairs(selection.preview) do
      local node = sequence.node[edit.block]
      if node and (edit.row or 0) < node.entry.row_count then
        local _, source_row = sequence:position(edit.block)
        source_row = source_row + (edit.row or 0)
        -- Preview columns address canonical block text, while declaration rows render with a display indent.
        local buffer = require("forge.buffer")
        local row = buffer.physical_row(review.owner.replica, source_row)
        local column = buffer.physical_column(review.owner.replica, source_row, edit.column)
        -- A review update can remove preview text before the host validates the rename.
        local line = vim.api.nvim_buf_get_lines(review.buf, row, row + 1, false)[1]
        if line and column + edit.length <= #line then
          vim.api.nvim_buf_set_extmark(review.buf, namespace, row, column, {
            end_col = column + edit.length, hl_group = "Substitute",
            conceal = "", virt_text = { { value, "Substitute" } }, virt_text_pos = "inline", priority = 250,
          })
        end
      end
    end
    perf.event("harness", "ui.plan.rename_preview", { phase = "apply", document = review.owner.document,
      revision = selection.expected_version, count = #selection.preview, duration_ms = perf.elapsed_ms(started) })
  end
  popup_window.incremental_input({ title = "Rename symbol", default = selection.name, on_change = preview }, function(value)
    local started = perf.now()
    value = value and vim.trim(value)
    if not value or value == selection.name then finish() return end
    if value == "" or value:find("[\r\n]") then
      finish()
      notifications.error("Entity name must be a nonempty single line", "ForgePlanReview") return
    end
    if vim.tbl_contains(selection.existing_names, value) then
      finish()
      notifications.error(("`%s` already exists in this scope"):format(value), "ForgePlanReview") return
    end
    if not review.owner.has_view(window) then finish() return end
    preview(value)
    perf.event("harness", "ui.plan.rename_preview", { phase = "confirmed", document = review.owner.document,
      revision = selection.expected_version, count = #selection.preview, duration_ms = perf.elapsed_ms(started) })
    -- Keep the preview visible while the reviewer confirms the rename.
    local count = #selection.preview
    -- The name input closes from its Insert-mode submit key, and Insert mode ends only once that
    -- key returns, so the confirmation returns to the review in the mode the rename began in.
    require("forge.infra.confirm").open({
      ("Rename %s to %s in %d place%s?"):format(selection.name, value, count, count == 1 and "" or "s"),
      "Each highlighted span in the review changes.",
    }, function()
      if not review.owner.has_view(window) then finish() return end
      local submitted, failure = pcall(submit_rename, value, finish)
      if not submitted then finish() notifications.error(tostring(failure), "ForgePlanReview") end
    end, finish, { title = "Rename symbol", origin = origin })
  end)
end

return M
