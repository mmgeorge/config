local M = {}
local commands = require("forge.shared.view_command_set")
local keymap_setup = require("forge.shared.keymap_setup")
local winbar = require("forge.shared.winbar")
local markdown = require("forge.render.markdown_preview")
local popup = require("forge.infra.popup_window")

local namespace = vim.api.nvim_create_namespace("ForgeReportReview")
---@type { window: integer, close_reason: 'user'|'programmatic'|nil }?
local active

---@param reason 'user'|'programmatic'
local function close(reason)
  local review = active
  if not review then return end
  active = nil
  review.close_reason = reason
  local focused_tab = vim.api.nvim_win_get_tabpage(review.window) == vim.api.nvim_get_current_tabpage()
  popup.close(review.window, focused_tab)
end

---@param request ForgeApprovalRequest
---@param host ForgeApprovalHost
---@param path string
function M.open(request, host, path)
  local target = request.targets[1]
  local parent = host.control_win or host.transcript_win
  local width = math.max(1, math.min(100, vim.api.nvim_win_get_width(parent) - 4))
  local height = math.max(1, vim.o.lines - 6)
  local buffer, window = popup.open({
    title = "Review Forge report", width = width, height = height,
    origin = popup.capture_origin(), wrap = true, linebreak = true, winfixbuf = true,
  })
  local review = { window = window }
  active = review
  local preview_id = "report-review:" .. request.request_id
  local rendered, submitting = false, false
  local function resolve(choice, complete)
    if not host.current() then return end
    host.resolve(request.request_id, { { item_id = target.target_id, choice_id = choice } }, complete)
  end
  local function decide(choice)
    if active ~= review or not host.current() or submitting then return end
    submitting = true
    resolve(choice, function(resolved)
      submitting = false
      if active == review and resolved then close("user") end
    end)
  end
  local closed = false
  local function release_review()
    if closed then return end
    closed = true
    markdown.invalidate(preview_id)
    if active == review then active = nil end
    host.closed(review.close_reason or "user")
    if not review.close_reason and not submitting then
      vim.schedule(function() resolve("cancel", function() end) end)
    end
  end
  vim.api.nvim_create_autocmd("WinClosed", {
    pattern = tostring(window), once = true, callback = release_review,
    desc = "Release the pending Forge report review when its window closes",
  })
  vim.api.nvim_create_autocmd("BufWipeout", {
    buffer = buffer, once = true, callback = function()
      release_review()
      vim.schedule(function() popup.close(window) end)
    end,
    desc = "Release the pending Forge report review when its buffer is deleted",
  })

  local group = "report_review"
  local command_set = commands.new()
  commands.register(command_set, "accept", function() if rendered then decide("allow_once") end end,
    { enabled = function() return rendered end, bind_while_disabled = true })
  commands.register(command_set, "request_changes", function() decide("deny_once") end)
  commands.register(command_set, "close", function() popup.close(window) end)
  keymap_setup.setup_view_keymaps(buffer, group, command_set)
  local function show(lines)
    vim.bo[buffer].modifiable = true
    vim.api.nvim_buf_set_lines(buffer, 0, -1, false, lines)
    vim.bo[buffer].modifiable = false
  end
  show({ "Rendering report…" })
  winbar.apply(window, path)
  markdown.request(preview_id, target.detail, require("forge.width").capture(window), function(result, failure)
    if active ~= review or not vim.api.nvim_win_is_valid(window) then return end
    if not result then
      show({ failure or "Could not render the report" })
      return
    end
    show(result.block.text)
    markdown.paint(result, buffer, namespace, 0)
    rendered = true
    winbar.apply(window, path)
  end)
end

---@return boolean
function M.is_open()
  return active ~= nil
end

function M.close()
  close("programmatic")
end

return M
