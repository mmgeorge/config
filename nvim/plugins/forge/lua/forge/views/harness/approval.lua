local Approval = {}
local client = require("forge.client")
local rpc = require("forge.rpc")
local notifications = require("forge.infra.notifications")

local config = require("forge.infra.config")
local picker = require("forge.views.picker")
local keymap_setup = require("forge.shared.keymap_setup")
local perf = require("forge.infra.perf")
local command_detail = require("forge.views.harness.command_detail")
local check_review = require("forge.views.harness.check_review")
local report_review = require("forge.views.harness.report_review")

---@class ForgeApprovalChoice
---@field choice_id string
---@field label string

---@class ForgeApprovalItem
---@field target_id string
---@field title string
---@field detail string
---@field commands ForgeApprovalCommand[]
---@field choices ForgeApprovalChoice[]

---@class ForgeApprovalSourceRange
---@field start integer Zero-based source byte offset.
---@field end integer Exclusive source byte offset.

---@class ForgeApprovalCommand
---@field source string
---@field shell string
---@field focus_range_list ForgeApprovalSourceRange[]
---@field highlight_list {range: ForgeApprovalSourceRange, group: string, priority: integer}[]

---@class ForgeApprovalRequest
---@field request_id string
---@field execution_kind "managed"|"native_observed"
---@field reason? string
---@field deadline? {expires_at_ms: number}
---@field targets ForgeApprovalItem[]

---@class ForgeApprovalAnswer
---@field item_id string
---@field choice_id string

---@class ForgeApprovalHost
---@field owner_label? string
---@field transcript_win integer
---@field window_list? integer[]
---@field control_win? integer
---@field current fun(): boolean
---@field interrupt fun()
---@field closed fun(reason?: "user"|"programmatic")
---@field resolve fun(id: string, answer_list: ForgeApprovalAnswer[], callback: fun(resolved: boolean))

---@class ForgeApprovalSession
---@field request ForgeApprovalRequest
---@field host ForgeApprovalHost
---@field selection table<string, ForgeApprovalChoice>
---@field page_index integer
---@field submitting boolean
---@field report? boolean
---@field tab integer
---@field review table<string, ForgeCheckReview> Parsed check sections owned by this popup.

---@class ForgeApprovalPickerOption
---@field key? string
---@field value string
---@field label string
---@field cancel_request? boolean
---@field wrap_label? boolean

---@class ForgeApprovalPickerPage: ForgePickerPage
---@field target_id string
---@field title string
---@field subtitle? string
---@field content_list ForgePickerContent[]
---@field scroll_content? boolean
---@field column_headers string[]
---@field option_list ForgeApprovalPickerOption[]
---@field selected_index? integer
---@field footer string

---@class ForgeApprovalPickerSpec: ForgePickerSpec
---@field owner string
---@field action_list {key: string, modes: string[], desc: string, callback: fun()}[]
---@field host {window_list: integer[], control_win: integer}
---@field page_list ForgeApprovalPickerPage[]
---@field initial_page integer
---@field on_confirm fun(result: {page: ForgeApprovalPickerPage, option: ForgeApprovalPickerOption}): boolean
---@field on_close fun()

---@type ForgeApprovalSession?
local active = nil

---@param item ForgeApprovalItem
---@return ForgePickerContent[]
local function detail_content(item)
  if item.title == "Run command" then
    local content_list = {}
    for _, command in ipairs(item.commands) do content_list[#content_list + 1] = command_detail.format(command) end
    return content_list
  end
  return { { text = item.detail, group = "ForgePickerText", preformatted = true } }
end

---@param instance ForgeApprovalSession
---@param cancel boolean
local function submit(instance, cancel)
  if active ~= instance or not instance.host.current() or instance.submitting then return end
  local answer_list = {}
  for _, item in ipairs(instance.request.targets) do
    answer_list[#answer_list + 1] = {
      item_id = item.target_id,
      choice_id = cancel and "cancel" or instance.selection[item.target_id].choice_id,
    }
  end
  instance.submitting = true
  instance.host.resolve(instance.request.request_id, answer_list, function(resolved)
    instance.submitting = false
    if active == instance and instance.host.current() and resolved and picker.is_open("approval") then
      picker.close(true, "user")
    end
  end)
end

---@param instance ForgeApprovalSession
---@return ForgeApprovalPickerSpec
local function build_spec(instance)
  local request, host = instance.request, instance.host
  local interrupt_keys = keymap_setup.view_keys_for("harness", "cancel")
  local actions = {}
  for _, action in ipairs({ { "scroll_previous", -1 }, { "scroll_next", 1 } }) do
    actions[#actions + 1] = {
      command = action[1], modes = "i", desc = "Scroll permission details",
      callback = function() picker.scroll_content(action[2]) end,
    }
  end
  for _, key in ipairs(interrupt_keys) do
    actions[#actions + 1] = {
      key = key, modes = { "n", "i" }, interrupt = true, desc = request.execution_kind == "native_observed" and "Cancel permission request" or "Interrupt Harness task",
      callback = function()
        if active ~= instance or not host.current() then return end
        if request.execution_kind == "native_observed" then submit(instance, true)
        else picker.close(true, "user") host.interrupt() end
      end,
    }
  end
  local page_list = {}
  for _, item in ipairs(request.targets) do
      -- No decision starts selected: the popup can take focus from a composer while the user is
      -- still typing, and the host lists allow choices first, so an Enter already in flight must
      -- confirm nothing. A decision staged earlier for this target stays selected.
      local option_list, selected_index = {}, 0
      for index, choice in ipairs(item.choices) do
        option_list[#option_list + 1] = {
          key = config.options.picker.choice_keys[index], value = choice.choice_id,
          label = choice.label, wrap_label = true,
        }
        if instance.selection[item.target_id] == choice then selected_index = index end
      end
      option_list[#option_list + 1] = {
        key = config.options.picker.choice_keys[#item.choices + 1], value = "", cancel_request = true,
        label = "Cancel permission request", wrap_label = true,
      }
      local content_list = detail_content(item)
      local review = instance.review[item.target_id]
      if review then
        content_list = { { text = review.introduction, group = "ForgePickerText", preformatted = true } }
        for _, section in ipairs(review.sections) do
          option_list[#option_list + 1] = {
            value = section.id, review_section = section,
            label = (section.expanded and "▾ " or "▸ ") .. section.title,
            section = "Changes", child_content_list = section.expanded and section.content or nil,
          }
        end
      end
      if request.reason then content_list[#content_list + 1] = { text = "Reason: " .. request.reason, group = "ForgePickerText" } end
      page_list[#page_list + 1] = {
        id = item.target_id,
        title = host.owner_label and ("Review Permission · " .. host.owner_label) or "Review Permission",
        subtitle = item.title ~= "Run command" and item.title or nil,
        content_list = content_list,
        scroll_content = review == nil,
        column_headers = { "Decision" }, option_list = option_list, selected_index = selected_index,
      }
    end
  return {
    owner = "approval", action_list = actions, input_settle_ms = picker.focus_taking_settle_ms,
    deadline = request.deadline,
    host = {
      window_list = host.window_list or { host.transcript_win },
      control_win = host.control_win or host.transcript_win,
    },
    page_list = page_list, initial_page = instance.page_index,
    on_confirm = function(result)
      if active ~= instance or not host.current() or instance.submitting then return false end
      if result.option.review_section then
        result.option.review_section.expanded = not result.option.review_section.expanded
        picker.update(build_spec(instance))
        return false
      end
      if result.option.cancel_request then
        submit(instance, true)
        return false
      end
      for _, item in ipairs(request.targets) do
        if item.target_id == result.page.id then
          for _, choice in ipairs(item.choices) do
            if choice.choice_id == result.option.value then instance.selection[item.target_id] = choice end
          end
        end
      end
      for index, item in ipairs(request.targets) do
        if not instance.selection[item.target_id] then
          instance.page_index = index
          picker.update(build_spec(instance))
          return false
        end
      end
      submit(instance, false)
      return false
    end,
    ---@param reason? "user"|"programmatic"
    on_close = function(_, reason)
      if active == instance then active = nil end
      host.closed(reason)
    end,
  }
end

---@param request ForgeApprovalRequest
---@param host ForgeApprovalHost
---@param previous? ForgeApprovalSession
---@return ForgeApprovalSession?
function Approval.open(request, host, previous)
  if picker.is_open() or report_review.is_open() or not host.current() then return end
  local target = request.targets[1]
  local report_path = #request.targets == 1 and target.title:match("^Submit Forge report · (reports/.+)$")
  local instance = {
    request = request, host = host, selection = {}, page_index = 1, submitting = false, review = {},
    tab = vim.api.nvim_get_current_tabpage(),
  }
  if previous and previous.request.request_id == request.request_id then
    instance.page_index = math.min(previous.page_index, #request.targets)
    for _, item in ipairs(request.targets) do
      local staged = previous.selection[item.target_id]
      for _, choice in ipairs(item.choices) do
        if staged and choice.choice_id == staged.choice_id then instance.selection[item.target_id] = choice end
      end
    end
  end
  if report_path then
    instance.report = true
    local closed = host.closed
    host.closed = function(reason)
      if active == instance then active = nil end
      closed(reason)
    end
    active = instance
    report_review.open(request, host, report_path)
    return instance
  end
  for _, item in ipairs(request.targets) do
    if item.title == "Update project checks" then instance.review[item.target_id] = check_review.parse(item.detail) end
  end
  active = instance
  perf.trace("harness", "ui.approval.open", { request_id = request.request_id, count = #request.targets }, function()
    picker.open(build_spec(instance))
  end)
  return instance
end

---@return boolean
function Approval.is_open()
  return report_review.is_open() or picker.is_open("approval")
end

---Check whether this session's approval is on screen.
---@param state ForgeHarnessViewState
---@return boolean
function Approval.is_showing(state)
  return active ~= nil and active == state.approval_instance
end

---Close only the approval represented by this popup instance.
---@param instance? ForgeApprovalSession
function Approval.close(instance)
  if instance ~= active or not instance then return end
  if instance.report then report_review.close()
  elseif picker.is_open("approval") then picker.close() end
end

---Release an approval picker left in another tab so the new tab can present its own.
function Approval.leave_tab()
  if active and active.tab ~= vim.api.nvim_get_current_tabpage() then Approval.close(active) end
end

function Approval.remove_pending(state, approval_id)
  for index, approval in ipairs(state.approval or {}) do
    if approval.request_id == approval_id then
      table.remove(state.approval, index)
      return true
    end
  end
  return false
end

---@param state table
function Approval.reconcile(state, forget_held_popup)
  if #(state.approval or {}) == 0 then forget_held_popup(state, "approval") end
  if state.dismissed_approval_id and not vim.iter(state.approval or {}):any(function(approval)
    return approval.request_id == state.dismissed_approval_id
  end) then state.dismissed_approval_id = nil end
  local instance = state.approval_instance
  if not instance or instance.host.current() then return end
  Approval.close(instance)
  state.approval_instance = nil
end

---Show the first pending approval when its session owns the view.
---
---The view's windows may be gone, for example after `:tabclose` while the session kept its
---event subscription. Presentation then waits: the flags stay clear, so reopening the view
---presents the approval through `activate_snapshot`.
---@param reopen? boolean
---@param state ForgeHarnessViewState
function Approval.present(state, reopen, view)
  local request = state.approval and state.approval[1]
  if Approval.is_showing(state) or not request or not state.session or not view.owns_focus(state) then return end
  if not reopen and state.dismissed_approval_id == request.request_id then return end
  local id, epoch, generation = state.session.id, state.runtime_epoch, client.host_get_generation()
  local function current()
    return state.session ~= nil and state.session.id == id and state.runtime_epoch == epoch
      and client.host_get_generation() == generation
      and vim.iter(state.approval or {}):any(function(pending) return pending.request_id == request.request_id end)
  end
  local function retry()
    if current() then Approval.present(state, reopen, view) end
  end
  if view.hold_while_typing(state, "approval", retry) then return end
  if picker.is_open() then picker.when_idle(retry) return end
  local host = view.picker_host(state)
  local owner = type(request.execution_owner) == "table" and request.execution_owner or nil
  local child_id = owner and owner.agent_id ~= (state.session.primary_agent_id or (state.session.id .. ":agent:primary"))
    and owner.agent_id or nil
  local owner_label = "Session " .. (state.session.name or id)
  if child_id then
    local child = require("forge.views.harness.agent_catalog").find(state, child_id)
    local name = child and child.nickname or child_id
    local provider = request.provider
    owner_label = owner_label .. " · Agent " .. name .. (provider and (" · " .. provider) or "")
  end
  local approval_host = {
    owner_label = owner_label,
    current = current,
    interrupt = function()
      if not child_id then view.interrupt(state) end
    end,
    transcript_win = state.transcript_win,
    window_list = host.window_list,
    control_win = host.control_win,
    resolve = function(approval_id, answer_list, callback)
      if not current() then return end
      rpc.active.approval_resolve(id, {
        approval_id = approval_id,
        answer_list = answer_list,
      }, function(_, request_error)
        if request_error then
          notifications.error(request_error, "Harness approval")
          view.synchronize(nil, state)
          callback(false)
          return
        end
        callback(true)
      end)
    end,
    ---@param reason? "user"|"programmatic"
    closed = function(reason)
      local still_pending = current()
      if not still_pending then state.approval_instance = nil end
      if reason == "user" then
        -- Only the user's own close hides the approval until they reopen it.
        state.dismissed_approval_id = still_pending and request.request_id or nil
      elseif still_pending then
        -- Another picker replaced the popup, so the approval returns once no picker is open.
        vim.schedule(function()
          picker.when_idle(function() Approval.present(state, false, view) end)
        end)
      end
      view.refresh(state)
    end,
  }
  local previous = state.approval_instance
  if previous and not previous.host.current() then previous = nil end
  local opened, instance = pcall(Approval.open, request, approval_host, previous)
  if not opened then
    notifications.error("Cannot show the Harness approval: " .. tostring(instance), "Harness approval")
    return
  end
  if not instance then return end
  state.approval_instance = instance
  state.dismissed_approval_id = nil
end

return Approval
