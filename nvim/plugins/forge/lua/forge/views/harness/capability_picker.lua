local rpc = require("forge.rpc")
local notifications = require("forge.infra.notifications")
local picker = require("forge.views.picker")

local M = {}

local restrictions = {
  permission_callbacks_only = "permission callbacks only",
  attributed_calls_only = "identified child calls only",
  unconfined_reads = "read scopes lack OS enforcement",
  unstructured_diffs = "some edits lack structured diffs",
  enterprise_terminal_policy = "enterprise policy can bypass approval prompts",
  inherited_skills = "project skills remain available",
  checkpoint_required = "checkpoint required",
  settled_only = "invocation must be idle",
  custom_role_files = "custom role files only",
  role_metadata = "depends on the provider’s role definitions",
  after_compaction = "requires a checkpoint after compaction",
}

local methods = {
  native = "Native",
  file_scan = "File scan",
  temporary_configuration = "Private configuration",
  event_correlation = "Event correlation",
  transcript_replay = "Transcript replay",
  forge = "Forge",
}

local unavailable = { unsupported = "Unsupported", disabled = "Disabled" }

local workaround_method = {
  file_scan = true,
  temporary_configuration = true,
  event_correlation = true,
  transcript_replay = true,
}

local timing = {
  immediate = "Immediate",
  next_turn = "Next turn",
  idle = "When idle",
  reopen_session = "Reopen session",
  restart_process = "Restart provider process",
  restart_host = "Restart Forge host",
  unsupported = "Unsupported",
}

---@class ForgeCapabilityRow
---@field id string
---@field label string
---@field group string
---@field implementation string
---@field method? string
---@field unavailable? "unsupported"|"disabled"
---@field application string
---@field required boolean
---@field reason string
---@field workaround? string
---@field support "supported"|"unsupported"|{limited:{restrictions:string[]}}

---@class ForgeCapabilityMenu
---@field label string
---@field provider string
---@field provider_version? string
---@field transport? string
---@field source "registration"|"binding"
---@field revision integer
---@field effective_revision integer
---@field notice string[]
---@field capability ForgeCapabilityRow[]

---@param row ForgeCapabilityRow
local function operation(row)
  local owner = row.implementation == "forge" and "Forge" or "Provider"
  local status = "✓ Supported"
  local method = owner
  local detail = { row.reason }
  local limits = {}
  if row.support == "unsupported" then
    status = "─ " .. (unavailable[row.unavailable] or "Unsupported")
  else
    method = methods[row.method] or owner
    if row.id == "main_tool_isolation" and row.method == "forge" then method = "Forge emulation" end
    if workaround_method[row.method] then
      status = "◐ Workaround"
    end
    if type(row.support) == "table" then
      status = "◐ Limited"
      for _, code in ipairs(row.support.limited.restrictions) do
        limits[#limits + 1] = restrictions[code] or code:gsub("_", " ")
      end
    end
    method = method .. " · " .. (timing[row.application] or row.application)
  end
  if row.required then method = method .. " · Required" end
  if #limits > 0 then detail[#detail + 1] = "Limits · " .. table.concat(limits, " · ") end
  table.insert(detail, 1, method)
  return {
    id = row.id, label = row.label, section = row.group,
    columns = { row.label, status },
    description = table.concat(detail, "\n"),
    description_note = row.workaround,
  }
end

---@param manifest ForgeCapabilityMenu
---@return ForgePickerPage
local function report(manifest)
  local header = { manifest.label }
  if type(manifest.provider_version) == "string" then header[#header + 1] = manifest.provider_version end
  if type(manifest.transport) == "string" then header[#header + 1] = manifest.transport end
  if manifest.source == "registration" then header[#header + 1] = "Provider defaults"
  elseif manifest.source == "binding" then header[#header + 1] = "Current session" end
  header[#header + 1] = ("Schema %d · Support revision %d"):format(manifest.revision, manifest.effective_revision)
  local rows, groups, order = {}, {}, {}
  for _, row in ipairs(manifest.capability) do
    if not groups[row.group] then
      order[#order + 1] = row.group
      groups[row.group] = {}
    end
    table.insert(groups[row.group], operation(row))
  end
  for _, group in ipairs(order) do vim.list_extend(rows, groups[group]) end
  for index, notice in ipairs(manifest.notice) do
    rows[#rows + 1] = {
      id = "notice-" .. index, section = "Notices", label = "Resource unavailable",
      columns = { "Resource unavailable", "─ Unavailable" }, description = notice,
    }
  end
  return {
    id = "capabilities", title = "Capabilities", inspect_only = true, wrap_selection = false,
    subtitle = table.concat(header, " · "), option_list = rows,
    field_details_pane = true, flexible_column = 1, wrap_column = 1, empty_text = "No capabilities reported.",
  }
end

---Fetch only when entering the page. Picking another row reuses the same snapshot.
---@param state ForgeHarnessPresentationState
---@param current fun(): boolean
---@param changed fun()
function M.new(state, current, changed)
  local session = assert(state.session)
  local session_id, provider = session.id, session.provider
  local generation, visible = 0, false
  ---@type ForgePickerPage
  local page = {
    id = "capabilities", title = "Capabilities", inspect_only = true, option_list = {}, empty_text = "",
  }
  local controller = {}

  function controller.page() return page end

  ---@param context ForgePickerSelectionContext
  function controller.on_change(context)
    local selected = context.page.id == page.id
    if selected == visible then return end
    visible = selected
    generation = generation + 1
    if not visible then return end
    local request, epoch = generation, state.runtime_epoch
    local function active()
      return request == generation and current() and epoch == state.runtime_epoch
        and state.session and state.session.id == session_id
        and state.session.provider == provider and not state.switching_provider
    end
    local pending = true
    vim.defer_fn(function()
      if pending and active() and vim.tbl_isempty(page.option_list or {}) then
        page.empty_text = "Loading capabilities…"
        changed()
      end
    end, 100)
    rpc.active.provider_capabilities_get(session_id, {}, vim.schedule_wrap(function(manifest, failure)
      pending = false
      if not active() then return end
      if failure or not manifest or manifest.provider ~= provider then
        local message = failure or "The provider changed. Reopen the session settings."
        page = {
          id = "capabilities", title = "Capabilities", inspect_only = true,
          option_list = {}, empty_text = message,
        }
        notifications.error(message, "Harness capabilities")
      else
        page = report(manifest)
      end
      changed()
    end))
  end

  return controller
end

---@param host table
---@param state ForgeHarnessPresentationState
function M.open(host, state)
  local disposed = false
  local controller
  local function spec()
    return {
      owner = "harness-capabilities", host = host, page_list = { controller.page() },
      on_change = controller.on_change, on_dispose = function() disposed = true end,
    }
  end
  controller = M.new(state, function() return not disposed end, function() picker.update(spec()) end)
  picker.open(spec())
end

return M
