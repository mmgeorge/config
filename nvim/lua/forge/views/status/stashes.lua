local M = {}
local picker = require("forge.views.picker")
local history = require("forge.status_history")

---@class ForgeStashTarget
---@field object string
---@field position integer

---@class ForgeStashEntry
---@field key string
---@field target ForgeStashTarget
---@field message string

---@class ForgeStatusStashOptions
---@field request fun(params: table, callback: fun(value: table?, failure: string?))
---@field refresh fun()
---@field redraw fun()
---@field notice fun(message: string)
---@field is_alive fun(): boolean

---@class ForgeStatusStashController
---@field refresh fun()
---@field activate fun(entry: ForgeStashEntry)
---@field new fun(window: integer)
---@field save fun(window: integer, capture: table)
---@field restore fun(entry: ForgeStashEntry, capture: table[])
---@field apply fun(entry: ForgeStashEntry, pop: boolean)
---@field drop fun(selected: ForgeStashEntry[])
---@field close fun()

local active_by_workspace = {}

---Own the active stash and fallback picker for the mounted Status view.
---@param replica ForgeStatusReplica
---@param options ForgeStatusStashOptions
---@return ForgeStatusStashController
function M.attach(replica, options)
  local context = replica.inventory and replica.inventory.context
  local workspace = type(context) == "table" and context.workspace
    or replica.workspace or replica.display_cwd or vim.fn.getcwd()
  local owner = "status-stash:" .. replica.document
  local entries, active = {}, active_by_workspace[workspace]
  local pending, refresh_pending, sequence = false, false, 0
  local replacement
  local commands = {}

  local function show_active()
    replica.active_stash = active and active.key or nil
    replica.pending_stash = active and not active.target and active.message or nil
    active_by_workspace[workspace] = active
    options.redraw()
  end

  ---@param target ForgeStashTarget
  ---@return ForgeStashEntry?
  local function resolve(target)
    local match
    for _, entry in ipairs(entries) do
      if entry.target.object == target.object then
        if entry.target.position == target.position then return entry end
        if match then return nil end
        match = entry
      end
    end
    return match
  end

  function commands.refresh()
    if refresh_pending or not options.is_alive() then return end
    refresh_pending = true
    options.request({ operation = "stash_list", document = replica.document }, function(result, failure)
      refresh_pending = false
      if failure or type(result) ~= "table" then options.notice(failure or "Missing Git stash list") return end
      if not options.is_alive() then return end
      if vim.deep_equal(replica.stash_raw, result) and not replacement then return end
      replica.stash_raw = vim.deepcopy(result)
      local used = {}
      for _, entry in ipairs(result) do
        local previous = replacement and vim.deep_equal(entry.target, replacement.target) and replacement
          or resolve(entry.target)
        if previous and not used[previous.key] then entry.key = previous.key else
          sequence = sequence + 1
          entry.key = "stash:" .. sequence
        end
        used[entry.key] = true
      end
      replacement = nil
      entries, replica.stash = result, result
      if active and active.target then active = resolve(active.target) end
      show_active()
    end)
  end

  function commands.activate(entry)
    local current = resolve(entry.target)
    if not current then options.notice("Selected stash changed. Refresh Status and select it again.") return end
    active = current
    show_active()
  end

  local function write(action, previous, take_active)
    if pending then options.notice("A stash operation is already running") return end
    if not options.is_alive() then return end
    pending = true
    options.request({ operation = "stash_write", document = replica.document, action = action }, function(result, failure)
      pending = false
      local updated = result and type(result.updated) == "table" and result.updated or nil
      if updated and previous then
        updated.key = previous.key
        replacement = updated.key and updated or nil
      end
      if updated and (take_active or active and active.key and previous and active.key == previous.key) then
        active = updated
        active_by_workspace[workspace] = active
      end
      local diagnostic = failure or result and result.diagnostic
      local removed = active and (action.pop and previous and active.key == previous.key
        or action.kind == "drop" and vim.iter(action.target):any(function(target)
          return vim.deep_equal(active.target, target)
        end))
      if result and type(diagnostic) ~= "string" and removed then
        active, active_by_workspace[workspace] = nil, nil
      end
      if type(diagnostic) == "string" then options.notice(diagnostic) end
      options.refresh()
    end)
  end

  local function save(capture, destination)
    local target = destination.target
    if target then
      local current = resolve(target)
      if not current then options.notice("Active stash changed. Select it again.") return end
      destination, target = current, current.target
    end
    write({ kind = "save", target = target, message = not target and destination.message or nil,
      capture = capture }, destination, true)
  end

  local function show_picker(window, spec)
    spec.owner = owner
    spec.placement, spec.width_ratio = "bottom", 1
    spec.host = { window_list = { window } }
    if picker.is_open(owner) then picker.update(spec) else picker.open(spec) end
  end

  local function name_stash(window, capture)
    show_picker(window, {
      title = "New stash",
      initial_input_kind = "other",
      page_list = { { id = "name", title = "Stash name", allow_input = true, input_height = 1,
        option_list = { { id = "name", label = "Stash name", input_kind = "other" } } } },
      on_confirm = function(result)
        local name = result.text and vim.trim(result.text)
        if not name or name == "" then return false end
        if name:find("%c") then options.notice("A stash name must fit on one line") return false end
        active = { message = name }
        show_active()
        if capture then save(capture, active) end
      end,
    })
  end

  function commands.new(window)
    name_stash(window)
  end

  function commands.save(window, capture)
    if active then save(capture, active) return end
    local choices = { { id = "new", label = "New stash" } }
    for _, entry in ipairs(entries) do
      choices[#choices + 1] = { id = entry.key, label = history.stash_label(entry), value = entry }
    end
    show_picker(window, {
      title = "Set active stash",
      page_list = { { id = "destination", title = "Set active stash", option_list = choices,
        search = { start_in_normal = true } } },
      on_confirm = function(result)
        local entry = result.option.value
        if not entry then name_stash(window, capture) return false end
        commands.activate(entry)
        save(capture, entry)
      end,
    })
  end

  function commands.restore(entry, capture)
    write({ kind = "restore", target = entry.target, capture = capture }, entry)
  end

  function commands.apply(entry, pop)
    write({ kind = "apply", target = entry.target, pop = pop }, entry)
  end

  function commands.drop(selected)
    local target = {}
    for _, entry in ipairs(selected) do target[#target + 1] = entry.target end
    local first = history.stash_label(selected[1])
    local prompt = #selected == 1 and { "Drop " .. first .. "?" }
      or { ("Drop %d stashes?"):format(#selected), first, history.stash_label(selected[#selected]) }
    require("forge.infra.confirm").open(prompt, function()
      write({ kind = "drop", target = target })
    end)
  end

  function commands.close()
    if picker.is_open(owner) then picker.close() end
  end

  return commands
end

return M
