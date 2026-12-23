local InputPicker = require("forge.shared.input_picker")
local rpc = require("forge.rpc")
local M = {}
local pending_changes
local submit_changes

---@class GithubProjectRow
---@field id string
---@field text string
---@field column integer
---@field dirty boolean

---@class GithubProjectState
---@field content_id? string
---@field list ForgeGithubProject[]
---@field membership table<string, boolean> Desired membership for changed projects only.
---@field values table<string, string|string[]> An empty string or list stages a clear.
---@field redraw fun()
---@field loading? table
---@field picker? ForgeInputPicker
---@field failure? string
---@field uncertain? GithubProjectEdit

---@class GithubProjectEdit
---@field change ForgeGithubProjectChange
---@field baseline? string|string[]

---@class GithubProjectDocument : GithubFieldDocument
---@field projects? GithubProjectState

---@class GithubProjectSelection
---@field field? string A single project input.
---@field membership? table<string, boolean> Projects toggled by this picker only.

local function field_id(project, field)
  return "project:" .. project.id .. ":" .. field.id
end

local function assigned(state, project)
  local pending = state.membership[project.id]
  if pending ~= nil then return pending end
  return project.item_id ~= nil
end

local function one_line(text)
  return (text:gsub("[\r\n\t]+", " "))
end

-- GitHub may return selected IDs in a different order than the options.
local function changed(field, value, previous)
  previous = previous or field.value
  if field.kind == "number" and tonumber(value) and tonumber(previous) then
    return tonumber(value) ~= tonumber(previous)
  end
  if field.kind ~= "multi_select" then return value ~= (previous or "") end
  previous = previous or {}
  if #previous ~= #value then return true end
  local selected = {}
  for _, id in ipairs(previous) do selected[id] = true end
  for _, id in ipairs(value) do
    if not selected[id] then return true end
  end
  return false
end

local function same_value(field, left, right)
  if left == nil or right == nil then return left == right end
  return not changed(field, left, right)
end

local function project_change(document, edit, mode, finish)
  rpc.github.issue_document({
    operation = "project_change", repository = document.repository, number = document.number,
    change = edit.change, baseline = edit.baseline, mode = mode,
  }, finish)
end

local function confirm_edit(state, edit, item_id)
  local change = edit.change
  for _, project in ipairs(state.list) do
    if project.id == change.project_id then
      if change.field_id then
        for _, field in ipairs(project.fields) do
          if field.id == change.field_id then
            local id = field_id(project, field)
            field.value = change.value
            local desired = change.value or (field.kind == "multi_select" and {} or "")
            if same_value(field, state.values[id], desired) then state.values[id] = nil end
            return
          end
        end
      else
        local added = change.action == "add"
        if state.membership[project.id] == added then state.membership[project.id] = nil end
        project.item_id = added and item_id or nil
        if not added then
          for _, field in ipairs(project.fields) do field.value = nil end
        end
        return
      end
    end
  end
end

local function confirms_item(result, change)
  return type(result) == "table" and type(result.item_id) == "string" and result.item_id ~= ""
    and (change.item_id == nil or change.item_id == result.item_id)
end

local function reconcile_edit(document, state, current, finish)
  local edit = state.uncertain
  project_change(document, edit, "reconcile", function(result, failure, details)
    if not current() then return end
    local code = details and details.code
    if code == "project_change_unchanged" then
      state.uncertain = nil
      return finish()
    end
    if code == "project_change_conflict" then state.uncertain = nil end
    if failure or not confirms_item(result, edit.change) then
      return finish(failure or "GitHub did not confirm the project item.")
    end
    state.uncertain = nil
    confirm_edit(state, edit, result.item_id)
    finish()
  end)
end

local function project_choices(state)
  local items, selected = {}, {}
  for _, project in ipairs(state.list) do
    items[#items + 1] = { value = project.id, label = one_line(project.title) }
    if assigned(state, project) then selected[#selected + 1] = project.id end
  end
  return items, selected
end

-- Rebase only explicit edits. Never turn a remote removal into an implicit add
-- or apply an edit to a replacement item after a refresh.
local function merge(state, result)
  if state.content_id and state.content_id ~= result.content_id then return false end
  local membership, values, previous = {}, {}, {}
  local missing = vim.tbl_extend("force", state.membership, state.values)
  for _, project in ipairs(state.list) do previous[project.id] = project end
  for _, project in ipairs(result.projects) do
    local old = previous[project.id]
    local wanted = state.membership[project.id]
    missing[project.id] = nil
    if wanted ~= nil and wanted ~= (project.item_id ~= nil) then
      if not wanted and old.item_id ~= project.item_id then return false end
      membership[project.id] = wanted
    end
    for _, field in ipairs(project.fields) do
      local id = field_id(project, field)
      missing[id] = nil
      if state.values[id] and (type(state.values[id]) == "table") ~= (field.kind == "multi_select") then
        return false
      end
      if state.values[id] then
        if old.item_id and old.item_id ~= project.item_id then return false end
        if changed(field, state.values[id]) then
          local baseline
          for _, previous_field in ipairs(old.fields) do
            if previous_field.id == field.id then baseline = previous_field break end
          end
          if not baseline or baseline.kind ~= field.kind or not same_value(field, field.value, baseline.value) then
            return false
          end
          values[id] = state.values[id]
        end
      end
    end
  end
  if next(missing) then return false end
  state.list, state.content_id = result.projects, result.content_id
  state.membership, state.values = membership, values
  return true
end

---@param document GithubProjectDocument
---@param redraw fun()
function M.load(document, redraw)
  local state = document.projects or { list = {}, membership = {}, values = {} }
  document.projects, state.redraw = state, redraw
  if not document.repository or not document.number or document.project_saving then return end
  local request = { operation = "projects", repository = document.repository, number = document.number }
  state.loading = request
  local function current()
    return document.active and document.projects == state and state.loading == request
  end
  local function receive(result, failure)
    if not current() then return end
    state.loading = nil
    if failure or type(result) ~= "table" or not result.content_id or type(result.projects) ~= "table" then
      state.failure = failure or "Missing GitHub projects"
    elseif not merge(state, result) then
      state.failure = "Project targets changed. Review or discard local edits and refresh."
    else
      state.failure = nil
    end
    if state.failure then document.notice(state.failure) end
    local picker = state.picker
    state.picker = nil
    if picker and vim.api.nvim_win_is_valid(picker.window) then
      local items, selected = project_choices(state)
      for _, id in ipairs(selected) do picker.selection[id] = true end
      picker:set_items(items, state.failure and "Could not load projects" or nil)
    end
    redraw()
  end
  if state.uncertain then
    reconcile_edit(document, state, current, function(failure)
      if failure then return receive(nil, failure) end
      rpc.github.issue_document(request, receive)
    end)
  else
    rpc.github.issue_document(request, receive)
  end
end

local function row(id, label, value, dirty)
  local prefix = one_line(label) .. ":"
  prefix = prefix .. string.rep(" ", math.max(1, 13 - vim.fn.strdisplaywidth(prefix)))
  return { id = id, text = prefix .. one_line(value), column = #prefix, dirty = dirty }
end

---@param document GithubProjectDocument
---@return GithubProjectRow[]
function M.rows(document)
  local state = document.projects
  if not state and document.item and document.item.metadata then
    return { row("projects", "Projects", table.concat(document.item.metadata.project_titles or {}, ", "), false) }
  end
  local titles, projects = {}, {}
  for _, project in ipairs(state and state.list or {}) do
    if assigned(state, project) then
      titles[#titles + 1] = project.title
      projects[#projects + 1] = project
    end
  end
  local dirty = state ~= nil and next(state.membership) ~= nil
  local rows = { row("projects", "Projects", table.concat(titles, ", "), dirty) }
  for _, project in ipairs(projects) do
    local prefix = #projects > 1 and ("  " .. project.title .. " / ") or "  "
    for _, field in ipairs(project.fields) do
      local id = field_id(project, field)
      local value = state.values[id] or field.value or (field.kind == "multi_select" and {} or "")
      local names = {}
      for _, option in ipairs(field.options or {}) do names[option.id] = option.name end
      if type(value) == "table" then
        local labels = {}
        for _, selected in ipairs(value) do
          labels[#labels + 1] = names[selected] or selected
        end
        value = table.concat(labels, ", ")
      else
        value = names[value] or value
      end
      rows[#rows + 1] = row(id, prefix .. field.name, value, state.values[id] ~= nil)
    end
  end
  return rows
end

local function select_projects(state, values)
  local selected, toggled = {}, {}
  for _, id in ipairs(values) do selected[id] = true end
  for _, project in ipairs(state.list) do
    local wanted = selected[project.id] == true
    if wanted ~= assigned(state, project) then
      if wanted == (project.item_id ~= nil) then
        state.membership[project.id] = nil
      else
        state.membership[project.id] = wanted
        toggled[project.id] = true
      end
      if not wanted then
        for _, field in ipairs(project.fields) do state.values[field_id(project, field)] = nil end
      end
    end
  end
  return toggled
end

local function field_options(field, current)
  local multi = field.kind == "multi_select"
  if not multi and field.kind ~= "single_select" and field.kind ~= "iteration" then
    return { subtype = "text", multiline = field.kind == "text",
      title = "Edit " .. one_line(field.name), selected = { current } }
  end
  local items = multi and {} or { { value = "", label = "No " .. one_line(field.name) } }
  local known = {}
  for _, option in ipairs(field.options or {}) do
    known[option.id] = true
    items[#items + 1] = { value = option.id, label = one_line(option.name) }
  end
  if multi then
    for _, id in ipairs(current) do
      if not known[id] then items[#items + 1] = { value = id, label = id } end
    end
  end
  return { subtype = multi and "multi_select" or "single_select", title = "Select " .. one_line(field.name),
    selected = multi and current or { current }, items = items }
end

---@param document GithubProjectDocument
---@param id string
---@param position {row: integer, column: integer}
---@param can_apply fun(): boolean
---@return boolean
function M.pick(document, id, position, can_apply)
  local state, repository = document.projects, document.repository
  if not state or not repository or not document.active then return false end
  if not state.content_id and not state.loading then
    document.notice(state.failure or "Refresh to load projects.")
    return true
  end
  local options, field
  if id == "projects" then
    local items, selected = project_choices(state)
    options = { subtype = "multi_select", title = "Select projects", items = items, selected = selected,
      pending = not state.content_id }
  else
    for _, project in ipairs(state.list) do
      if assigned(state, project) then
        for _, candidate in ipairs(project.fields) do
          if field_id(project, candidate) == id then field = candidate break end
        end
      end
    end
    if not field then return false end
    local current = state.values[id] or field.value or (field.kind == "multi_select" and {} or "")
    options = field_options(field, current)
  end
  local window, buffer = vim.api.nvim_get_current_win(), vim.api.nvim_get_current_buf()
  local list = state.content_id and state.list
  options.position = position
  options.pin_scope = "github/" .. table.concat({ repository.hostname, repository.owner, repository.name }, "/"):lower()
    .. "/" .. id
  options.apply = function(values)
    if not document.active or document.projects ~= state then return end
    if not state.content_id or list and state.list ~= list
      or vim.api.nvim_get_current_win() ~= window or vim.api.nvim_get_current_buf() ~= buffer then
      document.notice("Projects changed. Open the picker again.")
      return
    end
    if not can_apply() then return end
    local selection
    if field then
      local value = field.kind == "multi_select" and values or values[1]
      if not changed(field, value, state.values[id]) then return end
      state.values[id] = changed(field, value) and value or nil
      if state.values[id] then selection = { field = id } end
    else
      local toggled = select_projects(state, values)
      if next(toggled) then selection = { membership = toggled } end
    end
    state.redraw()
    if selection then M.save(document, nil, selection) end
  end
  local picker = InputPicker.open(options)
  if options.pending then state.picker = picker end
  return true
end

---@param document GithubProjectDocument
---@return boolean
function M.dirty(document)
  local state = document.projects
  return state ~= nil and (state.uncertain ~= nil or next(state.membership) ~= nil or next(state.values) ~= nil)
end

---@param document GithubProjectDocument
---@return boolean
function M.discard(document)
  local state = document.projects
  if not state then return true end
  if document.project_saving then return false end
  state.membership, state.values = {}, {}
  state.redraw()
  return true
end

---@param document GithubProjectDocument
---@param done? fun(success:boolean)
---@param selection? GithubProjectSelection Omit on explicit sync to retry every pending change.
function M.save(document, done, selection)
  done = done or function() end
  local state = document.projects
  if not state or not M.dirty(document) then return done(true) end
  if document.project_saving or not document.active then return done(false) end
  if state.uncertain and selection then return done(false) end
  if state.failure and not state.uncertain then
    document.notice(state.failure)
    return done(false)
  end
  document.project_saving, state.loading = true, nil
  local function current()
    return document.active and document.projects == state
  end
  local function finish(failure)
    document.project_saving = nil
    if failure and failure:find("INSUFFICIENT_SCOPES", 1, true) then
      failure = "Project changes remain local. Grant project access with gh auth refresh -h "
        .. document.repository.hostname .. " -s project"
    end
    if failure then document.notice(failure) end
    state.redraw()
    done(failure == nil)
  end
  local function save_pending()
    local changes = pending_changes(state, selection)
    submit_changes(document, state, changes, current, finish)
  end
  if not state.uncertain then return save_pending() end
  reconcile_edit(document, state, current, function(failure)
    state.failure = failure
    if failure then return finish(failure) end
    save_pending()
  end)
end

pending_changes = function(state, selection)
  local changes = {}
  for _, project in ipairs(state.list) do
    local wanted = state.membership[project.id]
    if wanted ~= nil and (not selection or selection.membership and selection.membership[project.id]) then
      changes[#changes + 1] = { project = project, action = wanted and "add" or "remove" }
    end
    for _, field in ipairs(project.fields) do
      local id = field_id(project, field)
      local value = state.values[id]
      if value and (not selection or selection.field == id) then
        changes[#changes + 1] = { project = project, field = field, action = #value == 0 and "clear" or "set",
          value = #value > 0 and value or nil }
      end
    end
  end
  return changes
end

submit_changes = function(document, state, changes, current, finish)
  -- Each confirmed add supplies the item identity for its following field writes.
  -- Advance just that baseline so retries skip every confirmed step.
  local function submit(index)
    local step = changes[index]
    if not step then return finish() end
    local project, field = step.project, step.field
    if field and not project.item_id then
      return finish("Save the document to retry adding the project before updating its fields.")
    end
    ---@type ForgeGithubProjectChange
    local change = { action = step.action, content_id = state.content_id, project_id = project.id,
      item_id = project.item_id, field_id = field and field.id, kind = field and field.kind, value = step.value }
    local edit = { change = change, baseline = field and field.value }
    project_change(document, edit, "apply", function(result, failure, details)
      if not current() then return end
      if failure or not confirms_item(result, change) then
        local code = details and details.code
        if code == "project_change_conflict" then
          state.failure = failure
        elseif code ~= "project_change_not_started" then
          state.uncertain = edit
        end
        return finish(failure or "GitHub did not confirm the project item.")
      end
      confirm_edit(state, edit, result.item_id)
      submit(index + 1)
    end)
  end
  submit(1)
end

return M
