local datetime = require("forge.integrations.datetime")
local markers = require("forge.views.picker.markers")
local notices = require("forge.infra.notifications")
local picker = require("forge.views.picker")
local repo_cache = require("github.repo_cache")
local rpc = require("forge.rpc")
local subject = require("github.subject")

local M = {}
local owner = "github-notifications"
local kinds = { Issue = "issue", PullRequest = "pr" }
local reasons = {
  assign = "Assigned", author = "Author", comment = "Comment", mention = "Mentioned",
  review_requested = "Review requested", team_mention = "Team mention", state_change = "State change",
  manual = "Subscribed", subscribed = "Watching", ci_activity = "CI activity",
}

---@class GithubNotificationEntry
---@field record ForgeGithubNotificationRecord
---@field item GithubSubject
---@field marker string
---@field pinned boolean
---@field unread boolean
---@field comments? string
---@field columns? string[] Current picker row, replaced when sorting or filtering the inbox.
---@field busy? boolean
---@field unsubscribed? boolean

---@param record ForgeGithubNotificationRecord
---@param repo string
---@return GithubNotificationEntry?
local function entry_for(record, repo)
  local kind = kinds[record.kind]
  if not kind or type(record.number) ~= "number" then return end
  local identity = record.repository.hostname .. "/" .. repo:lower() .. ":" .. record.id
  local path = markers.path(owner, identity)
  local item = {
    kind = kind, number = record.number, repo = repo, title = record.title, updated_at = record.updated_at,
    url = record.browser_url,
  }
  return {
    record = record, item = item, marker = path,
    pinned = vim.fn.filereadable(path .. ".pinned") == 1,
    unread = record.unread or vim.fn.filereadable(path .. ".unread") == 1,
  }
end

---@param entry GithubNotificationEntry
local function option(entry)
  local record = entry.record
  local title = vim.fn.strtrans(record.title)
  local reason = reasons[record.reason] or vim.fn.strtrans(record.reason:gsub("_", " "))
  if entry.unsubscribed then reason = reason .. " · Unsubscribed" end
  local columns = { entry.unread and "●" or "○", datetime.relative(record.updated_at),
    "#" .. record.number, title, reason, entry.comments or "…" }
  entry.columns = columns
  return {
    id = record.id, label = title, pinned = entry.pinned, columns = columns,
    search_text = table.concat({ columns[3], title, reason }, " "),
    column_segments = { [2] = { { columns[2], "ForgeStatusDate" } } },
  }
end

local function before(left, right)
  if left.pinned ~= right.pinned then return left.pinned end
  if left.record.updated_at ~= right.record.updated_at then return left.record.updated_at > right.record.updated_at end
  return left.record.id < right.record.id
end

---Open the repository inbox. Only explicit actions change notification state.
function M.open()
  local cwd = vim.fn.getcwd()
  local repo = repo_cache.completion_repo(0, cwd)
  local view = require("github.picker_preview").attach(cwd)
  local repository
  local closed, archived, generation = false, false, 0
  local loading, empty, counting, visible = false, "", false, {}
  local mutations = 0
  ---@type table<string,GithubNotificationEntry>
  local entries = {}
  local spec

  local function update()
    view.update(spec)
  end

  local function report(message)
    notices.error(message, "GitHub notifications")
  end

  local function load()
    if mutations > 0 then notices.warn("A notification update is in progress", "GitHub") return end
    generation = generation + 1
    local request = generation
    local function current() return not closed and generation == request end
    local function fail(message)
      loading, empty = false, "Could not load notifications"
      report(message or empty)
      update()
    end
    loading, empty = true, ""
    vim.defer_fn(function()
      if current() and loading then empty = "Loading notifications…" update() end
    end, 100)

    local function fetch(cursor)
      rpc.github.notification_list({ directory = cwd,
        request = { repository = repository, archived = archived, cursor = cursor } },
        vim.schedule_wrap(function(result, failure)
          if not current() then return end
          if failure or not result then fail(failure) return end
          if not cursor then entries = {} end
          for _, record in ipairs(result.record) do
            if not entries[record.id] then entries[record.id] = entry_for(record, repo) end
          end
          local next_cursor = result.next_cursor
          if type(next_cursor) == "number" then
            fetch(next_cursor)
          else
            loading, empty = false, "No matching notifications"
          end
          update()
        end))
    end

    local function resolved(name, failure)
      if not current() then return end
      local account, project = (name or ""):match("^([^/%s]+)/([^/%s]+)$")
      if not account then fail(failure or "Cannot resolve the current GitHub repository") return end
      repo = name
      repository = { hostname = repo_cache.hostname(), owner = account, name = project }
      fetch()
    end
    if repo then resolved(repo) else
      require("github.gh").current_repo_async(cwd, function(result) resolved(result.repo, result.message) end)
    end
  end

  -- Resolve counts only for visible rows. Re-evaluate demand after each reply so
  -- scrolling or changing tabs does not leave a queue of offscreen requests.
  local function count_visible()
    if closed or counting then return end
    for _, row in ipairs(visible) do
      local entry = entries[row.id]
      if entry and not entry.comments then
        counting = true
        rpc.github.notification_action({ directory = cwd, repository = repository,
          id = row.id, action = "count", number = entry.item.number }, vim.schedule_wrap(function(result, failure)
          counting = false
          if closed then return end
          if entries[row.id] == entry then
            entry.comments = result and type(result.comments) == "number" and tostring(result.comments) or "—"
            if failure then report(failure) end
            if entry.columns then
              entry.columns[6] = entry.comments
              picker.redraw(owner)
            end
          end
          count_visible()
        end))
        return
      end
    end
  end

  local function selected(context)
    return context.option and entries[context.option.id]
  end

  local function toggle_pin(context)
    local entry = selected(context)
    if entry and markers.set(entry.marker, "pinned", not entry.pinned) then
      entry.pinned = not entry.pinned
      update()
    end
  end

  local function change(context, action)
    local entry = selected(context)
    if not entry or entry.busy or (archived and action == "done") then return end
    if loading then notices.warn("Notifications are refreshing", "GitHub") return end
    if action == "read" and not entry.record.unread then
      if markers.set(entry.marker, "unread", not entry.unread) then
        entry.unread = not entry.unread
        update()
      end
      return
    end
    if action == "unsubscribe" and entry.unsubscribed then return end
    local id = entry.record.id
    entry.busy, mutations = true, mutations + 1
    rpc.github.notification_action({ directory = cwd, repository = repository, id = id, action = action },
      vim.schedule_wrap(function(result, failure)
        entry.busy, mutations = false, mutations - 1
        if failure or not result then report(failure or "Missing notification action result") return end
        if action == "done" then
          entries[id] = nil
        elseif action == "read" then
          entry.record.unread = false
          entry.unread = not markers.set(entry.marker, "unread", false)
        else
          entry.unsubscribed = true
        end
        update()
      end))
  end

  local function toggle_archive()
    if mutations > 0 then notices.warn("A notification update is in progress", "GitHub") return end
    archived, entries, empty = not archived, {}, ""
    update()
    load()
  end

  local function page(kind, title)
    local rows = {}
    for _, entry in pairs(entries) do
      if entry.item.kind == kind then rows[#rows + 1] = entry end
    end
    table.sort(rows, before)
    return {
      id = kind, title = title, option_list = vim.tbl_map(option, rows), empty_text = empty,
      column_headers = { "", "Activity", "", "Title", "Reason", "Comments" },
      fixed_column = { index = 4, width_ratio = 0.45 }, right_aligned_columns = { [6] = true },
      search = { start_in_normal = true, show_hint = true, preserve_sections = true }, wrap_selection = false,
      confirm_description = kind == "pr" and "Open pull request" or "Open issue",
    }
  end

  function spec()
    local actions = {
      { command = "toggle_read", show_hint = true, callback = function(context) change(context, "read") end },
      { command = "toggle_pin", show_hint = true, callback = toggle_pin },
      { command = "show_done", label = archived and "inbox" or "archived",
        show_hint = "after_search", callback = toggle_archive },
      { command = "unsubscribe", show_hint = "after_search", callback = function(context) change(context, "unsubscribe") end },
      { command = "select_tab", desc = "Open in background tab", show_hint = "after_search", callback = function(context)
        local entry = selected(context)
        if entry then subject.open(entry.item, cwd, true) end
      end },
      { command = "browse", callback = function(context)
        local entry = selected(context)
        if not entry then return end
        local _, failure = vim.ui.open(entry.item.url)
        if failure then report(tostring(failure)) end
      end },
      { command = "refresh", callback = load },
    }
    if not archived then
      table.insert(actions, 3, { command = "mark_done",
        show_hint = true, callback = function(context) change(context, "done") end })
    end
    return {
      owner = owner, title = archived and "Notifications · Archived" or "Notifications",
      host = view.host, width_ratio = 1, size_ratio = 0.35, placement = "bottom",
      page_navigation = "tabs", wrap_pages = true,
      page_list = { page("issue", "Issues"), page("pr", "Pull Requests") },
      action_list = actions, keymaps = { feedback = false },
      on_change = function(context)
        local entry = selected(context)
        view.select(entry and entry.item, context.preview_height)
        visible = vim.list_slice(context.page.option_list, context.visible_first, context.visible_last)
        count_visible()
      end,
      on_dispose = function()
        closed = true
        view.close()
      end,
      on_confirm = function(result)
        local entry = entries[result.option.id]
        if entry then picker.close(false) subject.open(entry.item, cwd, false) end
      end,
    }
  end

  picker.open(spec())
  load()
end

return M
