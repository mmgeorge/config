local gh = require("github.gh")
local issue_index = require("github.issue_index")
local datetime = require("forge.integrations.datetime")
local markers = require("forge.views.picker.markers")
local picker = require("forge.views.picker")
local repo_cache = require("github.repo_cache")

local M = {}

---@param repo string
---@return {hostname:string, owner:string, name:string}?, string?
local function issue_repository(repo)
  local owner, name = vim.trim(tostring(repo or "")):match("^([^/%s]+)/([^/%s]+)$")
  if not owner or not name then return nil, "GitHub issue repository must use owner/repo" end
  return { hostname = repo_cache.hostname(), owner = owner, name = name }, nil
end

---@param repo string
---@param number integer|string
---@param cwd string
local function open_issue_document(repo, number, cwd)
  local repository, failure = issue_repository(repo)
  if not repository then
    vim.notify(failure, vim.log.levels.ERROR, { title = "GitHub" })
    return
  end
  local issue_number = tonumber(number)
  if not issue_number or issue_number < 1 or issue_number % 1 ~= 0 then
    vim.notify("GitHub issue number must be a positive integer", vim.log.levels.ERROR, { title = "GitHub" })
    return
  end
  require("github.issue_document").open({
    kind = "issue",
    repository = repository,
    number = issue_number,
    cwd = cwd,
  })
end

---@class GithubPickerCommandTarget
---@field repo? string
---@field number string

---@param args string?
---@return GithubPickerCommandTarget?, string?
local function parse_open_args(args)
  local parts = vim.split(vim.trim(args or ""), "%s+", { trimempty = true })
  if #parts == 0 then return nil, nil end
  local number = #parts == 1 and parts[1] or parts[2]
  if not number:match("^%d+$") then return nil, "Usage: [owner/repo] <number>" end
  if #parts == 1 then return { number = number }, nil end
  if #parts == 2 then return { repo = parts[1], number = number }, nil end
  return nil, "Usage: [owner/repo] <number>"
end

---@alias GithubPickerKind "issues"|"reviews"|"prs"

local titles = { issues = "GitHub Issues", reviews = "GitHub Review Requests", prs = "My Open GitHub PRs" }

local function list_issues(cwd, repository, receive)
  local function cached()
    return issue_index.list(repository, { limit = 100 })
  end
  local items = cached()
  if #items > 0 then receive({ ok = true, items = items }) end
  issue_index.ensure_repo(cwd, repository, {
    remember_cwd = true,
    on_complete = function(result)
      local refreshed = cached()
      if result.ok or #refreshed > 0 then
        receive({ ok = true, items = refreshed })
      else
        receive(result)
      end
    end,
  })
end

local function labels(item)
  local names = {}
  for _, label in ipairs(item.labels or {}) do
    names[#names + 1] = type(label) == "table" and label.name or label
  end
  return table.concat(names, ", ")
end

local function before(left, right)
  if left.pinned ~= right.pinned then return left.pinned end
  if left.item.updated_at ~= right.item.updated_at then return left.item.updated_at > right.item.updated_at end
  return left.id < right.id
end

local function page_rows(kind, scope, page, archived)
  local headers = { "Activity", "#", "Title" }
  if kind == "issues" then headers[#headers + 1] = "Labels" end
  if kind == "prs" then
    vim.list_extend(headers, { "Review", "CI" })
  else
    headers[#headers + 1] = "Author"
  end
  headers[#headers + 1] = "Comments"
  if scope == "all" then table.insert(headers, 2, "Repository") end
  local options = {}
  table.sort(page.entries, before)
  for _, entry in ipairs(page.entries) do
    if entry.archived == archived then
      local item = entry.item
      local title = (item.is_draft and "Draft · " or "") .. vim.fn.strtrans(item.title)
      local columns = { datetime.relative(item.updated_at), "#" .. item.number, title }
      if scope == "all" then table.insert(columns, 2, item.repo) end
      if kind == "issues" then columns[#columns + 1] = labels(item) end
      if kind == "prs" then
        local status = page.statuses and page.statuses[item.url]
        columns[#columns + 1] = status and status.review or "—"
        columns[#columns + 1] = status and status.ci or "—"
      else
        columns[#columns + 1] = item.author
      end
      columns[#columns + 1] = tostring(item.comments_count)
      options[#options + 1] = {
        id = entry.id, label = title, pinned = entry.pinned, columns = columns,
        search_text = item.repo .. "#" .. item.number .. " " .. table.concat(columns, " "),
        column_segments = { [1] = { { columns[1], "ForgeStatusDate" } } },
      }
    end
  end
  return headers, options
end

---@param kind GithubPickerKind
local function open_picker(kind)
  local cwd = vim.fn.getcwd()
  local repository = repo_cache.completion_repo(0, cwd)
  local origin = vim.api.nvim_get_current_win()
  local tab = vim.api.nvim_get_current_tabpage()
  local windows = vim.tbl_filter(function(window)
    local config = vim.api.nvim_win_get_config(window)
    return config.relative == "" and not config.external
  end, vim.api.nvim_tabpage_list_wins(0))
  local preview = require("github.picker_preview").new(origin, windows, cwd)
  local pages = { repo = { entries = {} }, all = { entries = {} } }
  local by_id = {}
  local archived, closed = false, false
  local spec, deferred
  local function refresh()
    if closed or not vim.api.nvim_win_is_valid(origin) then return end
    if vim.api.nvim_get_current_tabpage() == tab then
      picker.update(spec())
    elseif not deferred then
      -- A search field can take focus when the picker updates in another tab.
      deferred = vim.api.nvim_create_autocmd("TabEnter", { callback = function()
        if vim.api.nvim_get_current_tabpage() ~= tab then return end
        deferred = nil
        vim.schedule(refresh)
        return true
      end })
    end
  end

  local function load(scope)
    local page = pages[scope]
    if closed or page.started then return end
    page.started = true
    vim.defer_fn(function()
      if closed or page.ready then return end
      page.message = "Loading " .. titles[kind] .. "…"
      refresh()
    end, 100)

    local function receive(result)
      if closed then return end
      page.ready = true
      if not result.ok then
        page.message = "GitHub search failed"
        vim.notify(result.message or page.message, vim.log.levels.ERROR, { title = "GitHub" })
        refresh()
        return
      end
      page.message = "No matching entries"
      page.entries = {}
      local items = result.items or {}
      for _, item in ipairs(items) do
        local id = repo_cache.hostname() .. "/" .. item.repo:lower() .. "#" .. item.number
        local entry = by_id[id]
        if not entry then
          local path = markers.path("github", id)
          entry = { id = id, marker = path, item = item,
            pinned = vim.fn.filereadable(path .. ".pinned") == 1,
            archived = vim.fn.filereadable(path .. ".archived") == 1 }
          by_id[id] = entry
        elseif item.updated_at > entry.item.updated_at then
          entry.item = item
        end
        page.entries[#page.entries + 1] = entry
      end
      refresh()
      if kind == "prs" then
        gh.pr_status_async(cwd, items, function(statuses, failure)
          if closed then return end
          page.statuses = statuses
          if failure then vim.notify(failure, vim.log.levels.ERROR, { title = "GitHub PR status" }) end
          refresh()
        end)
      end
    end

    local function search(repo)
      if closed then return end
      if kind == "reviews" then
        gh.search_review_requests_async(cwd, receive, repo)
      elseif kind == "prs" then
        gh.search_open_prs_async(cwd, receive, repo)
      elseif repo then
        list_issues(cwd, repo, receive)
      else
        gh.search_issues_async(cwd, receive)
      end
    end
    if scope == "all" then
      search(nil)
    elseif repository then
      search(repository)
    else
      gh.current_repo_async(cwd, function(result)
        if not result.ok or not result.repo then receive({ ok = false, message = result.message }) return end
        repository = result.repo
        search(repository)
      end)
    end
  end

  local function toggle(context, flag)
    local entry = context.option and by_id[context.option.id]
    if not entry or not markers.set(entry.marker, flag, not entry[flag]) then return end
    local options = context.page.option_list
    if #options > 1 then picker.move_selection(options[#options].id == entry.id and -1 or 1) end
    entry[flag] = not entry[flag]
    refresh()
  end

  function spec()
    local page_list = {}
    for _, scope in ipairs({ "repo", "all" }) do
      local page = pages[scope]
      local headers, options = page_rows(kind, scope, page, archived)
      page_list[#page_list + 1] = {
        id = scope, title = scope == "repo" and (repository or "Repository") or "All",
        column_headers = headers, fixed_column = { index = scope == "all" and 4 or 3, width_ratio = 0.4 },
        option_list = options, empty_text = page.message or "", wrap_selection = false,
        search = { start_in_normal = true, preserve_sections = true, show_hint = true },
        confirm_description = kind == "issues" and "Open issue" or "Open pull request",
      }
    end
    return {
      owner = "github-" .. kind, title = titles[kind] .. (archived and " · Archived" or ""),
      host = { control_win = origin, window_list = windows }, width_ratio = 1, size_ratio = 0.35,
      placement = "bottom", page_navigation = "tabs", wrap_pages = true, page_list = page_list,
      keymaps = { feedback = false },
      action_list = {
        { command = "switch_scope", desc = "Switch between this repository and all repositories",
          show_hint = "after_help", callback = function(context)
            local next_spec = spec()
            next_spec.initial_page = context.page.id == "repo" and 2 or 1
            picker.update(next_spec)
          end },
        { command = "toggle_pin", show_hint = "after_help", callback = function(context) toggle(context, "pinned") end },
        { command = "archive_entry", label = archived and "unarchive" or "archive",
          show_hint = "after_help", callback = function(context) toggle(context, "archived") end },
        { command = "show_archived", label = archived and "unarchived" or "archived",
          show_hint = "after_help", callback = function()
            archived = not archived
            refresh()
          end },
      },
      on_change = function(context)
        local scope = context.page.id
        if not pages[scope].started then vim.schedule(function() load(scope) end) end
        local entry = context.option and by_id[context.option.id]
        preview.select(entry and entry.item, context.preview_height)
      end,
      on_dispose = function()
        closed = true
        if deferred then vim.api.nvim_del_autocmd(deferred) end
        preview.close()
      end,
      on_confirm = function(result)
        local item = by_id[result.option.id].item
        picker.close(false)
        if item.kind == "pr" then
          require("forge").open_pr_number(item.number, { repo = item.repo, cwd = cwd })
        else
          open_issue_document(item.repo, item.number, cwd)
        end
      end,
    }
  end
  local initial = spec()
  initial.initial_page = kind == "issues" and 1 or 2
  picker.open(initial)
end

---@param args? string
function M.issues(args)
  local target, err = parse_open_args(args)
  if err then
    vim.notify("Usage: GithubIssue [owner/repo] <number>", vim.log.levels.ERROR, { title = "GitHub" })
    return
  end
  if target then
    local cwd = vim.fn.getcwd()
    local repo = target.repo or repo_cache.completion_repo(0, cwd)
    if repo then
      open_issue_document(repo, target.number, cwd)
      return
    end
    vim.notify("Resolving current GitHub repo...", vim.log.levels.INFO, { title = "GitHub" })
    gh.current_repo_async(cwd, function(result)
      if not (result and result.ok and result.repo) then
        vim.notify(
          "Could not resolve current GitHub repo:\n" .. tostring(result and result.message or "unknown error"),
          vim.log.levels.ERROR,
          { title = "GitHub" }
        )
        return
      end
      open_issue_document(result.repo, target.number, cwd)
    end)
    return
  end

  open_picker("issues")
end

---@param args? string
function M.prs(args)
  local target, err = parse_open_args(args)
  if err then
    vim.notify("Usage: GithubPR [owner/repo] <number>", vim.log.levels.ERROR, { title = "GitHub" })
    return
  end
  if target then
    require("forge").open_pr_number(target.number, {
      repo = target.repo,
      cwd = vim.fn.getcwd(),
    })
    return
  end

  open_picker("prs")
end

function M.reviews()
  open_picker("reviews")
end

return M
