local gh = require("github.gh")
local issue_index = require("github.issue_index")
local issue_filters = require("github.issue_filters")
local datetime = require("forge.integrations.datetime")
local git_columns = require("forge.views.picker.git_columns")
local markers = require("forge.views.picker.markers")
local picker = require("forge.views.picker")
local pr_worktree = require("github.pr_worktree")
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

local function issue_markers()
  local directory = vim.fs.dirname(markers.path("github", ""))
  local pinned, archived = {}, {}
  if vim.fn.isdirectory(directory) == 1 then
    for _, file in ipairs(vim.fn.readdir(directory)) do
      local hash, flag = file:match("^(%x+)%.(%a+)$")
      if flag == "pinned" then pinned[#pinned + 1] = hash end
      if flag == "archived" then archived[#archived + 1] = hash end
    end
  end
  return pinned, archived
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

local ci_icons = {
  passed = { "✓", "ForgeAddRange" },
  failed = { "✗", "ForgeDeleteRange" },
  running = { "!", "ForgeModifyRange" },
}

local function page_rows(kind, scope, page, archived, rules)
  local headers = kind == "issues" and { "Activity", "Author", "R", "C", "W", "Type", "Issue", "Assignee" }
    or { "Activity", "Author", "C", "CI", "PR", "HEAD" }
  if scope == "all" then table.insert(headers, 2, "Repository") end
  if kind ~= "issues" then table.insert(headers, 1, " ") end
  local options = {}
  if not page.search_page then table.sort(page.entries, before) end
  for _, entry in ipairs(page.entries) do
    local item = entry.item
    local fields = page.fields and page.fields[item.url]
    local resolved = fields and issue_filters.resolve_type(fields.issue_type, labels(item)) or ""
    if entry.archived == archived and (page.search_page or not rules or not next(rules)
      or (fields and issue_filters.matches(rules, fields, resolved, item))) then
      local title = vim.fn.strtrans(item.title)
      local columns, segments = {}, {}
      local function add(text, group)
        columns[#columns + 1] = text
        if group then segments[#columns] = { { text, group } } end
      end
      if kind ~= "issues" then add(pr_worktree.column(page, item)) end
      add(datetime.relative(item.updated_at), "ForgeStatusDate")
      if scope == "all" then add(item.repo) end
      add(item.author, "ForgeStatusBranch")
      if kind == "issues" then add(fields and vim.fn.strtrans(fields.milestone) or "") end
      add(tostring(item.comments_count), item.comments_count == 0 and "ForgePickerHint" or nil)
      if kind == "issues" then
        add(page.checkouts and page.checkouts[item.url] and "✓" or "", "ForgeAddRange")
        add(resolved, resolved == "bug" and "DiagnosticError" or "DiagnosticOk")
        local closed = item.state:lower() == "closed"
        local icon = closed and " " or " "
        add(icon .. title)
        segments[#columns] = { { icon, closed and "Constant" or "DiagnosticOk" }, { title, "Normal" } }
        add(fields and table.concat(fields.assignees, ", ") or "", "ForgeStatusBranch")
      else
        local status = page.statuses and page.statuses[item.url]
        local icon = status and ci_icons[status.ci]
        add(icon and icon[1] or "", icon and icon[2])
        local pr = #columns + 1
        columns[pr], segments[pr] = git_columns.pull_request({ state = "open", text = item.title, draft = item.is_draft })
        if status then
          columns[pr + 1], segments[pr + 1] = git_columns.head(status.commit)
        else
          add("")
        end
      end
      options[#options + 1] = {
        id = entry.id, label = title, pinned = entry.pinned, columns = columns,
        search_text = kind == "issues" and title
          or item.repo .. "#" .. item.number .. (item.is_draft and " draft " or " ") .. table.concat(columns, " "),
        column_segments = segments,
      }
    end
  end
  return headers, options
end

---@param kind GithubPickerKind
local function open_picker(kind)
  local cwd = vim.fn.getcwd()
  local repository = repo_cache.active_repo(0, cwd)
  local view = require("github.picker_preview").attach(cwd)
  local pages = { repo = { entries = {} }, all = { entries = {} } }
  local by_id = {}
  local archived, closed = false, false
  local spec
  local function refresh()
    if not closed then view.update(spec) end
  end
  local function reload_issues()
    if closed then return end
    if pages.repo.search_page then pages.repo.search_page(false) end
    refresh()
  end
  local filters = kind == "issues" and issue_filters.new(repo_cache.hostname(), reload_issues) or nil
  local function query_changed(query)
    local page = pages.repo
    page.query = query
    if page.search_page then page.search_page(false) end
  end
  if filters then
    table.insert(filters.actions, 1, {
      command = "issue_actions", show_hint = true,
      callback = function(context)
        local entry = context.option and by_id[context.option.id]
        if not entry then return end
        local page = pages[context.page.id]
        local directory = page.sources and page.sources[entry.item.url]
        if not directory then
          vim.notify(page.sources and ("No local repository for " .. entry.item.repo) or "Finding local worktrees…",
            page.sources and vim.log.levels.ERROR or vim.log.levels.INFO)
          return
        end
        require("github.issue_actions").open(directory, entry.item, function() return not closed end,
          function() picker.close(false) end)
      end,
    })
    table.insert(filters.actions, 1, {
      command = "pr_worktree", label = "worktree", desc = "Open existing issue worktree", show_hint = true,
      callback = function(context)
        local entry = context.option and by_id[context.option.id]
        local checkouts = pages[context.page.id].checkouts
        local checkout = entry and checkouts and checkouts[entry.item.url]
        if checkout then
          pr_worktree.open_issue(checkout, function() if not closed then picker.close(false) end end)
        end
      end,
    })
  end

  local function load_status(page, items)
    local request = {}
    page.request = request
    gh.pr_status_async(cwd, items, function(statuses, failure)
      if closed or page.request ~= request then return end
      page.statuses = statuses
      if failure then vim.notify(failure, vim.log.levels.ERROR, { title = "GitHub PR status" }) end
      refresh()
      pr_worktree.scan(cwd, items, statuses, function(repositories)
        if closed or page.request ~= request then return end
        page.repositories = repositories
        refresh()
      end)
    end)
  end

  local function branch_action(context, action)
    local entry = context.option and by_id[context.option.id]
    if not entry or closed then return end
    pr_worktree.run(pages[context.page.id], entry.item, action, function() picker.close(false) end, function()
      if closed then return end
      for _, page in pairs(pages) do
        if page.items then load_status(page, page.items) end
      end
    end, require("forge.views.status.worktree").open_branch)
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

    local function receive(result, append)
      if closed then return end
      page.ready = true
      if not result.ok then
        page.message = "GitHub search failed"
        vim.notify(result.message or page.message, vim.log.levels.ERROR, { title = "GitHub" })
        refresh()
        return
      end
      page.message = "No matching entries"
      local items = result.items or {}
      if append then
        items = vim.list_extend(vim.list_slice(page.items), items)
      end
      for _, entry in ipairs(page.entries) do
        if by_id[entry.id] == entry then by_id[entry.id] = nil end
      end
      page.entries = {}
      for _, other in pairs(pages) do
        for _, entry in ipairs(other.entries) do by_id[entry.id] = entry end
      end
      for _, item in ipairs(items) do
        local id = repo_cache.hostname() .. "/" .. item.repo:lower() .. "#" .. item.number
        local entry = by_id[id]
        if not entry then
          local path = markers.path("github", id)
          entry = { id = id, marker = path, item = item,
            pinned = vim.fn.filereadable(path .. ".pinned") == 1,
            archived = vim.fn.filereadable(path .. ".archived") == 1 }
          by_id[id] = entry
        elseif item.updated_at >= entry.item.updated_at then
          entry.item = item
        end
        page.entries[#page.entries + 1] = entry
      end
      if filters then
        if not page.search_page and vim.deep_equal(page.items, items) then return refresh() end
        page.items = items
        page.message = ""
        pr_worktree.scan_issues(cwd, items, function(checkouts, sources)
          if closed or page.items ~= items then return end
          page.checkouts, page.sources = checkouts, sources
          if page.fields then refresh() end
        end)
        if scope == "repo" then
          page.fields = {}
          for _, item in ipairs(items) do
            page.fields[item.url] = item.metadata or { issue_type = "", milestone = "", projects = {}, assignees = {} }
          end
          page.message = "No matching entries"
          return refresh()
        end
        local request = {}
        page.request = request
        vim.defer_fn(function()
          if closed or page.request ~= request then return end
          page.message = "Loading issue fields…"
          refresh()
        end, 100)
        gh.issue_fields_async(cwd, items, function(fields, failure)
          if closed or page.request ~= request then return end
          page.request = nil
          page.fields = fields
          for _, item in ipairs(items) do item.search_fields = fields[item.url] end
          page.message = failure and "Issue fields unavailable" or "No matching entries"
          if failure then vim.notify(failure, vim.log.levels.ERROR, { title = "GitHub Issues" }) end
          refresh()
        end)
      else
        refresh()
        page.items = items
        load_status(page, items)
      end
    end

    local function search(repo)
      if closed then return end
      if kind == "reviews" then
        gh.search_review_requests_async(cwd, receive, repo)
      elseif kind == "prs" then
        gh.search_open_prs_async(cwd, receive, repo)
      elseif repo then
        local login
        local function request(append)
          if closed then return end
          local token = {}
          page.pending = token
          local query = page.query or ""
          local rules = vim.deepcopy(filters.rules())
          local function current() return not closed and page.pending == token end
          local function deliver(result)
            if not current() then return end
            page.pending = nil
            if append and result.ok and result.revision ~= page.revision then
              return request(false)
            end
            page.more = result.ok and result.more
            if result.ok then
              page.revision = result.revision
              page.reset_selection = page.applied_query ~= query
              page.applied_query = query
            end
            receive(result, append)
            page.reset_selection = false
          end
          local function run()
            if not current() then return end
            for _, line in ipairs(rules) do
              for _, condition in ipairs(line) do
                if condition.field == "assignee" and condition.value == "@me" then
                  if not login then
                    gh.auth_status_async(function(hosts, failure)
                      if not current() then return end
                      local account = hosts and hosts[repo_cache.hostname()]
                      login = account and account.login
                      if not login then
                        return deliver({ ok = false, message = failure or "No active GitHub login for @me" })
                      end
                      run()
                    end)
                    return
                  end
                  condition.value = login
                end
              end
            end
            local pinned, hidden = issue_markers()
            issue_index.search_page(repo, {
              hostname = repo_cache.hostname(), query = query, filters = rules,
              offset = append and #page.items or 0, pinned = pinned, archived = hidden, show_archived = archived,
            }, deliver)
          end
          vim.schedule(run)
        end
        page.search_page = request
        request(false)
        issue_index.ensure_repo(cwd, repo, {
          remember_cwd = true,
          on_complete = function(result)
            if result.ok and result.refreshed then request(false) end
          end,
        })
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
    if filters then reload_issues() else refresh() end
  end

  function spec()
    local page_list = {}
    for _, scope in ipairs({ "repo", "all" }) do
      local page = pages[scope]
      local headers, options = page_rows(kind, scope, page, archived, filters and filters.rules())
      local title = scope == "repo" and "Current" or "All Repositories"
      page_list[#page_list + 1] = {
        id = scope, title = title, column_headers = headers,
        right_aligned_columns = { [#headers - (filters and 4 or 3)] = true },
        option_list = options, empty_text = page.message or "", wrap_selection = false,
        search = { start_in_normal = true, preserve_sections = true, show_hint = true,
          on_query = filters and scope == "repo" and query_changed or nil, reset_selection = page.reset_selection },
        confirm_description = kind == "issues" and "Open issue" or "Open PR Overview",
        action_list = filters and filters.actions or {
          { command = "pr_worktree", show_hint = true, callback = function(context) branch_action(context, "open") end },
          { command = "pull_branch", show_hint = true, callback = function(context) branch_action(context, "pull") end },
        },
      }
    end
    local right, highlight
    if filters then right, highlight = filters.header() end
    return {
      owner = "github-" .. kind, title = titles[kind] .. (archived and " · Archived" or ""),
      header_right = right, header_right_hl = highlight,
      host = view.host, width_ratio = 1, size_ratio = 0.35,
      placement = "bottom", page_navigation = "tabs", wrap_pages = true, page_list = page_list,
      keymaps = { feedback = false },
      action_list = {
        { command = "switch_scope", desc = "Switch between this repository and all repositories",
          show_hint = "after_search", callback = function(context)
            local next_spec = spec()
            next_spec.initial_page = context.page.id == "repo" and 2 or 1
            picker.update(next_spec)
          end },
        { command = "toggle_pin", show_hint = "after_search", callback = function(context) toggle(context, "pinned") end },
        { command = "archive_entry", label = archived and "unarchive" or "archive",
          show_hint = "after_search", callback = function(context) toggle(context, "archived") end },
        { command = "show_archived", label = archived and "unarchived" or "archived",
          show_hint = "after_search", callback = function()
            archived = not archived
            if filters then reload_issues() else refresh() end
          end },
      },
      on_change = function(context)
        local scope = context.page.id
        if not pages[scope].started then vim.schedule(function() load(scope) end) end
        local page = pages[scope]
        if page.search_page and page.applied_query ~= context.query then return end
        local entry = context.option and by_id[context.option.id]
        view.select(entry and entry.item, context.preview_height)
        if page.more and not page.pending and context.visible_last >= #page.entries then
          page.search_page(true)
        end
      end,
      on_dispose = function()
        closed = true
        view.close()
      end,
      on_confirm = function(result)
        local page = pages[result.page.id]
        if page.search_page and (page.query or "") ~= page.applied_query then return false end
        local item = by_id[result.option.id].item
        if view.confirm(item, function() picker.close(false) end) then return false end
        picker.close(false)
        if item.kind == "pr" then
          require("forge.views.review.open").open_pr_number(item.number, { repo = item.repo, cwd = cwd })
        else
          open_issue_document(item.repo, item.number, cwd)
        end
      end,
    }
  end
  local initial = spec()
  initial.initial_page = kind == "reviews" and 2 or 1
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
    local repo = target.repo or repo_cache.active_repo(0, cwd)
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
    require("forge.views.review.open").open_pr_number(target.number, {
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
