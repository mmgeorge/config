local M = {}

local repo_cache = require("github.repo_cache")
local repo_users = require("github.repo_users")
local rpc = require("forge.rpc")
local spinner = require("forge.infra.spinner_frames")

---@alias GithubIssueSyncResult {ok: true, refreshed: boolean, fetched: integer, pages: integer}|{ok: false, message: string}
---@class GithubIssueSyncOptions
---@field scope? "open"|"all"
---@field manual? boolean
---@field remember_cwd? boolean
---@field on_complete? fun(result: GithubIssueSyncResult)
---@class GithubIssueSyncContext
---@field repo string
---@field database string
---@field cwd string
---@field progress table?
---@field on_complete? fun(result: GithubIssueSyncResult)
---@field listeners? (fun(result: GithubIssueSyncResult))[]

---@class GithubOpenIssues
---@field issues { number: integer, title: string, labels?: string }[] Most recently updated first
---@field titles table<integer, string>
---@field waiting table<fun(), true>
---@field query? table Latest unanswered query
---@field loaded boolean Whether a query has been answered, successfully or not

---@type table<string, GithubOpenIssues> By database path
local open_issues = {}
local progress_by_repo = {}
---@type table<string, GithubIssueSyncContext>
local in_flight = {}
local notified = {}
local invalid_repos = {}
local hostname_by_cwd = {}
local progress_enabled = true
local notifier_failed = false

---@param message string
---@param level any
---@param opts table
---@return boolean
local function safe_notify(message, level, opts)
  if notifier_failed then return false end
  local ok = pcall(vim.notify, message, level, opts)
  if not ok then notifier_failed = true end
  return ok
end

local function notify(message, level)
  safe_notify(message, level or vim.log.levels.ERROR, { title = "GitHub Issues" })
end

local function notify_once(key, message)
  if notified[key] then return end
  notified[key] = true
  notify(message)
end

---@param repo unknown
---@return string?
local function normalize_repo(repo)
  repo = vim.trim(tostring(repo or ""))
  repo = repo:gsub("^https://github.com/", ""):gsub("%.git$", "")
  local owner, name = repo:match("^([^/]+)/([^/]+)$")
  if not (owner and name and owner ~= "" and name ~= "") then return nil end
  return owner:lower() .. "/" .. name:lower()
end

---@param hostname string?
---@return string?
local function normalize_hostname(hostname)
  hostname = vim.trim(tostring(hostname or ""))
  hostname = hostname:gsub("^https?://", ""):gsub("/.*$", "")
  return hostname ~= "" and hostname:lower() or nil
end

---@param remote_url string?
---@return string?
local function remote_hostname(remote_url)
  local url = vim.trim(tostring(remote_url or "")):gsub("%.git$", "")
  local host = url:match("^git@([^:]+):")
    or url:match("^ssh://git@([^/]+)/")
    or url:match("^https?://([^/]+)/")
  return normalize_hostname(host)
end

---@param remote_text string?
---@return string?
local function first_remote_hostname(remote_text)
  for line in tostring(remote_text or ""):gmatch("[^\r\n]+") do
    local url = line:match("%s([^%s]+)%s+%(") or line:match("^%S+%s+([^%s]+)")
    local host = remote_hostname(url or line)
    if host then return host end
  end
  return nil
end

local function issue_path(repo, name)
  return vim.fs.joinpath(repo_cache.repo_dir(normalize_repo(repo) or repo), "issues", name)
end

function M.db_path(repo)
  return issue_path(repo, "issues.sqlite")
end

---Record a broken notifier in a file because it cannot report itself.
---@param repo string
local function log_notifier_failure(repo)
  if vim.g.github_issue_index_log == false then return end
  local path = issue_path(repo, "sync.log")
  pcall(vim.fn.mkdir, vim.fs.dirname(path), "p")
  pcall(vim.fn.writefile, { os.date("!%Y-%m-%dT%H:%M:%SZ") .. "\tnotify:failed" }, path, "a")
end

---@param cwd string
---@param callback fun(hostname: string?, failure: string?)
local function resolve_hostname(cwd, callback)
  local configured = normalize_hostname(vim.g.github_issue_index_hostname)
  if configured then callback(configured) return end
  if hostname_by_cwd[cwd] ~= nil then callback(hostname_by_cwd[cwd] or nil) return end
  require("forge.git.process").run(cwd, { "remote", "-v" }, function(result)
    if not result.ok then
      callback(nil, "GitHub remote hostname lookup failed: " .. result.output)
      return
    end
    local host = first_remote_hostname(result.stdout)
    hostname_by_cwd[cwd] = host or false
    callback(host)
  end, 10000)
end

---@param repo string
---@param operation ForgeGithubIssueOperation
---@param callback fun(result: { ok: true, value: table }|{ ok: false, message: string })
local function request_storage(repo, operation, callback)
  rpc.github.issue_list({ database = M.db_path(repo), repo = repo, request = operation }, function(value, failure)
    if failure then
      callback({ ok = false, message = failure })
    elseif type(value) ~= "table" then
      callback({ ok = false, message = "Forge issue storage returned an invalid result" })
    else
      callback({ ok = true, value = value })
    end
  end)
end

---Query a repository's open issues. The previous list stays readable until the reply arrives.
---@param repo string
---@param callback fun()
local function query_open_issues(repo, callback)
  local database = M.db_path(repo)
  local entry = open_issues[database] or { issues = {}, titles = {}, waiting = {}, loaded = false }
  open_issues[database] = entry
  entry.waiting[callback] = true
  local query = {}
  entry.query = query
  request_storage(repo, { operation = "open_issues" }, function(result)
    -- A newer query answers everyone who waited for this one.
    if entry.query ~= query then return end
    entry.query, entry.loaded = nil, true
    if result.ok then
      entry.issues, entry.titles = result.value.issues, {}
      for _, issue in ipairs(entry.issues) do entry.titles[issue.number] = issue.title end
    else
      notify_once("open-issues:" .. database, "Could not load GitHub issue titles for " .. repo .. ": " .. result.message)
    end
    local waiting = entry.waiting
    entry.waiting = {}
    for loaded in pairs(waiting) do loaded() end
  end)
end

---Load a repository's open issues once, for title lookup and suggestions.
---A failed load notifies and leaves the list empty until the next sync.
---@param repo string
---@param callback fun()
function M.load_open_issues(repo, callback)
  local entry = open_issues[M.db_path(repo)]
  if entry and entry.loaded then
    callback()
  elseif entry then
    entry.waiting[callback] = true
  else
    query_open_issues(normalize_repo(repo), callback)
  end
end

---Get an open issue's title. The first lookup loads the repository's issues, then calls `on_loaded`.
---@param repo string
---@param number integer
---@param on_loaded fun()
---@return string?
function M.title(repo, number, on_loaded)
  local entry = open_issues[M.db_path(repo)]
  if entry and entry.loaded then return entry.titles[number] end
  M.load_open_issues(repo, on_loaded)
end

local function token_terms(query)
  local terms = {}
  query = vim.trim(tostring(query or "")):lower()
  for term in query:gmatch("[%w_-]+") do
    terms[#terms + 1] = term
  end
  return terms
end

local function score_issue(issue, terms, raw_query)
  local number, title = tostring(issue.number), issue.title
  local haystack = (number .. " " .. title .. " " .. (issue.labels or "")):lower()
  for _, term in ipairs(terms) do
    if not haystack:find(term, 1, true) then return nil end
  end
  local score = 1000
  if number == raw_query then
    score = score - 500
  elseif number:find(raw_query, 1, true) == 1 then
    score = score - 350
  elseif title:lower():find(raw_query, 1, true) == 1 then
    score = score - 250
  end
  score = score + math.min(issue.number, 999999)
  return score
end

---@param repo string
---@param issue table
---@return table
local function issue_result(repo, issue)
  local metadata = issue.metadata or {}
  return {
    metadata = issue.metadata,
    kind = "issue",
    repo = repo,
    number = tonumber(issue.number) or issue.number,
    title = tostring(issue.title or ""),
    state = tostring(issue.state or ""),
    url = tostring(issue.url or ""),
    author = tostring(metadata.author or issue.author or ""),
    comments_count = tonumber(metadata.comments_count or issue.comments_count or issue.commentsCount or issue.comments) or 0,
    created_at = tostring(issue.created_at or issue.createdAt or ""),
    updated_at = tostring(issue.updated_at or issue.updatedAt or ""),
    is_draft = false,
    body = tostring(issue.body or ""),
    labels = vim.deepcopy(issue.labels or {}),
  }
end

---@param repo string
---@param search ForgeIssueSearch
---@param callback fun(result:{ok:boolean,items?:GithubGhItem[],message?:string,more?:boolean,revision?:integer})
function M.search_page(repo, search, callback)
  request_storage(repo, { operation = "search", search = search }, function(result)
    if not result.ok then return callback(result) end
    local page = result.value
    if not vim.islist(page.issues) or type(page.more) ~= "boolean" or type(page.revision) ~= "number" then
      return callback({ ok = false, message = "Invalid issue search page" })
    end
    local items = {}
    for index, issue in ipairs(page.issues) do
      items[index] = issue_result(repo, issue)
    end
    callback({ ok = true, items = items, more = page.more, revision = page.revision })
  end)
end

---Rank loaded open issues against `#` suggestion text.
---@param repo string
---@param query string
---@param opts? { limit?: integer }
---@return { repo: string, number: integer, title: string, state: string }[]
function M.search(repo, query, opts)
  local repo = normalize_repo(repo)
  if not repo then return {} end
  local entry = open_issues[M.db_path(repo)]
  local raw_query = vim.trim(tostring(query or "")):lower()
  local terms = token_terms(raw_query)
  if not entry or #terms == 0 then return {} end

  local scored = {}
  for _, issue in ipairs(entry.issues) do
    local score = score_issue(issue, terms, raw_query)
    if score then
      scored[#scored + 1] = {
        score = score,
        issue = { repo = repo, number = issue.number, title = issue.title, state = "OPEN" },
      }
    end
  end
  table.sort(scored, function(left, right)
    if left.score ~= right.score then return left.score < right.score end
    return left.issue.number < right.issue.number
  end)

  local limit = opts and opts.limit or 20
  local items = {}
  for index = 1, math.min(limit, #scored) do
    items[#items + 1] = scored[index].issue
  end
  return items
end

---@param progress table?
---@return string
local function progress_message(progress)
  if progress.unknown_offset or not progress.total then return "Syncing Issues" end
  return ("Syncing Issues %d/%d"):format(progress.fetched, progress.total)
end

local function render_sync(buffer, notification, context)
  context.opts.border = "none"
  context.opts.wo.winhighlight = context.opts.wo.winhighlight:gsub(context.hl.msg, "SnacksNotifierMinimal")
  -- Reserve the message width for Snacks, then align the whole group to the right.
  local width = vim.fn.strdisplaywidth(notification.msg) + 1
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { string.rep(" ", width) })
  vim.api.nvim_buf_set_extmark(buffer, context.ns, 0, 0, {
    virt_text = { { notification.icon .. " ", context.hl.icon }, { notification.msg, "SnacksNotifierMinimal" } },
    virt_text_pos = "right_align",
  })
end

local function close_progress(request_key)
  local progress = progress_by_repo[request_key]
  if not progress then return end
  progress_by_repo[request_key] = nil
  progress.stop()
  if progress.visible then require("forge.infra.notifications").withdraw(progress.id) end
end

local function ensure_progress(repo, request_key)
  if not progress_enabled then return nil end
  if progress_by_repo[request_key] then return progress_by_repo[request_key] end
  local progress = {
    fetched = 0,
    id = "github_issue_index:" .. request_key,
    visible = false,
  }
  progress_by_repo[request_key] = progress
  local started, interval = vim.uv.now(), 120
  progress.stop = require("forge.infra.render_loop").every(interval, function(now)
    if now - started < 100 then return end
    local ok = safe_notify(progress_message(progress), vim.log.levels.INFO, {
      id = progress.id, title = "", timeout = false, icon = spinner.at(now - started, interval), style = render_sync,
    })
    if not ok then
      log_notifier_failure(repo)
      close_progress(request_key)
      return
    end
    progress.visible = true
  end, started)
  return progress
end

---@param value unknown
---@return boolean
local function sync_count(value)
  return type(value) == "number" and value >= 0 and value <= 9007199254740991 and value == math.floor(value)
end

---@param context GithubIssueSyncContext
---@param result GithubIssueSyncResult
local function finish_sync(context, result)
  if in_flight[context.database] ~= context then return end
  in_flight[context.database] = nil
  if not result.ok then
    local message = result.message
    if M.db_path(context.repo) == context.database and message:find("Could not resolve to a Repository", 1, true) then
      invalid_repos[context.database] = true
      if repo_cache.clear_cwd_repo(context.cwd, context.repo) then
        message = message .. "\nCleared stale cached repo mapping for this cwd."
      end
      M.delete_repo(context.repo)
    end
    notify("GitHub issue sync failed for " .. context.repo .. ":\n" .. message)
  end
  close_progress(context.database)
  if context.on_complete then context.on_complete(result) end
  for _, listener in ipairs(context.listeners or {}) do listener(result) end
end

local sync_phases = {
  starting = true, reading = true, indexing = true, rate_limited = true, complete = true, fresh = true,
}

---@param context GithubIssueSyncContext
---@param value table
local function sync_progress(context, value)
  if in_flight[context.database] ~= context then return end
  if not sync_phases[value.phase] or not sync_count(value.fetched) or not sync_count(value.pages)
    or (value.total ~= nil and not sync_count(value.total))
    or (value.retry_after_ms ~= nil and not sync_count(value.retry_after_ms)) then
    notify_once("sync-progress:" .. context.database, "Forge issue sync returned invalid progress for " .. context.repo)
    return
  end
  if not context.progress and value.phase ~= "starting" and value.phase ~= "fresh" and value.phase ~= "complete" then
    context.progress = ensure_progress(context.repo, context.database)
  end
  if context.progress then
    context.progress.unknown_offset = value.unknown_offset == true
    context.progress.fetched = value.fetched
    if type(value.total) == "number" then context.progress.total = value.total end
  end
end

---@param cwd string?
---@param repo string
---@param opts? GithubIssueSyncOptions
function M.sync_repo(cwd, repo, opts)
  local normalized = normalize_repo(repo)
  opts = opts or {}
  if not normalized then
    local result = { ok = false, message = "Invalid GitHub issue sync repository: " .. tostring(repo) }
    notify(result.message)
    if opts.on_complete then opts.on_complete(result) end
    return
  end
  local database = M.db_path(normalized)
  if invalid_repos[database] and not opts.manual then
    if opts.on_complete then opts.on_complete({ ok = false, message = "Repository was not found during this session" }) end
    return
  end
  if in_flight[database] then
    local message = "GitHub issue sync is already running for " .. normalized
    if opts.manual then notify(message, vim.log.levels.INFO) end
    if opts.on_complete then opts.on_complete({ ok = false, message = message }) end
    return
  end
  if opts.manual then invalid_repos[database] = nil end
  ---@type GithubIssueSyncContext
  local context = {
    repo = normalized, database = database, cwd = cwd or vim.fn.getcwd(),
    on_complete = opts.on_complete,
    progress = opts.manual and ensure_progress(normalized, database) or nil,
  }
  in_flight[database] = context
  resolve_hostname(context.cwd, function(hostname, failure)
    if in_flight[database] ~= context then return end
    local cache_hostname = repo_cache.hostname()
    hostname = hostname or cache_hostname
    if failure or M.db_path(normalized) ~= database or hostname ~= cache_hostname then
      finish_sync(context, { ok = false, message = failure or
        ("GitHub sync host %s does not match cache context %s. Set GH_HOST to the intended host before syncing."):format(hostname, cache_hostname) })
      return
    end
    local owner, name = normalized:match("^([^/]+)/([^/]+)$")
    local params = {
      database = database, progress = progress_enabled,
      request = {
        repository = { hostname = hostname, owner = owner, name = name },
        scope = opts.scope == "all" and "all" or "open", manual = opts.manual == true,
      },
    }
    ---@param value unknown
    ---@param request_failure string?
    local function complete(value, request_failure)
      if in_flight[database] ~= context then return end
      if request_failure then
        finish_sync(context, { ok = false, message = request_failure })
        return
      end
      if type(value) ~= "table" or type(value.refreshed) ~= "boolean" or not sync_count(value.fetched) or not sync_count(value.pages) then
        finish_sync(context, { ok = false, message = "Forge issue sync returned an invalid result" })
        return
      end
      if M.db_path(normalized) ~= database then
        finish_sync(context, { ok = false, message = "GitHub cache context changed during sync" })
        return
      end
      if value.refreshed and not context.progress then
        context.progress = ensure_progress(normalized, database)
      end
      if context.progress then context.progress.fetched = value.fetched end
      local function finish()
        finish_sync(context, { ok = true, refreshed = value.refreshed, fetched = value.fetched, pages = value.pages })
      end
      -- Reload even after a freshness skip, because another Neovim may have synced this repository.
      if open_issues[database] then query_open_issues(normalized, finish) else finish() end
    end
    rpc.github.issue_sync(params, complete, function(value) sync_progress(context, value) end)
  end)
end

---@param cwd string?
---@param repo string
---@param opts? GithubIssueSyncOptions
function M.ensure_repo(cwd, repo, opts)
  local repo = normalize_repo(repo)
  if not repo then return end
  opts = opts or {}
  if opts.remember_cwd == true then repo_cache.remember_cwd_repo(cwd, repo) end
  -- A picker opened during background synchronization waits for its result.
  local pending = in_flight[M.db_path(repo)]
  if pending and not opts.manual and opts.on_complete then
    pending.listeners = pending.listeners or {}
    table.insert(pending.listeners, opts.on_complete)
    return
  end
  M.sync_repo(cwd, repo, opts)
end

---Refresh the list after an edit, even during the usual freshness window.
---@param cwd string
---@param repository {hostname:string, owner:string, name:string}
function M.after_save(cwd, repository)
  if repository.hostname ~= repo_cache.hostname() then return end
  M.ensure_repo(cwd, repository.owner .. "/" .. repository.name, { manual = true })
end

---Sync the working directory's repository now.
---@param opts? { scope?: "open"|"all" }
function M.sync_current(opts)
  local cwd = vim.fn.getcwd()
  opts = vim.tbl_extend("force", opts or {}, { manual = true })
  local repo = repo_cache.repo_for_cwd(cwd)
  if repo then M.ensure_repo(cwd, repo, opts) return end
  require("github.gh").current_repo_async(cwd, function(result)
    if not result.ok then
      notify("Could not resolve current GitHub repo:\n" .. result.message)
      return
    end
    repo_cache.remember_cwd_repo(cwd, result.repo)
    M.ensure_repo(cwd, result.repo, opts)
  end)
end

---Delete a repository's cached files, then forget its loaded issues and pending metadata.
---@param repo string?
---@param callback? fun(deleted: boolean, failure: string?)
function M.delete_repo(repo, callback)
  callback = callback or function() end
  local normalized = repo_cache.normalize_repo(repo)
  if not normalized then callback(false) return end
  local directory = repo_cache.repo_dir(normalized)
  rpc.github.issue_list({
    database = vim.fs.joinpath(directory, "issues", "issues.sqlite"),
    repo = normalized,
    request = { operation = "delete_cache" },
  }, function(value, failure)
    if not failure and (type(value) ~= "table" or type(value.deleted) ~= "boolean") then
      failure = "Forge cache deletion returned an invalid result"
    end
    if failure then
      vim.notify("GitHub cache deletion failed for " .. normalized .. ":\n" .. failure,
        vim.log.levels.ERROR, { title = "GitHub" })
      callback(false, failure)
      return
    end
    if repo_cache.repo_dir(normalized) == directory then
      repo_users.forget(normalized)
      open_issues[M.db_path(normalized)] = nil
    end
    callback(value.deleted)
  end)
end

---Delete the caches for a repository, the working directory's repository, and the directory itself.
---@param repo string?
---@param cwd string
---@param callback fun(deleted_count: integer, failure: string?)
function M.delete_current(repo, cwd, callback)
  local mapping_path = repo_cache.cwd_dir(cwd)
  local mapped_repo = repo_cache.repo_for_cwd(cwd)
  local repositories = { repo_cache.normalize_repo(repo) }
  if mapped_repo and (not repositories[1] or mapped_repo:lower() ~= repositories[1]:lower()) then
    repositories[#repositories + 1] = mapped_repo
  end
  local deleted = 0
  local function delete_next(position)
    if repo_cache.cwd_dir(cwd) ~= mapping_path or repo_cache.repo_for_cwd(cwd) ~= mapped_repo then
      local failure = "GitHub cache context changed during deletion"
      vim.notify(failure, vim.log.levels.ERROR, { title = "GitHub" })
      callback(deleted, failure)
      return
    end
    if not repositories[position] then
      local removed, failure = repo_cache.delete_cwd(cwd)
      callback(deleted + (removed and 1 or 0), failure)
      return
    end
    M.delete_repo(repositories[position], function(removed, failure)
      if failure then callback(deleted, failure) return end
      if removed then deleted = deleted + 1 end
      delete_next(position + 1)
    end)
  end
  delete_next(1)
end

function M._set_progress_enabled_for_test(enabled)
  progress_enabled = enabled == true
end

function M._reset_for_test()
  for key in pairs(progress_by_repo) do close_progress(key) end
  progress_by_repo = {}
  in_flight = {}
  open_issues = {}
  notified = {}
  invalid_repos = {}
  hostname_by_cwd = {}
  progress_enabled = true
  notifier_failed = false
end

return M
