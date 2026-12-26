---Run every GitHub CLI command and check its reply.
local json = require("forge.json")
local process = require("forge.infra.process")

---@class GithubGhBackend
---@field system_async? fun(command: string[], input: string?, callback: fun(result: ForgeProcessResult), cwd?: string)
---@field open_url? fun(url: string): boolean

---@class GithubSubject
---@field kind "issue"|"pr"
---@field number integer
---@field title string
---@field url string
---@field repo string
---@field updated_at string

---@class GithubGhItem : GithubSubject
---@field author string
---@field comments_count integer
---@field state string
---@field is_draft boolean
---@field labels? string[]

---@class GithubGhListResult
---@field ok boolean
---@field items? GithubGhItem[]
---@field message? string

---@class GithubGhPrStatus
---@field ci? "passed"|"failed"|"running"
---@field commit string
---@field branch string
---@field fork boolean

---@class GithubPull
---@field number integer
---@field title string
---@field url string
---@field repo? string
---@field state "OPEN"|"CLOSED"|"MERGED"
---@field snapshot? table Complete reply that Forge can render before it reloads the pull request.

---@class GithubPullResult
---@field ok boolean
---@field pr? GithubPull
---@field message? string
---@field unavailable? boolean True when no Git remote matches the configured GitHub host.

local M = {
  ---@type GithubGhBackend? Replacement for the process and browser in tests.
  _backend = nil,
}

-- Status waits for these replies, so a stalled command must fail.
local lookup_timeout_ms = 5000
local paged_timeout_ms = 30000

---@param command string[]
---@param options ForgeProcessOptions
---@param callback fun(result: ForgeProcessResult)
local function run(command, options, callback)
  if M._backend and M._backend.system_async then
    M._backend.system_async(command, options.input, callback, options.cwd)
    return
  end
  process.run(command, options, callback)
end

---@param result ForgeProcessResult
---@return string
local function command_failure(result)
  local output = vim.trim(result.output or "")
  return output ~= "" and output or "gh exited with code " .. result.code
end

---@param command string[]
---@param cwd string?
---@param callback fun(reply: table?, failure: string?)
local function request_json(command, cwd, callback)
  run(command, { cwd = cwd }, function(result)
    if result.code ~= 0 then callback(nil, command_failure(result)) return end
    local reply = json.decode_table(result.stdout)
    callback(reply, not reply and "gh returned invalid JSON" or nil)
  end)
end

---@param command string[]
---@param repo string?
---@return string[]
local function in_repository(command, repo)
  if repo and repo ~= "" then vim.list_extend(command, { "--repo", repo }) end
  return command
end

---@param values any
---@param key string
---@return string[]
local function names(values, key)
  local result = {}
  for _, value in ipairs(type(values) == "table" and values or {}) do
    result[#result + 1] = value[key]
  end
  return result
end

---@class GithubAuthEntry
---@field login? string
---@field state string
---@field tokenSource? string
---@field scopes? string

---@param callback fun(hosts: table<string, GithubAuthEntry>?, failure?: string)
function M.auth_status_async(callback)
  run({ "gh", "auth", "status", "--active", "--json", "hosts" }, {}, function(result)
    if result.code ~= 0 then
      callback(nil, "gh auth status failed: " .. result.stderr)
      return
    end
    local ok, status = pcall(vim.json.decode, result.stdout)
    local hosts = {}
    if not ok or type(status) ~= "table" or type(status.hosts) ~= "table" then
      callback(nil, "Invalid JSON response from gh auth status")
      return
    end
    for hostname, accounts in pairs(status.hosts) do
      local entry = type(accounts) == "table" and accounts[1]
      if type(hostname) ~= "string" or type(entry) ~= "table" or type(entry.state) ~= "string" then
        callback(nil, "Invalid host entry from gh auth status")
        return
      end
      hosts[hostname:lower()] = entry
    end
    callback(hosts)
  end)
end

---@param cwd string?
---@param callback fun(result: {ok: boolean, repo?: string, message?: string})
function M.current_repo_async(cwd, callback)
  request_json({ "gh", "repo", "view", "--json", "nameWithOwner" }, cwd, function(reply, failure)
    local repo = reply and reply.nameWithOwner
    if type(repo) ~= "string" or repo == "" then
      callback({ ok = false, message = failure or "gh repo view returned no nameWithOwner" })
      return
    end
    callback({ ok = true, repo = repo })
  end)
end

local search_fields = "number,title,url,repository,author,commentsCount,updatedAt,state"

---@param raw table
---@param kind "issue"|"pr"
---@return GithubGhItem
local function search_item(raw, kind)
  local issue = kind == "issue"
  return {
    kind = kind,
    number = raw.number,
    title = raw.title,
    body = issue and raw.body or nil,
    created_at = issue and raw.createdAt or nil,
    url = raw.url,
    repo = raw.repository.nameWithOwner,
    author = raw.author.login,
    comments_count = raw.commentsCount,
    updated_at = raw.updatedAt,
    state = raw.state,
    is_draft = raw.isDraft == true,
    labels = issue and names(raw.labels, "name") or nil,
  }
end

---@param cwd string?
---@param command string[]
---@param kind "issue"|"pr"
---@param callback fun(result: GithubGhListResult)
local function search(cwd, command, kind, callback)
  request_json(command, cwd, function(reply, failure)
    if not reply then callback({ ok = false, message = failure }) return end
    callback({ ok = true, items = vim.tbl_map(function(raw) return search_item(raw, kind) end, reply) })
  end)
end

---The All page searches open issues involving the signed-in user across repositories.
---@param cwd string?
---@param callback fun(result: GithubGhListResult)
function M.search_issues_async(cwd, callback)
  search(cwd, { "gh", "search", "issues", "--involves", "@me", "--state", "open",
    "--json", search_fields .. ",labels,body,createdAt", "-L", "100" }, "issue", callback)
end

---@param role "--author"|"--review-requested"
---@param repo string?
---@return string[]
local function pr_search_command(role, repo)
  return in_repository({ "gh", "search", "prs", role, "@me", "--state", "open",
    "--json", search_fields .. ",isDraft", "-L", "100" }, repo)
end

---@param cwd string?
---@param callback fun(result: GithubGhListResult)
---@param repo? string
function M.search_open_prs_async(cwd, callback, repo)
  search(cwd, pr_search_command("--author", repo), "pr", callback)
end

---@param cwd string?
---@param callback fun(result: GithubGhListResult)
---@param repo? string
function M.search_review_requests_async(cwd, callback, repo)
  search(cwd, pr_search_command("--review-requested", repo), "pr", callback)
end

---GraphQL can return usable rows alongside an error for an inaccessible resource.
---@param cwd string?
---@param query string[]
---@param callback fun(data: table, failure: string?)
local function request_graphql(cwd, query, callback)
  local input = vim.json.encode({ query = table.concat(query, "\n") })
  run({ "gh", "api", "graphql", "--input", "-" }, { input = input, cwd = cwd }, function(result)
    local reply = json.decode_table(result.stdout)
    local failure = not reply and "gh returned invalid JSON" or nil
    local errors = names(reply and reply.errors, "message")
    if #errors > 0 then
      failure = table.concat(errors, "\n")
    elseif result.code ~= 0 then
      failure = command_failure(result)
    end
    local data = reply and reply.data
    callback(type(data) == "table" and data or {}, failure)
  end)
end

local check_states = {
  SUCCESS = "passed", FAILURE = "failed", ERROR = "failed", PENDING = "running", EXPECTED = "running",
}

---Resolve the exact search results in one request, even across repositories.
---@param cwd string?
---@param items {url:string}[]
---@param callback fun(status_by_url: table<string, GithubGhPrStatus>, failure: string?)
function M.pr_status_async(cwd, items, callback)
  if #items == 0 then callback({}) return end
  local query = { "query {" }
  local urls = {}
  for index, item in ipairs(items) do
    urls[index] = item.url
    query[#query + 1] = ("pr%d: resource(url: %s) { ...Status }"):format(index, vim.json.encode(item.url))
  end
  query[#query + 1] = [[}
    fragment Status on PullRequest {
      headRefName isCrossRepository
      commits(last: 1) { nodes { commit { oid statusCheckRollup { state } } } }
    }]]
  request_graphql(cwd, query, function(data, failure)
    local statuses = {}
    for index, url in ipairs(urls) do
      local pull_request = data["pr" .. index]
      local commit = type(pull_request) == "table" and vim.tbl_get(pull_request, "commits", "nodes", 1, "commit")
      if type(commit) == "table" and type(commit.oid) == "string"
        and type(pull_request.headRefName) == "string" and type(pull_request.isCrossRepository) == "boolean" then
        local rollup = commit.statusCheckRollup
        statuses[url] = { ci = type(rollup) == "table" and check_states[rollup.state] or nil, commit = commit.oid,
          branch = pull_request.headRefName, fork = pull_request.isCrossRepository }
      else
        failure = failure or "Missing GitHub pull request status for " .. url
      end
    end
    callback(statuses, failure)
  end)
end

---@class GithubIssueFields
---@field milestone string
---@field assignees string[]
---@field projects string[]
---@field issue_type string

---@param cwd string
---@param items GithubGhItem[]
---@param callback fun(fields:table<string,GithubIssueFields>, failure?:string)
function M.issue_fields_async(cwd, items, callback)
  if #items == 0 then return callback({}) end
  local query = { "query {" }
  for index, item in ipairs(items) do
    query[#query + 1] = ("i%d: resource(url: %s) { ...Fields }"):format(index, vim.json.encode(item.url))
  end
  query[#query + 1] = [[}
    fragment Fields on Issue {
      id
      issueType { name }
      milestone { title }
      assignees(first:100) { nodes { login } }
      projectItems(first:100) { nodes { project { number owner { ... on Organization { login } ... on User { login } } } } }
    }]]
  request_graphql(cwd, query, function(data, failure)
    local fields = {}
    for index, item in ipairs(items) do
      local issue = data["i" .. index]
      if type(issue) == "table" then
        local projects = {}
        local nodes = type(issue.projectItems) == "table" and issue.projectItems.nodes
        for _, node in ipairs(type(nodes) == "table" and nodes or {}) do
          local project = type(node) == "table" and node.project
          if type(project) == "table" and type(project.owner) == "table" then
            projects[#projects + 1] = project.owner.login .. "/" .. project.number
          end
        end
        fields[item.url] = {
          node_id = issue.id,
          projects = projects,
          issue_type = type(issue.issueType) == "table" and issue.issueType.name or "",
          milestone = type(issue.milestone) == "table" and issue.milestone.title or "",
          assignees = names(type(issue.assignees) == "table" and issue.assignees.nodes, "login"),
        }
      else
        failure = failure or "Missing GitHub issue fields for " .. item.url
      end
    end
    callback(fields, failure)
  end)
end

local issue_fields = "number,title,body,url,state,stateReason,author,assignees,labels,milestone,comments,"
  .. "createdAt,updatedAt,closedAt"

---Load an issue and its discussion as GitHub returned them.
---@param cwd string
---@param item GithubIssueActionTarget
---@param callback fun(issue: {number:integer, url:string, title:string}?, failure: string?)
function M.issue_view_async(cwd, item, callback)
  local hostname = item.hostname or require("github.repo_cache").hostname()
  request_json({ "gh", "issue", "view", tostring(item.number), "--json", issue_fields,
    "--repo", hostname .. "/" .. item.repo }, cwd, callback)
end

---@param cwd string?
---@param title string
---@param body string
---@param callback fun(result: {ok: boolean, url?: string, message?: string})
function M.create_issue_async(cwd, title, body, callback)
  run({ "gh", "issue", "create", "--title", title, "--body", body }, { cwd = cwd }, function(result)
    if result.code ~= 0 then callback({ ok = false, message = command_failure(result) }) return end
    local url = vim.trim(result.stdout)
    if url == "" then callback({ ok = false, message = "gh issue create returned no issue URL" }) return end
    callback({ ok = true, url = url })
  end)
end

local pull_fields = "id,number,author,assignees,labels,title,body,url,headRefName,headRefOid,baseRefOid,baseRefName,"
  .. "headRepository,headRepositoryOwner,commits,files,changedFiles,additions,deletions,reviewRequests,milestone,"
  .. "isDraft,state,createdAt,updatedAt,closedAt"

---@param raw table
---@param repo? string
---@return GithubPull
local function read_pull(raw, repo)
  return { number = raw.number, title = raw.title, url = raw.url, state = raw.state,
    repo = repo or raw.url:match("^https://[^/]+/([^/]+/[^/]+)/pull/%d+") }
end

---@param output string
---@return boolean
local function no_matching_remote(output)
  output = output:lower()
  return output:find("no git remotes found", 1, true) ~= nil
    or output:find("none of the git remotes configured for this repository correspond to the gh_host environment variable", 1, true) ~= nil
    or output:find("try adding a matching remote or unsetting the variable", 1, true) ~= nil
end

---@param result ForgeProcessResult
---@return string
local function pull_failure(result)
  return result.output ~= "" and result.output or "gh exited " .. result.code
end

---List every PR for one branch so callers can choose by state.
---@param cwd string
---@param branch string
---@param callback fun(result: {ok: boolean, prs?: GithubPull[], message?: string, unavailable?: boolean})
function M.prs_for_branch_async(cwd, branch, callback)
  if branch == "HEAD" then
    callback({ ok = false, message = "PR lookup requires a named branch" })
    return
  end
  local command = { "gh", "pr", "list", "--head", branch, "--state", "all", "--limit", "100",
    "--json", "number,title,url,state" }
  run(command, { cwd = cwd, timeout_ms = lookup_timeout_ms }, function(result)
    if result.code ~= 0 then
      local unavailable = no_matching_remote(result.output)
      callback({ ok = unavailable, unavailable = unavailable, message = pull_failure(result), prs = {} })
      return
    end
    local reply = json.decode_table(result.stdout)
    if not reply then callback({ ok = false, message = "gh pr list returned invalid JSON", prs = {} }) return end
    callback({ ok = true, prs = vim.tbl_map(read_pull, reply) })
  end)
end

---@param cwd string
---@param number integer|string PR number or URL.
---@param repo? string
---@param callback fun(result: GithubPullResult)
function M.pr_async(cwd, number, repo, callback)
  local command = in_repository({ "gh", "pr", "view", tostring(number), "--json", pull_fields }, repo)
  run(command, { cwd = cwd, timeout_ms = lookup_timeout_ms }, function(result)
    if result.code ~= 0 then callback({ ok = false, message = pull_failure(result) }) return end
    local reply = json.decode_table(result.stdout)
    if not reply then callback({ ok = false, message = "gh pr view returned invalid JSON" }) return end
    local found = read_pull(reply, repo)
    found.snapshot = reply
    callback({ ok = true, pr = found })
  end)
end

---@alias ForgePastPull {state:"closed"|"merged", text:string, number:integer, repo:string}

---Find the newest closed or merged PR with the exact original branch tip.
---@param cwd string
---@param tips table<string,string>
---@param done fun(matches:table<string,ForgePastPull>?, failure?:string)
function M.past_pulls_async(cwd, tips, done)
  local pending, matches = {}, {}
  for name in pairs(tips) do pending[#pending + 1] = { name = name } end
  local function fetch()
    if #pending == 0 then done(matches) return end
    local command = { "gh", "api", "graphql", "-F", "owner={owner}", "-F", "name={repo}" }
    local variables = { "$owner:String!", "$name:String!" }
    local fields, batch = {}, {}
    for index = 1, math.min(25, #pending) do
      local item = table.remove(pending)
      batch[index] = item
      local key = "branch" .. index
      variables[#variables + 1] = "$" .. key .. ":String!"
      vim.list_extend(command, { "-f", key .. "=" .. item.name })
      local after = ""
      if item.cursor then
        local cursor = "cursor" .. index
        variables[#variables + 1] = "$" .. cursor .. ":String!"
        vim.list_extend(command, { "-f", cursor .. "=" .. item.cursor })
        after = ",after:$" .. cursor
      end
      fields[index] = key .. ":pullRequests(states:[CLOSED,MERGED],headRefName:$" .. key
        .. ",orderBy:{field:CREATED_AT,direction:DESC},first:100" .. after
        .. "){nodes{headRefOid state title number} pageInfo{hasNextPage endCursor}}"
    end
    local query = "query(" .. table.concat(variables, ",") .. "){repository(owner:$owner,name:$name){"
      .. "nameWithOwner " .. table.concat(fields, " ") .. "}}"
    vim.list_extend(command, { "-f", "query=" .. query })
    run(command, { cwd = cwd, timeout_ms = paged_timeout_ms }, function(result)
      if result.code ~= 0 then done(nil, pull_failure(result)) return end
      local ok, failure = pcall(function()
        local reply = assert(json.decode_table(result.stdout), "Invalid PR history response")
        assert(not reply.errors, vim.inspect(reply.errors))
        for index, item in ipairs(batch) do
          local page = reply.data.repository["branch" .. index]
          assert(vim.islist(page.nodes), "Missing PR history")
          for _, pull in ipairs(page.nodes) do
            assert(type(pull.headRefOid) == "string" and type(pull.title) == "string"
              and (pull.state == "MERGED" or pull.state == "CLOSED"), "Invalid PR history entry")
            if pull.headRefOid == tips[item.name] then
              matches[item.name] = { state = pull.state == "MERGED" and "merged" or "closed", text = pull.title,
                number = pull.number, repo = reply.data.repository.nameWithOwner }
              break
            end
          end
          if not matches[item.name] and page.pageInfo.hasNextPage then
            local cursor = page.pageInfo.endCursor
            assert(type(cursor) == "string" and cursor ~= item.cursor, "Invalid PR history cursor")
            pending[#pending + 1] = { name = item.name, cursor = cursor }
          end
        end
      end)
      if not ok then done(nil, tostring(failure)) return end
      fetch()
    end)
  end
  fetch()
end

---@class ForgeOpenPull
---@field repo string
---@field number integer
---@field title string
---@field headRefName string
---@field headRefOid string
---@field isDraft boolean
---@field isCrossRepository boolean

---@param cwd string
---@param done fun(pulls:ForgeOpenPull[]?, failure?:string)
function M.open_pulls_async(cwd, done)
  local query = [[query($owner:String!, $name:String!, $endCursor:String) {
    repository(owner:$owner, name:$name) {
      nameWithOwner
      pullRequests(first:100, after:$endCursor, states:[OPEN]) {
        nodes { number title headRefName headRefOid isDraft isCrossRepository }
        pageInfo { hasNextPage endCursor }
      }
    }
  }]]
  local command = { "gh", "api", "graphql", "--paginate", "--slurp", "-F", "owner={owner}",
    "-F", "name={repo}", "-f", "query=" .. query }
  run(command, { cwd = cwd, timeout_ms = paged_timeout_ms }, function(result)
    if result.code ~= 0 then
      done(nil, pull_failure(result))
      return
    end
    local ok, pulls = pcall(function()
      local pages = vim.json.decode(result.stdout)
      assert(vim.islist(pages) and #pages > 0, "Missing GitHub PR pages")
      local items = {}
      for _, page in ipairs(pages) do
        assert(not page.errors, vim.inspect(page.errors))
        local nodes = page.data.repository.pullRequests.nodes
        assert(vim.islist(nodes), "Missing GitHub PR list")
        for _, item in ipairs(nodes) do
          assert(type(item.number) == "number" and type(item.title) == "string"
            and type(item.headRefName) == "string" and type(item.headRefOid) == "string"
            and type(item.isDraft) == "boolean" and type(item.isCrossRepository) == "boolean",
            "Invalid GitHub PR summary")
          item.repo = page.data.repository.nameWithOwner
          items[#items + 1] = item
        end
      end
      return items
    end)
    if not ok then done(nil, tostring(pulls)) return end
    done(pulls)
  end)
end

---@param url string
---@return boolean
function M.open_url(url)
  if M._backend and M._backend.open_url then return M._backend.open_url(url) end
  vim.ui.open(url)
  return true
end

return M
