---@alias ForgeGhCommand string[]

---@class ForgeGhAsyncResult
---@field code integer
---@field stdout string
---@field stderr string
---@field output string

---@alias ForgeGhTextCallback fun(result: ForgeGhAsyncResult)

---@class ForgeGhProvider
---@field system_async? fun(command: ForgeGhCommand, input: string?, cb: ForgeGhTextCallback, cwd?: string)

---@class ForgeGhPRFile
---@field path string
---@field additions integer
---@field deletions integer
---@field changeType? string
---@field status? string

---@class ForgeGhRequestedReviewer
---@field login string
---@field is_code_owner? boolean
---@field kind? string

---@class ForgeGhMilestone
---@field number integer
---@field title string
---@field state? string
---@field url? string

---@class ForgeGhPRCommit
---@field oid string
---@field messageHeadline? string
---@field committedDate? string
---@field authoredDate? string

---@class ForgeGhPR
---@field snapshot? table
---@field id? string
---@field number integer
---@field title string
---@field body string
---@field url string
---@field repo? string
---@field headRefName string
---@field headRefOid? string
---@field commits ForgeGhPRCommit[]
---@field files ForgeGhPRFile[]
---@field changedFiles integer
---@field additions integer
---@field deletions integer
---@field requestedReviewers? ForgeGhRequestedReviewer[]
---@field milestone? ForgeGhMilestone
---@field isDraft boolean
---@field state string
---@field createdAt? string
---@field updatedAt? string
---@field closedAt? string

---@class ForgeGhPRResult
---@field ok boolean
---@field pr? ForgeGhPR
---@field message? string
---@field code? integer
---@field unavailable? boolean

---@class ForgeGhPRListResult
---@field ok boolean
---@field prs? ForgeGhPR[]
---@field message? string
---@field code? integer
---@field unavailable? boolean

---@class ForgeGhPRCheck
---@field name string
---@field status string
---@field conclusion? string
---@field state string
---@field url? string
---@field workflow_name? string
---@field started_at? string
---@field completed_at? string

---@class ForgeGhReviewCommentReply
---@field remote_id integer?
---@field remote_node_id string?
---@field review_id integer?
---@field review_node_id string?
---@field review_state string?
---@field body string
---@field viewer_did_author? boolean
---@field user? string
---@field created_at? string
---@field updated_at? string
---@field url? string

---@class ForgeGhPendingReviewComment
---@field remote_id integer?
---@field remote_node_id string?
---@field review_id integer?
---@field review_node_id string?
---@field review_state string?
---@field body string
---@field viewer_did_author? boolean
---@field path string
---@field line integer?
---@field start_line integer?
---@field position integer?
---@field side string?
---@field user? string
---@field created_at? string
---@field updated_at? string
---@field url? string
---@field resolved? boolean
---@field outdated? boolean
---@field replies? ForgeGhReviewCommentReply[]

---@class ForgeGhIssueComment
---@field remote_id integer?
---@field remote_node_id string?
---@field body string
---@field viewer_did_author? boolean
---@field user? string
---@field created_at? string
---@field updated_at? string
---@field url? string

---@class ForgeGhSubmittedReview
---@field id integer
---@field node_id string
---@field state string
---@field body string
---@field viewer_did_author? boolean
---@field user? string
---@field created_at? string
---@field updated_at? string
---@field submitted_at? string
---@field commit_id? string
---@field url? string
---@field comments? ForgeGhPendingReviewComment[]

---@class ForgeGhModule
---@field _provider ForgeGhProvider?
---@field [string] any

---@type ForgeGhModule
local M = {}


local default_timeout_ms = 5000
local timeout_ms = default_timeout_ms

local pr_json_fields = table.concat({
  "id",
  "number",
  "author",
  "assignees",
  "labels",
  "title",
  "body",
  "url",
  "headRefName",
  "headRefOid",
  "baseRefOid",
  "baseRefName",
  "headRepository",
  "headRepositoryOwner",
  "commits",
  "files",
  "changedFiles",
  "additions",
  "deletions",
  "reviewRequests",
  "milestone",
  "isDraft",
  "state",
  "createdAt",
  "updatedAt",
  "closedAt",
}, ",")

local pr_list_json_fields = table.concat({
  "id",
  "number",
  "title",
  "body",
  "url",
  "headRefName",
  "headRefOid",
  "baseRefOid",
  "baseRefName",
  "headRepository",
  "headRepositoryOwner",
  "state",
  "isDraft",
  "createdAt",
  "updatedAt",
  "closedAt",
}, ",")

---@param provider ForgeGhProvider?
function M.set_provider(provider)
  M._provider = provider
end

function M.reset_provider()
  M._provider = nil
end

---@param value integer
function M.set_timeout_ms(value)
  timeout_ms = math.max(1, tonumber(value) or default_timeout_ms)
end

function M.reset_timeout_ms()
  timeout_ms = default_timeout_ms
end

---@param stdout string?
---@param stderr string?
---@return string
local function system_output(stdout, stderr)
  stdout = tostring(stdout or "")
  stderr = tostring(stderr or "")
  if stdout == "" then return stderr end
  if stderr == "" then return stdout end
  local separator = stdout:sub(-1) == "\n" and "" or "\n"
  return stdout .. separator .. stderr
end

---@param command ForgeGhCommand
---@param input string?
---@param cwd string?
---@param cb ForgeGhTextCallback
---@param deadline_ms? integer
local function system_text_async(command, input, cwd, cb, deadline_ms)
  local provider = M._provider
  if provider and provider.system_async then
    provider.system_async(command, input, cb, cwd)
    return
  end

  local completed = false
  local process
  local command_timeout_ms = deadline_ms or timeout_ms

  ---@param result ForgeGhAsyncResult
  local function finish(result)
    if completed then return end
    completed = true
    cb(result)
  end

  local ok, process_or_error = pcall(vim.system, command, {
    text = true,
    stdin = input,
    cwd = cwd,
    stdout = true,
    stderr = true,
  }, function(result)
    vim.schedule(function()
      local stdout = result.stdout or ""
      local stderr = result.stderr or ""
      finish({
        code = result.code or 0,
        stdout = stdout,
        stderr = stderr,
        output = system_output(stdout, stderr),
      })
    end)
  end)
  if ok then
    process = process_or_error
    vim.defer_fn(function()
      if completed then return end
      local message = "gh command timed out after " .. tostring(command_timeout_ms) .. "ms"
      if process and process.kill then pcall(process.kill, process, 15) end
      finish({
        code = -1,
        stdout = "",
        stderr = message,
        output = message,
      })
    end, command_timeout_ms)
  end
  if not ok then
    vim.schedule(function()
      local message = tostring(process_or_error)
      finish({
        code = -1,
        stdout = "",
        stderr = message,
        output = message,
      })
    end)
  end
end

---@param value any
---@return integer
local function as_integer(value)
  return tonumber(value) or 0
end

---@param url? string
---@return string?
function M.repo_from_pr_url(url)
  local owner, repo = tostring(url or ""):match("^https://[^/]+/([^/]+)/([^/]+)/pull/%d+")
  if owner and repo and owner ~= "" and repo ~= "" then return owner .. "/" .. repo end
  return nil
end

local json = require("forge.json")

---@param raw table
---@param fallback? string[]
---@return ForgeGhRequestedReviewer[]
local function normalize_requested_reviewers(raw, fallback)
  local reviewers = {}
  local seen = {}

  ---@param login any
  ---@param metadata? table
  local function add_login(login, metadata)
    local username = tostring(login or ""):gsub("^@", "")
    if username == "" then return end
    local key = username:lower()
    local existing_index = seen[key]
    if existing_index then
      local existing = reviewers[existing_index]
      if metadata and metadata.is_code_owner then existing.is_code_owner = true end
      if metadata and metadata.kind and not existing.kind then existing.kind = metadata.kind end
      return
    end
    seen[key] = #reviewers + 1
    reviewers[#reviewers + 1] = {
      login = username,
      is_code_owner = metadata and metadata.is_code_owner or nil,
      kind = metadata and metadata.kind or nil,
    }
  end

  ---@param value any
  ---@param inherited? table
  ---@return table
  local function reviewer_metadata(value, inherited)
    local metadata = {
      is_code_owner = inherited and inherited.is_code_owner or nil,
      kind = inherited and inherited.kind or nil,
    }
    if type(value) ~= "table" then return metadata end
    if value.is_code_owner == true
      or value.isCodeOwner == true
      or value.asCodeOwner == true
      or value.codeOwner == true
      or tostring(value.reason or ""):upper() == "CODEOWNER"
      or tostring(value.source or ""):upper() == "CODEOWNER"
    then
      metadata.is_code_owner = true
    end
    local kind = value.kind or value.type or value.__typename
    if type(kind) == "string" and kind ~= "" then metadata.kind = kind end
    return metadata
  end

  ---@param value any
  ---@param inherited? table
  local function collect(value, inherited)
    local metadata = reviewer_metadata(value, inherited)
    if type(value) == "string" then
      add_login(value, metadata)
      return
    end
    if type(value) ~= "table" then return end
    if type(value.login) == "string" then
      add_login(value.login, metadata)
      return
    end
    if type(value.slug) == "string" then
      add_login(value.slug, metadata)
      return
    end
    if value.requestedReviewer then collect(value.requestedReviewer, metadata) end
    if value.requested_reviewer then collect(value.requested_reviewer, metadata) end
    if type(value.nodes) == "table" then collect(value.nodes, metadata) end
    if type(value.edges) == "table" then collect(value.edges, metadata) end
    if type(value.node) == "table" then collect(value.node, metadata) end
    for _, item in ipairs(value) do
      collect(item, metadata)
    end
  end

  if type(raw) == "table" then
    collect(raw.requested_reviewers)
    collect(raw.requestedReviewers)
    collect(raw.reviewRequests)
  end
  if #reviewers == 0 then collect(fallback or {}) end
  return reviewers
end

---@param raw table?
---@return ForgeGhMilestone?
local function normalize_milestone(raw)
  if type(raw) ~= "table" then return nil end
  local title = tostring(raw.title or "")
  if title == "" then return nil end
  return {
    number = as_integer(raw.number),
    title = title,
    state = raw.state,
    url = raw.html_url or raw.url,
  }
end

---@param value any
---@return string
local function normalize_body_text(value)
  return (tostring(value or ""):gsub("\r\n", "\n"):gsub("\r", "\n"))
end

---@param raw table
---@param repo? string
---@return ForgeGhPR
local function normalize_pr(raw, repo)
  local files = {}
  for _, file in ipairs(type(raw.files) == "table" and raw.files or {}) do
    files[#files + 1] = {
      path = tostring(file.path or file.filename or ""),
      additions = as_integer(file.additions),
      deletions = as_integer(file.deletions),
      changeType = file.changeType,
      status = file.status,
    }
  end

  local commits = {}
  for _, commit in ipairs(type(raw.commits) == "table" and raw.commits or {}) do
    commits[#commits + 1] = {
      oid = tostring(commit.oid or ""),
      messageHeadline = commit.messageHeadline,
      committedDate = commit.committedDate,
      authoredDate = commit.authoredDate,
    }
  end

  local normalized_repo = repo or M.repo_from_pr_url(raw.url)
  local state = tostring(raw.state or ""):upper()
  if state == "" then state = raw.closed == true and "CLOSED" or "OPEN" end
  return {
    snapshot = type(raw.id) == "string" and type(raw.body) == "string"
      and type(raw.reviewRequests) == "table" and type(raw.commits) == "table" and vim.deepcopy(raw) or nil,
    id = type(raw.id) == "string" and raw.id or nil,
    number = as_integer(raw.number),
    title = tostring(raw.title or ""),
    body = normalize_body_text(raw.body),
    url = tostring(raw.url or ""),
    repo = normalized_repo,
    headRefName = tostring(raw.headRefName or ""),
    headRefOid = raw.headRefOid,
    commits = commits,
    files = files,
    changedFiles = as_integer(raw.changedFiles),
    additions = as_integer(raw.additions),
    deletions = as_integer(raw.deletions),
    requestedReviewers = normalize_requested_reviewers(raw),
    milestone = normalize_milestone(raw.milestone),
    isDraft = raw.isDraft == true or raw.is_draft == true,
    state = state,
    createdAt = raw.createdAt or raw.created_at,
    updatedAt = raw.updatedAt or raw.updated_at,
    closedAt = raw.closedAt or raw.closed_at,
  }
end

---@param number? integer|string
---@param repo? string
---@return ForgeGhCommand
local function pr_view_command(number, repo)
  local command = { "gh", "pr", "view" }
  if number and tostring(number) ~= "" then
    command[#command + 1] = tostring(number)
  end
  vim.list_extend(command, { "--json", pr_json_fields })
  if repo and repo ~= "" then vim.list_extend(command, { "--repo", repo }) end
  return command
end

---@param text string
---@return boolean
local function is_no_pr_output(text)
  local normalized = text:lower()
  return normalized:find("no pull request", 1, true) ~= nil
    or normalized:find("no pull requests", 1, true) ~= nil
    or normalized:find("could not find a pull request", 1, true) ~= nil
end

---@param text string
---@return boolean
local function is_pr_lookup_unavailable_output(text)
  local normalized = text:lower()
  return normalized:find("none of the git remotes configured for this repository correspond to the gh_host environment variable", 1, true) ~= nil
    or normalized:find("try adding a matching remote or unsetting the variable", 1, true) ~= nil
end

---@param cwd string
---@param cb fun(result: ForgeGhPRResult)
function M.current_pr_async(cwd, cb)
  system_text_async(pr_view_command(nil, nil), nil, cwd, function(result)
    if result.code ~= 0 then
      local output = result.output or ""
      if is_no_pr_output(output) then
        cb({ ok = true })
      elseif is_pr_lookup_unavailable_output(output) then
        cb({ ok = true, unavailable = true, message = output })
      else
        cb({ ok = false, message = output ~= "" and output or ("gh exited " .. result.code), code = result.code })
      end
      return
    end

    local decoded = json.decode_table(result.stdout or "")
    if not decoded then
      cb({ ok = false, message = "gh pr view returned invalid JSON", code = result.code })
      return
    end

    cb({ ok = true, pr = normalize_pr(decoded) })
  end)
end

---@param branch string
---@param repo? string
---@return ForgeGhCommand
local function pr_list_command(branch, repo)
  local command = {
    "gh", "pr", "list",
    "--head", branch,
    "--state", "all",
    "--limit", "100",
    "--json", pr_list_json_fields,
  }
  if repo and repo ~= "" then vim.list_extend(command, { "--repo", repo }) end
  return command
end

--- List every PR for one branch so callers can apply lifecycle selection policy.
---@param cwd string
---@param branch string
---@param repo? string
---@param cb fun(result: ForgeGhPRListResult)
function M.prs_for_branch_async(cwd, branch, repo, cb)
  if type(branch) ~= "string" or branch == "" or branch == "HEAD" then
    cb({ ok = false, message = "PR lookup requires a named branch", code = 1 })
    return
  end
  system_text_async(pr_list_command(branch, repo), nil, cwd, function(result)
    if result.code ~= 0 then
      local output = result.output or ""
      if is_no_pr_output(output) then
        cb({ ok = true, prs = {} })
      elseif is_pr_lookup_unavailable_output(output) then
        cb({ ok = true, unavailable = true, message = output })
      else
        cb({ ok = false, message = output ~= "" and output or ("gh exited " .. result.code), code = result.code })
      end
      return
    end

    local decoded = json.decode_table(result.stdout or "")
    if not decoded then
      cb({ ok = false, message = "gh pr list returned invalid JSON", code = result.code })
      return
    end
    local prs = {}
    for _, raw in ipairs(decoded) do
      if type(raw) == "table" then prs[#prs + 1] = normalize_pr(raw, repo) end
    end
    cb({ ok = true, prs = prs })
  end)
end

---@param cwd string
---@param number integer|string
---@param repo? string
---@param cb fun(result: ForgeGhPRResult)
function M.pr_async(cwd, number, repo, cb)
  system_text_async(pr_view_command(number, repo), nil, cwd, function(result)
    if result.code ~= 0 then
      cb({ ok = false, message = result.output ~= "" and result.output or ("gh exited " .. result.code), code = result.code })
      return
    end

    local decoded = json.decode_table(result.stdout or "")
    if not decoded then
      cb({ ok = false, message = "gh pr view returned invalid JSON", code = result.code })
      return
    end

    cb({ ok = true, pr = normalize_pr(decoded, repo) })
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
    system_text_async(command, nil, cwd, function(result)
      if result.code ~= 0 then done(nil, result.output ~= "" and result.output or ("gh exited " .. result.code)) return end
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
    end, math.max(timeout_ms, 30000))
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
  system_text_async(command, nil, cwd, function(result)
    if result.code ~= 0 then
      done(nil, result.output ~= "" and result.output or ("gh exited " .. result.code))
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
  end, math.max(timeout_ms, 30000))
end

return M
