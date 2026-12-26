local M = {}

local metadata_ttl_seconds = 10 * 60
local data_dir_for_test = nil

---@param value string|number?
---@return string
local function path_segment(value)
  local text = vim.trim(tostring(value or ""))
  if text == "" then text = "current" end
  text = text:gsub("[<>:\"/\\|?*%c]", "-"):gsub("^%.+$", "-")
  return text
end

---@param cwd string?
---@return string
local function cwd_key(cwd)
  local key = vim.fs.normalize(cwd or vim.fn.getcwd())
  if vim.fn.has("win32") == 1 then key = key:lower() end
  return vim.fn.sha256(key)
end

---Reduce an owner/repo slug or repository URL to owner/repo.
---@param repo string?
---@return string?
function M.normalize_repo(repo)
  repo = vim.trim(tostring(repo or ""))
  if repo == "" then return nil end
  repo = repo:gsub("^https://[^/]+/", ""):gsub("%.git$", "")
  local owner, name = repo:match("^([^/]+)/([^/]+)$")
  if not owner then return nil end
  return owner .. "/" .. name
end

---@param path string
---@return table?
local function read_json(path)
  if vim.uv.fs_stat(path) == nil then return nil end
  local ok, lines = pcall(vim.fn.readfile, path)
  if not ok then return nil end
  local decoded_ok, decoded = pcall(vim.json.decode, table.concat(lines, "\n"))
  if decoded_ok and type(decoded) == "table" then return decoded end
  return nil
end

---@param path string
---@param payload table
---@return string? error
local function write_json(path, payload)
  local directory = vim.fs.dirname(path)
  local mkdir_ok, mkdir_result = pcall(vim.fn.mkdir, directory, "p")
  if not mkdir_ok or mkdir_result == 0 then return "Could not create cache directory: " .. directory end
  local encode_ok, encoded = pcall(vim.json.encode, payload)
  if not encode_ok then return "Could not encode cache JSON" end
  local write_ok, write_result = pcall(vim.fn.writefile, { encoded }, path)
  if not write_ok or write_result ~= 0 then return "Could not write cache file: " .. path end
  return nil
end

---@param path string
---@return boolean
---@return string? failure
local function delete_dir(path)
  if vim.uv.fs_stat(path) == nil then return false end
  local succeeded, status = pcall(vim.fn.delete, path, "rf")
  if not succeeded or status ~= 0 then
    local failure = "Could not delete GitHub cache directory: " .. path .. " (" .. tostring(status) .. ")"
    vim.notify(failure, vim.log.levels.ERROR, { title = "GitHub" })
    return false, failure
  end
  return true
end

---@param path string
---@return boolean
local function delete_file(path)
  if vim.uv.fs_stat(path) == nil then return false end
  return vim.fn.delete(path) == 0
end

---@param path string?
function M.set_data_dir_for_test(path)
  data_dir_for_test = path
end

---@return string
function M.base_dir()
  return data_dir_for_test or vim.fs.joinpath(vim.fn.stdpath("data"), "forge", "github")
end

---@return string
function M.hostname()
  return (vim.env.GH_HOST or "github.com"):lower()
end

---@param hostname string?
---@return string
local function host_dir(hostname)
  hostname = (hostname or M.hostname()):lower()
  local encoded = hostname:gsub("[^%w.-]", function(byte) return ("%%%02X"):format(byte:byte()) end)
  if encoded == "" or encoded:match("^%.+$") then error("Invalid GitHub hostname") end
  return vim.fs.joinpath(M.base_dir(), encoded)
end

---@param repo string
---@param hostname string?
---@return string
function M.repo_dir(repo, hostname)
  local normalized = M.normalize_repo(repo) or "unknown/current"
  local parts = { host_dir(hostname), "repos" }
  for _, segment in ipairs(vim.split(normalized, "/", { plain = true, trimempty = true })) do
    parts[#parts + 1] = path_segment(segment)
  end
  return vim.fs.joinpath(unpack(parts))
end

---@param cwd string?
---@return string
function M.cwd_dir(cwd)
  return vim.fs.joinpath(host_dir(), "cwd", cwd_key(cwd))
end

---@param cwd string?
---@return string
function M.cwd_repo_path(cwd)
  return vim.fs.joinpath(M.cwd_dir(cwd), "repo.json")
end

---@param cwd string?
---@return string?
function M.repo_for_cwd(cwd)
  local decoded = read_json(M.cwd_repo_path(cwd))
  return decoded and M.normalize_repo(decoded.repo) or nil
end

---@param cwd string?
---@param repo string?
function M.remember_cwd_repo(cwd, repo)
  local normalized = M.normalize_repo(repo)
  if not normalized then return end
  write_json(M.cwd_repo_path(cwd), {
    repo = normalized,
    updated_at = os.time(),
  })
end

---@param cwd string?
---@param repo? string
---@return boolean
function M.clear_cwd_repo(cwd, repo)
  local mapped_repo = M.repo_for_cwd(cwd)
  if not mapped_repo then return false end
  local normalized = M.normalize_repo(repo)
  if normalized and mapped_repo ~= normalized then return false end
  return delete_file(M.cwd_repo_path(cwd))
end

---@param cwd string?
---@return string
function M.open_pr_path(cwd)
  return vim.fs.joinpath(M.cwd_dir(cwd), "open-pr.json")
end

---@param cwd string?
---@return string?
function M.get_base_branch(cwd)
  local decoded = read_json(M.open_pr_path(cwd))
  local branch = decoded and decoded.base_branch
  if type(branch) == "string" and branch ~= "" then return branch end
  return nil
end

---@param cwd string?
---@param branch string
---@return string?
function M.set_base_branch(cwd, branch)
  return write_json(M.open_pr_path(cwd), {
    base_branch = branch,
    updated_at = os.time(),
  })
end

---@param repo string
---@return string
function M.metadata_path(repo)
  return vim.fs.joinpath(M.repo_dir(repo), "metadata.json")
end

---@param repo string?
---@return table?
function M.read_metadata(repo)
  local normalized = M.normalize_repo(repo)
  if not normalized then return nil end
  local metadata = read_json(M.metadata_path(normalized))
  if not metadata or type(metadata.repo) ~= "string" or metadata.repo:lower() ~= normalized:lower()
    or (metadata.hostname ~= nil and metadata.hostname ~= vim.NIL and metadata.hostname ~= M.hostname())
    or type(metadata.contributors) ~= "table" then return nil end
  return metadata
end

---@param repo string?
---@return table[]
function M.contributors(repo)
  local metadata = M.read_metadata(repo)
  local contributors = metadata and metadata.contributors or nil
  if type(contributors) ~= "table" then return {} end
  return contributors
end

---@param repo string?
---@return boolean
function M.metadata_fresh(repo)
  local metadata = M.read_metadata(repo)
  local fetched_at = tonumber(metadata and metadata.fetched_at)
  if not fetched_at then return false end
  local elapsed = os.time() - fetched_at
  return elapsed >= 0 and elapsed < metadata_ttl_seconds
end

---@param cwd string?
---@return boolean
---@return string? failure
function M.delete_cwd(cwd)
  return delete_dir(M.cwd_dir(cwd))
end

---@param buf integer?
---@return string?
function M.buffer_repo(buf)
  buf = buf or vim.api.nvim_get_current_buf()
  local ok, repo = pcall(function() return vim.b[buf].github_repo end)
  return ok and M.normalize_repo(repo) or nil
end

---@param buf integer?
---@param repo? string
function M.enable_user_suggestions(buf, repo)
  buf = buf or vim.api.nvim_get_current_buf()
  if repo and repo ~= "" then vim.b[buf].github_repo = repo end
  vim.b[buf].github_user_suggestions = true
  vim.b[buf].forge_pr_reviewer_suggestions = true
end

---@param buf integer?
---@return boolean
function M.user_suggestions_enabled(buf)
  buf = buf or vim.api.nvim_get_current_buf()
  local ok, enabled = pcall(function()
    return vim.b[buf].github_user_suggestions or vim.b[buf].forge_pr_reviewer_suggestions
  end)
  return ok and enabled == true
end

---Resolve the buffer's repository, falling back to the working directory.
---@param buf integer?
---@param cwd? string
---@return string?
function M.active_repo(buf, cwd)
  return M.buffer_repo(buf) or M.repo_for_cwd(cwd or vim.fn.getcwd())
end

return M
