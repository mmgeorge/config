---@class ForgeConfig
---@field text_correction ForgeTextCorrectionConfig
---@field harper ForgeHarperConfig
---@field status_buffer_name string
---@field status_open_target "tab"|"buffer" Destination for files opened from ForgeStatus.
---@field diff_logging boolean
---@field log_level "none"|"error"|"warn"|"info"|"trace"
---@field diff_log_path string?
---@field harness_log_path string?
---@field about_auto_generate boolean
---@field commit_generation table<string, ForgeUtilitySelection> Initial per-provider one-shot settings.
---@field commit_provider? string Initial provider for Utility model requests.
---@field branch_prefix string default prefix for new worktree branches
---@field worktree {repositories: table<string, ForgeWorktreeConfig>}
---@field harness ForgeHarnessConfig
---@field picker ForgePickerConfig
---@field keymaps table<string, table<string, ForgeKeymap>>

---Trusted editor options keyed by the repository directory containing .bare.
---@class ForgeWorktreeConfig
---@field default_branch? string Base branch name or full ref to preselect.
---@field branch_prefix? string Initial text for a new worktree branch.
---@field copy_paths? string[] Literal relative files and directories to copy before setup.
---@field symlink_paths? table<string,string> Checkout name to shared directory name.
---@field setup? string[] Program and arguments to run in a newly created checkout.
---@field layout? ForgeWorktreeTab[] Tabs for new workspaces. The first holds Neovim.

---@class ForgeWorktreeTab
---@field title? string
---@field panes? {direction: "Left"|"Right"|"Top"|"Bottom", size: number}[]

---@class ForgeKeyBinding
---@field [1] string Left-hand side of the mapping.
---@field nowait? boolean Set false to allow longer global shortcuts.

---@alias ForgeKeymap string|ForgeKeyBinding|(string|ForgeKeyBinding)[]|false

---@class ForgeHarnessProviderConfig
---@field command string[]
---@field label string
---@field detail string
---@field selectable? boolean
---@field capability? ForgeProviderCapability

---@alias ForgeProviderCapability table<string, any> Normalized capability object supplied by the provider registry.

---@class ForgeHarnessProviderDescriptor
---@field id string
---@field label string
---@field selectable boolean
---@field command string[]
---@field detail string
---@field capability ForgeProviderCapability
---@field utility_generation? ForgeUtilitySelection

---@class ForgeHarnessProviderRegistry
---@field default_provider string
---@field providers ForgeHarnessProviderDescriptor[]

---@class ForgeHarnessConfig
---@field config_dir? string
---@field provider string?
---@field model string
---@field effort string
---@field buffer_name string
---@field composer_name string
---@field composer_min_height integer
---@field composer_max_height integer
---@field goal_max_turns integer
---@field providers table<string, ForgeHarnessProviderConfig>

---@class ForgePickerConfig
---@field choice_keys string[]
---@field session_keys string[]
---@field max_height integer
---@field input_height integer

---@class ForgeConfigModule
---@field defaults ForgeConfig
---@field options ForgeConfig
---@field setup fun(opts?: ForgeConfig): ForgeConfig
local M = {}

---@class ForgeTextCorrectionConfig
---@field enabled boolean
---@field language string
---@field terminology string[]
---@field project_terms table<string, string[]>
---@field wordlist string|false
---@field assets? {unigram: string, bigram: string}

---@class ForgeHarperConfig
---@field enabled boolean
---@field cmd string[]
---@field settings table
---@field disabled_rules boolean Load and persist global rule overrides.

---@type ForgeConfig
M.defaults = {
  harper = { enabled = true, cmd = { 'harper-ls', '--stdio' },
    disabled_rules = true, settings = {
    dialect = 'American', diagnosticSeverity = 'hint',
    -- Largest exact JSON integer avoids Harper's small default document cutoff.
    maxFileLength = 9007199254740991,
    linters = { SpellCheck = true, SentenceCapitalization = false, SpelledNumbers = false, OkToOkay = false },
  } },
  text_correction = { enabled = true, language = "en-US", terminology = {}, project_terms = {},
    wordlist = require("forge.infra.user_config").spell_wordlist },
  status_buffer_name = "Status",
  status_open_target = "buffer",
  -- Gate non-Harness tracing (ForgeStatus, diffs, PRs, and shared UI work).
  diff_logging = false,
  -- Gate Harness lifecycle and provider-performance tracing.
  log_level = "info",
  diff_log_path = nil,
  harness_log_path = nil,
  about_auto_generate = true,
  commit_generation = {},
  branch_prefix = "matt9222/",
  worktree = { repositories = {} },
  harness = {
    provider = nil,
    model = "default",
    effort = "default",
    buffer_name = "Harness",
    composer_name = "HarnessInput",
    composer_min_height = 3,
    composer_max_height = 12,
    goal_max_turns = 20,
    providers = {},
  },
  picker = {
    choice_keys = require("forge.shared.keymaps").controls.choice_keys,
    session_keys = require("forge.shared.keymaps").controls.session_keys,
    max_height = 24,
    input_height = 3,
  },
  keymaps = require("forge.shared.keymaps").defaults,
}

---@type ForgeConfig
M.options = vim.deepcopy(M.defaults)

---@param worktree {repositories:table<string,ForgeWorktreeConfig>}
function M.validate_worktree(worktree)
  if type(worktree) ~= "table" or type(worktree.repositories) ~= "table" then
    error("worktree.repositories must map repository roots to options")
  end
  for root, repository in pairs(worktree.repositories) do
    if type(root) ~= "string" or not (root:match("^~/") or root:match("^/") or root:match("^%a:[/\\]")
        or root:match("^\\\\")) or type(repository) ~= "table" then
      error("worktree.repositories requires an absolute path or ~/ path for each repository")
    end
    for _, name in ipairs({ "branch_prefix", "default_branch" }) do
      local value = repository[name]
      if value ~= nil and (type(value) ~= "string" or value:find("%c")) then
        error(("worktree %s for %s must be a single line of text"):format(name, root))
      end
    end
    if repository.symlink_paths ~= nil then
      if type(repository.symlink_paths) ~= "table" then error("Expected a symlink_paths map for " .. root) end
      for link, target in pairs(repository.symlink_paths) do
        for _, name in ipairs({ link, target }) do
          if type(name) ~= "string" or name == "" or name == "." or name == ".." or name:find("[/\\:%c]")
            or name:lower() == ".git" or name:lower() == ".bare" or name:find("[. ]$") then
            error("Expected a top-level directory name in symlink_paths for " .. root)
          end
        end
      end
    end
    if repository.copy_paths ~= nil then
      if type(repository.copy_paths) ~= "table" or not vim.islist(repository.copy_paths) then
        error("worktree copy_paths for " .. root .. " must be a list of relative paths")
      end
      for index, path in ipairs(repository.copy_paths) do
        if type(path) ~= "string" or path:find("%z") or path:match("^%a:") then
          error("invalid worktree copy_paths entry for " .. root)
        end
        path = path:gsub("\\", "/")
        for _, component in ipairs(vim.split(path, "/", { plain = true })) do
          if component == "" or component == "." or component == ".." or component:lower() == ".git" then
            error("expected a checkout-relative path outside .git in copy_paths for " .. root .. ": " .. path)
          end
        end
        repository.copy_paths[index] = path
      end
    end
    if repository.layout ~= nil then
      if type(repository.layout) ~= "table" or not vim.islist(repository.layout) then
        error("worktree layout for " .. root .. " must be a list of tabs")
      end
      for _, tab in ipairs(repository.layout) do
        if type(tab) ~= "table" or tab.title ~= nil and type(tab.title) ~= "string"
          or tab.panes ~= nil and (type(tab.panes) ~= "table" or not vim.islist(tab.panes)) then
          error("invalid worktree tab for " .. root)
        end
        for _, pane in ipairs(tab.panes or {}) do
          if type(pane) ~= "table" or not vim.tbl_contains({ "Left", "Right", "Top", "Bottom" }, pane.direction)
            or type(pane.size) ~= "number" or pane.size <= 0 or pane.size >= 1 then
            error("worktree split for " .. root .. " requires a direction and a fractional size")
          end
        end
      end
    end
    local command = repository.setup
    if command ~= nil then
      if type(command) ~= "table" or not vim.islist(command) or #command == 0 or command[1] == "" then
        error("worktree setup for " .. root .. " requires a program and optional arguments")
      end
      for _, argument in ipairs(command) do
        if type(argument) ~= "string" or argument:find("%z") then
          error("worktree setup for " .. root .. " requires string arguments without NUL bytes")
        end
      end
    end
  end
end

---@param opts? ForgeConfig
---@return ForgeConfig
function M.setup(opts)
  local function merge(default, override)
    if override == nil then return vim.deepcopy(default) end
    if type(default) ~= "table" or type(override) ~= "table" then return vim.deepcopy(override) end
    if vim.islist(default) or vim.islist(override) then return vim.deepcopy(override) end
    local result = vim.deepcopy(default)
    for key, value in pairs(override) do result[key] = merge(default[key], value) end
    return result
  end
  local options = (opts == nil or vim.tbl_isempty(opts)) and vim.deepcopy(M.defaults) or merge(M.defaults, opts)
  M.validate_worktree(options.worktree)
  if not vim.tbl_contains({ "none", "error", "warn", "info", "trace" }, options.log_level) then
    error("log_level must be none, error, warn, info, or trace")
  end
  local correction = options.text_correction
  if type(options.harper)~='table' or type(options.harper.enabled)~='boolean'
    or type(options.harper.cmd)~='table' or not vim.islist(options.harper.cmd) or #options.harper.cmd==0
    or type(options.harper.settings)~='table' then error('harper requires enabled, cmd, and settings') end
  for _,argument in ipairs(options.harper.cmd) do
    if type(argument)~='string' or argument=='' then error('harper cmd must contain nonempty strings') end
  end
  if type(options.harper.disabled_rules) ~= "boolean" then
    error("harper.disabled_rules must be a boolean")
  end
  if type(correction) ~= "table" or type(correction.enabled) ~= "boolean" or correction.language ~= "en-US" then
    error("text_correction requires enabled boolean and language en-US")
  end
  local function validate_terms(terms)
    if type(terms) ~= "table" or not vim.islist(terms) then error("text_correction terminology must be a list") end
    for _, term in ipairs(terms) do
      if type(term) ~= "string" or term == "" or term:find("%s") then error("text_correction terms must be individual nonempty words") end
    end
  end
  validate_terms(correction.terminology)
  if correction.wordlist~=false and (type(correction.wordlist)~="string" or correction.wordlist=="") then
    error("text_correction wordlist must be a nonempty path or false")
  end
  if type(correction.project_terms) ~= "table" then error("text_correction project_terms must be a map") end
  for root, terms in pairs(correction.project_terms) do
    if type(root) ~= "string" or root == "" then error("text_correction project keys must be paths") end
    validate_terms(terms)
  end
  if correction.assets ~= nil then
    if type(correction.assets) ~= "table" then error("text_correction assets must contain unigram and bigram paths") end
    for _, name in ipairs({ "unigram", "bigram" }) do
      if type(correction.assets[name]) ~= "string" or correction.assets[name] == "" then
        error("text_correction assets require a nonempty " .. name .. " path")
      end
    end
    for name in pairs(correction.assets) do
      if name ~= "unigram" and name ~= "bigram" then error("unknown text_correction asset: " .. tostring(name)) end
    end
  end
  if options.status_open_target ~= "tab" and options.status_open_target ~= "buffer" then
    error('status_open_target must be "tab" or "buffer"')
  end
  local question_key_set = {}
  for _, key in ipairs(options.picker.choice_keys or {}) do
    if key == "a" or key == "o" then
      error(('picker.choice_keys cannot contain reserved key "%s"'):format(key))
    end
    if question_key_set[key] then error("picker.choice_keys must be unique") end
    question_key_set[key] = true
  end
  if vim.tbl_isempty(question_key_set) then error("picker.choice_keys cannot be empty") end
  M.options = options
  M.harness_provider_explicit = opts ~= nil and opts.harness ~= nil and opts.harness.provider ~= nil
  return M.options
end

return M
