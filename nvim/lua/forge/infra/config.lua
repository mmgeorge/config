---@class ForgeConfig
---@field text_correction ForgeTextCorrectionConfig
---@field harper ForgeHarperConfig
---@field status_buffer_name string
---@field status_open_target "tab"|"buffer" Destination for files opened from ForgeStatus.
---@field pr_buffer_name string
---@field debug_notifications boolean
---@field diff_logging boolean
---@field log_level "none"|"error"|"warn"|"info"|"trace"
---@field harness_logging? boolean Legacy configuration migrated to log_level.
---@field diff_log_path string?
---@field harness_log_path string?
---@field perf_slow_threshold_ms number
---@field perf_sample_rate number
---@field pr_lookup_mode? "real"|"mock-delay"
---@field pr_mock_delay_ms? integer
---@field status_cursor_prewarm boolean
---@field status_cursor_prewarm_max_hunks integer max hunks warmed per cursor-driven file prewarm; 0 disables file prewarm
---@field status_diff_viewport_enabled boolean
---@field status_diff_viewport_threshold integer
---@field status_diff_viewport_overscan integer
---@field about_auto_generate boolean
---@field commit_generation table<string, ForgeBackgroundSelection> Initial per-provider one-shot settings.
---@field commit_provider? string Initial provider for Utility model requests.
---@field background_generation table<string, ForgeBackgroundSelection> Per-provider settings for Background generation.
---@field background_provider? string Provider for Background generation until `/config` saves another; nil uses the registry default.
---@field walkthrough_inventory "sem"|false compute inventory with Sem or disable it
---@field branch_prefix string default prefix for branches created with `bc`; a repo's .forge.json may override it
---@field worktree {repositories: table<string, ForgeWorktreeConfig>}
---@field harness ForgeHarnessConfig
---@field picker ForgePickerConfig
---@field keymaps ForgeKeymapConfig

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

--- Per-repository config read from `<repo root>/.forge.json`.
---@class ForgeRepoConfig
---@field branch_prefix? string
---@field declaration_line_width? integer preferred declaration formatting width, default 80; zero uses one column

---@alias ForgeKeymap string|string[]|false

---@class ForgeFormKeymapConfig
---@field save ForgeKeymap
---@field previous_value ForgeKeymap
---@field next_value ForgeKeymap
---@field reload ForgeKeymap
---@field close ForgeKeymap
---@field help ForgeKeymap

---@class ForgeStatusKeymapConfig
---@field close ForgeKeymap
---@field refresh ForgeKeymap
---@field toggle ForgeKeymap
---@field collapse_parent ForgeKeymap
---@field visual_line_with_gutter ForgeKeymap
---@field stage ForgeKeymap
---@field unstage ForgeKeymap
---@field ignore ForgeKeymap
---@field stash_activate ForgeKeymap
---@field stash_save ForgeKeymap
---@field stash_new ForgeKeymap
---@field stash_apply ForgeKeymap
---@field stash_pop ForgeKeymap
---@field stash_drop ForgeKeymap
---@field stash_restore ForgeKeymap
---@field discard ForgeKeymap
---@field open ForgeKeymap
---@field commit ForgeKeymap
---@field regenerate_about ForgeKeymap
---@field push ForgeKeymap
---@field pull ForgeKeymap
---@field pr ForgeKeymap
---@field branch_create ForgeKeymap
---@field worktree_new ForgeKeymap
---@field worktree_branch ForgeKeymap
---@field worktree_open ForgeKeymap
---@field browse ForgeKeymap
---@field walkthrough ForgeKeymap
---@field review ForgeKeymap
---@field help ForgeKeymap

---@class ForgeReviewKeymapConfig
---@field viewed ForgeKeymap mark the file under the cursor as viewed
---@field unviewed ForgeKeymap move the file under the cursor back to unviewed
---@field comment ForgeKeymap add a comment on the selection/line, or edit the comment under the cursor
---@field delete ForgeKeymap delete the comment under the cursor
---@field next_comment ForgeKeymap jump to the next comment
---@field prev_comment ForgeKeymap jump to the previous comment
---@field walkthrough_generate ForgeKeymap ask the active Harness session to write the pull request walkthrough
---@field walkthrough_next ForgeKeymap jump to the next walkthrough comment
---@field walkthrough_previous ForgeKeymap jump to the previous walkthrough comment
---@field sync ForgeKeymap sync dirty review comments to GitHub
---@field submit ForgeKeymap submit the review to GitHub

---@class ForgeHarnessKeymapConfig
---@field visual_line_with_gutter ForgeKeymap
---@field ask ForgeKeymap quote the timeline selection in the composer
---@field submit ForgeKeymap
---@field queue ForgeKeymap
---@field steer ForgeKeymap
---@field retry_saved ForgeKeymap
---@field collapse_saved ForgeKeymap
---@field fork_saved ForgeKeymap
---@field fork_saved_at ForgeKeymap
---@field usage_saved ForgeKeymap
---@field cancel ForgeKeymap
---@field edit_queued ForgeKeymap
---@field next_queued ForgeKeymap
---@field toggle_write ForgeKeymap
---@field previous_prompt ForgeKeymap
---@field next_prompt ForgeKeymap
---@field history_previous ForgeKeymap
---@field history_next ForgeKeymap
---@field delete_completed_path ForgeKeymap
---@field toggle_activity ForgeKeymap
---@field open_active ForgeKeymap
---@field fork_at ForgeKeymap
---@field aside ForgeKeymap
---@field open_artifact ForgeKeymap
---@field compact ForgeKeymap
---@field status_details ForgeKeymap
---@field agent? ForgeKeymap
---@field rename_session ForgeKeymap
---@field sessions ForgeKeymap
---@field last_session ForgeKeymap
---@field open_timeline ForgeKeymap
---@field timeline_back ForgeKeymap
---@field reopen_question ForgeKeymap
---@field model ForgeKeymap
---@field effort_down ForgeKeymap
---@field effort_up ForgeKeymap
---@field close ForgeKeymap
---@field help ForgeKeymap

---@class ForgeDiffKeymapConfig
---@field toggle_adds ForgeKeymap
---@field toggle_deletes ForgeKeymap
---@field toggle_modified ForgeKeymap
---@field toggle_comments ForgeKeymap
---@field toggle_types ForgeKeymap
---@field toggle_visibility ForgeKeymap
---@field toggle_presentation ForgeKeymap
---@field toggle_context ForgeKeymap
---@field goto_extraction ForgeKeymap
---@field toggle_tree_sitter_diff ForgeKeymap
---@field toggle_rename_references ForgeKeymap
---@field toggle_imports ForgeKeymap

---@class ForgePlanReviewKeymapConfig
---@field checks ForgeKeymap
---@field walkthrough_next ForgeKeymap
---@field walkthrough_previous ForgeKeymap
---@field toggle_tests ForgeKeymap
---@field toggle_imports ForgeKeymap
---@field delete_tests ForgeKeymap
---@field browse_flow ForgeKeymap
---@field open ForgeKeymap
---@field jump_entity ForgeKeymap
---@field references ForgeKeymap
---@field entity_info ForgeKeymap
---@field rename_entity ForgeKeymap
---@field schema ForgeKeymap
---@field comment ForgeKeymap
---@field accept ForgeKeymap
---@field abort_plan ForgeKeymap
---@field close ForgeKeymap
---@field help ForgeKeymap

---@class ForgePickerKeymapConfig
---@field add_before ForgeKeymap
---@field add_after ForgeKeymap
---@field delete_entry ForgeKeymap
---@field toggle_pin ForgeKeymap
---@field pull_branch ForgeKeymap
---@field pr_worktree ForgeKeymap
---@field issue_actions ForgeKeymap
---@field preview_pr ForgeKeymap
---@field edit_prefixes ForgeKeymap
---@field toggle_prefixes ForgeKeymap
---@field toggle_read ForgeKeymap
---@field mark_done ForgeKeymap
---@field show_done ForgeKeymap
---@field unsubscribe ForgeKeymap
---@field browse ForgeKeymap
---@field refresh ForgeKeymap
---@field archive_entry ForgeKeymap
---@field show_archived ForgeKeymap
---@field switch_scope ForgeKeymap
---@field help ForgeKeymap
---@field search ForgeKeymap
---@field previous ForgeKeymap
---@field next ForgeKeymap
---@field select ForgeKeymap
---@field select_tab ForgeKeymap
---@field feedback ForgeKeymap
---@field comment_answer ForgeKeymap
---@field ask_option ForgeKeymap
---@field return_to_options ForgeKeymap
---@field page_previous ForgeKeymap
---@field page_next ForgeKeymap
---@field scroll_previous ForgeKeymap
---@field scroll_next ForgeKeymap
---@field previous_value ForgeKeymap
---@field next_value ForgeKeymap
---@field next_field ForgeKeymap
---@field previous_field ForgeKeymap
---@field toggle_field ForgeKeymap
---@field focus_input ForgeKeymap
---@field submit_input ForgeKeymap
---@field close ForgeKeymap

---@class ForgeKeymapConfig
---@field github table<string, string|string[]|false>
---@field input_picker table<string, string|string[]|false>
---@field diff ForgeDiffKeymapConfig
---@field form ForgeFormKeymapConfig
---@field status ForgeStatusKeymapConfig
---@field review ForgeReviewKeymapConfig
---@field harness ForgeHarnessKeymapConfig
---@field plan_review ForgePlanReviewKeymapConfig
---@field picker ForgePickerKeymapConfig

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
---@field background_generation? ForgeBackgroundSelection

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
---@field non_git_write_confirm boolean
---@field providers table<string, ForgeHarnessProviderConfig>
---@field backend? string Legacy provider selection migrated by setup.
---@field backends? table<string, ForgeHarnessProviderConfig> Legacy provider settings migrated by setup.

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
---@field disabled_rules string|false

---@type ForgeConfig
M.defaults = {
  harper = { enabled = true, cmd = { 'harper-ls', '--stdio' },
    disabled_rules = require("forge.text.harper_rules").default_path, settings = {
    dialect = 'American', diagnosticSeverity = 'hint',
    -- Largest exact JSON integer avoids Harper's small default document cutoff.
    maxFileLength = 9007199254740991,
    linters = { SpellCheck = true, SentenceCapitalization = false, SpelledNumbers = false, OkToOkay = false },
  } },
  text_correction = { enabled = true, language = "en-US", terminology = {}, project_terms = {},
    wordlist = require("forge.text.wordlist").default_path },
  status_buffer_name = "Status",
  status_open_target = "buffer",
  pr_buffer_name = "ForgePR",
  debug_notifications = false,
  -- Gate non-Harness tracing (ForgeStatus, diffs, PRs, and shared UI work).
  diff_logging = false,
  -- Gate Harness lifecycle and provider-performance tracing.
  log_level = "info",
  diff_log_path = nil,
  harness_log_path = nil,
  perf_slow_threshold_ms = 8,
  perf_sample_rate = 0,
  pr_lookup_mode = "real",
  pr_mock_delay_ms = 5000,
  status_cursor_prewarm = true,
  status_cursor_prewarm_max_hunks = 12,
  status_diff_viewport_enabled = false,
  status_diff_viewport_threshold = 1200,
  status_diff_viewport_overscan = 80,
  about_auto_generate = true,
  background_generation = {},
  commit_generation = {},
  walkthrough_inventory = "sem",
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
    non_git_write_confirm = true,
    providers = {},
  },
  picker = {
    choice_keys = { "n", "e", "i", "l", "u", "y" },
    session_keys = { "n", "e", "a", "i", "l", "u", "o", "y" },
    max_height = 24,
    input_height = 3,
  },
  keymaps = {
    github = {
      edit_message = "E",
      choose = "<CR>",
      close = "q",
      browse = "b",
      preview = "<leader>gp",
      refresh = "R",
      recover = "<leader>R",
      issue_actions = "<leader>o",
      review = "<leader>r",
      help = "?",
      next_field = "]e",
      previous_field = "[e",
      toggle = "<Tab>",
      sync = "<C-s>",
    },
    input_picker = {
      help = "?",
      previous = { "k", "s" },
      next = { "j", "t" },
      up = { "<Up>", "<C-p>" },
      down = { "<Down>", "<C-n>" },
      search = { "/", "i", "u" },
      choose = "<CR>",
      apply = "<C-s>",
      close = { "q", "<Esc>" },
      cancel = "<C-c>",
    },
    diff = {
      toggle_visibility = "<leader>v",
      toggle_presentation = "<leader>x",
      toggle_context = "<leader>w",
      goto_extraction = "gd",
      toggle_tree_sitter_diff = "<leader>u",
      toggle_rename_references = "<leader>N",
      toggle_imports = "<leader>i",
      toggle_adds = "<leader>a",
      toggle_deletes = "<leader>r",
      toggle_modified = "<leader>m",
      toggle_comments = "<leader>c",
      toggle_types = "<leader>t",
    },
    status = {
      close = "q",
      refresh = "R",
      reply = "<leader>gc",
      toggle = "<Tab>",
      collapse_parent = "N",
      next_hunk = "]c",
      previous_hunk = "[c",
      visual_line_with_gutter = "W",
      stage = "S",
      unstage = "U",
      ignore = "I",
      stash_activate = false,
      stash_save = "Z",
      stash_new = "zn",
      stash_apply = "za",
      stash_pop = "zp",
      stash_drop = "J",
      stash_restore = "zu",
      discard = "j",
      ask = "A",
      open = { "o", "<CR>", "." },
      commit = "cc",
      commit_amend = "ca",
      regenerate_about = "<C-a>",
      push = "opp",
      pull = "opP",
      pr = "opr",
      branch_create = "bc",
      worktree_new = "wn",
      worktree_branch = "wb",
      worktree_open = "wo",
      browse = "b",
      walkthrough = "ow",
      review = "or",
      help = "?",
    },
    review = {
      viewed = "S",
      unviewed = "U",
      comment = "C",
      delete = "J",
      next_comment = "y",
      prev_comment = "z",
      walkthrough_generate = "ow",
      walkthrough_next = { "z", "]w" },
      walkthrough_previous = { "y", "[w" },
      sync = "<C-s>",
      final_comment = "cc",
      approve_review = "oY",
      request_review_changes = "oN",
      comment_review = "oC",
    },
    harness = {
      visual_line_with_gutter = "W",
      ask = "A",
      submit = "<C-s>",
      queue = "<C-q>",
      steer = false,
      interrupt = "<C-i>",
      retry_input = "<M-r>",
      retry_saved = "<C-r>",
      collapse_saved = "zc",
      fork_saved = "gF",
      fork_saved_at = "g<C-f>",
      usage_saved = "gU",
      cancel = "<C-c>",
      edit_queued = "<M-s>",
      next_queued = "<M-t>",
      toggle_write = "<S-Tab>",
      previous_prompt = "<C-y>",
      next_prompt = "<C-z>",
      history_previous = { "<Up>", "<M-Up>" },
      history_next = { "<Down>", "<M-Down>" },
      delete_completed_path = false,
      open_active = "<leader>a",
      fork_at = "<leader>f",
      aside = "<leader>b",
      toggle_activity = "<Tab>",
      open_artifact = "<leader>p",
      compact = "<leader>c",
      status_details = false,
      rename_session = "<leader>g",
      sessions = "<leader>s",
      last_session = "<leader>l",
      background = false,
      open_timeline = { "<CR>", "." },
      timeline_back = ",",
      reopen_question = "<leader>e",
      model = { "<leader>m", "om" },
      effort_down = { "<M-,>", "<C-,>" },
      effort_up = { "<M-.>", "<C-.>" },
      close = false,
      help = "?",
    },
    plan_review = {
      checks = "oc",
      walkthrough_next = { "z", "]w" },
      walkthrough_previous = { "y", "[w" },
      toggle_tests = "ot",
      toggle_imports = { "oi", "<leader>i" },
      delete_tests = "j",
      references = { "or", "of" },
      visual_line_with_gutter = "W",
      toggle = "<Tab>",
      browse_flow = "b",
      open = "<CR>",
      jump_entity = ".",
      entity_info = "ol",
      rename_entity = "<Space>f",
      schema = "os",
      comment = "C",
      delete = "J",
      accept = "oY",
      question = "A",
      save = "<C-s>",
      request_changes = "oN",
      abort_plan = "<leader>r",
      close = "q",
      help = "?",
    },
    form = {
      save = "<C-s>",
      previous_value = "<Left>",
      next_value = "<Right>",
      reload = "R",
      close = "q",
      help = "?",
    },
    picker = {
      add_before = "B",
      add_after = "A",
      delete_entry = "J",
      toggle_pin = "p",
      pull_branch = "P",
      pr_worktree = "G",
      issue_actions = "O",
      preview_pr = "G",
      edit_prefixes = "<C-f>",
      toggle_prefixes = "F",
      toggle_read = "<Space>",
      mark_done = "a",
      show_done = "A",
      unsubscribe = "U",
      browse = "b",
      refresh = "R",
      archive_entry = "A",
      show_archived = "<C-a>",
      switch_scope = "<C-o>",
      help = "?",
      search = "/",
      previous = { "<Up>", "s" },
      next = { "<Down>", "t" },
      select = "<CR>",
      select_tab = "<S-CR>",
      feedback = "<Tab>",
      comment_answer = "C",
      ask_option = "A",
      return_to_options = "<Esc>",
      page_previous = { "<S-Tab>", "<Left>", "[" },
      page_next = { "<Tab>", "<Right>", "]" },
      scroll_previous = "<PageUp>",
      scroll_next = "<PageDown>",
      previous_value = { "<Left>", "r" },
      next_value = { "<Right>", "h" },
      next_field = "<Tab>",
      previous_field = "<S-Tab>",
      toggle_field = "<Space>",
      focus_input = "go",
      submit_input = "<C-s>",
      clear_input = "<C-c>",
      close = { "q", "<Esc>" },
    },
  },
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
  if opts and opts.harness_logging ~= nil then
    opts = vim.deepcopy(opts)
    if type(opts.harness_logging) ~= "boolean" then error("harness_logging must be a boolean; use log_level instead") end
    if opts.log_level == nil then opts.log_level = opts.harness_logging and "trace" or "none" end
    opts.harness_logging = nil
  end
  if opts and type(opts.harness) == "table" then
    opts = vim.deepcopy(opts)
    opts.harness.provider = opts.harness.provider or opts.harness.backend
    opts.harness.providers = opts.harness.providers or opts.harness.backends
    opts.harness.backend = nil
    opts.harness.backends = nil
  end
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
  if options.harper.disabled_rules ~= false and
    (type(options.harper.disabled_rules) ~= "string" or options.harper.disabled_rules == "") then
    error("harper.disabled_rules must be a file path or false")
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
  if options.walkthrough_inventory ~= "sem" and options.walkthrough_inventory ~= false then
    error('walkthrough_inventory must be "sem" or false')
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
