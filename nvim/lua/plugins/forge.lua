local config_root = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h:h")

---Clear history and retire views if the current store was cleared.
local function clear_history()
  require("forge.client").history_clear(nil, require("forge.views.harness.session_navigation").history_clear)
end

return {
  {
    "forge-local",
    dir = vim.fs.joinpath(config_root, "plugins", "forge"),
    dependencies = { "folke/snacks.nvim" },
    keys = {
      { "A", function() require("forge.views.harness.editor_prompt").prefill() end,
        mode = "x", desc = "Quote selected editor text in the active Harness prompt" },
      { "ok", "<Cmd>ForgeStatus<CR>", desc = "Open Forge Status" },
      { "oa", "<Cmd>ForgeHarnessNew<CR>", desc = "Create a fresh Harness session" },
      { "og", "<Cmd>ForgeWorktreeOpen<CR>", desc = "Open an existing worktree in WezTerm" },
    },
    cmd = {
      "ForgeBranchDiff", "ForgeBranchDiffFile", "ForgeFileRevision", "ForgeDiffBeforeAfter",
      "ForgeWorktreeOpen",
      "ForgeHarness", "ForgeHarnessNew", "ForgeHarnessLog", "ForgeConfig", "ForgeHistoryClear", "ForgePrune", "ForgePermissions", "ForgeStartupLog",
      "ForgeInline", "ForgeAsk",
      "ForgeGitConfigCacheReset",
      "ForgeCache",
      "ForgeDebugCommitPromptPreview",
      "ForgeDebugBackgroundTimeline",
    },
    init = function()
      local startup = vim.api.nvim_create_augroup("ForgeHarnessStartup", { clear = true })
      vim.api.nvim_create_autocmd("UIEnter", {
        group = startup, once = true,
        callback = function() require("forge.infra.pane_editor").register() end,
      })
      local stdin_read = false
      vim.api.nvim_create_autocmd("StdinReadPost", {
        group = startup,
        once = true,
        callback = function() stdin_read = true end,
      })
      vim.api.nvim_create_autocmd("UIEnter", {
        group = startup,
        once = true,
        nested = true,
        desc = "Open Status and Harness on interactive startup in a Git repository",
        callback = function()
          vim.api.nvim_clear_autocmds({ group = startup, event = "StdinReadPost" })
          if vim.g.forge_worktree_receipt or stdin_read or vim.fn.argc(-1) ~= 0 or vim.v.this_session ~= "" then
            return
          end
          local buffer = vim.api.nvim_get_current_buf()
          local workspace = vim.fn.getcwd()
          local startup_tab = vim.api.nvim_get_current_tabpage()
          local function still_empty()
            return vim.api.nvim_get_current_tabpage() == startup_tab and vim.api.nvim_get_current_buf() == buffer
              and vim.fn.getcwd() == workspace and #vim.api.nvim_list_tabpages() == 1
              and #vim.api.nvim_tabpage_list_wins(0) == 1 and vim.api.nvim_buf_get_name(buffer) == ""
              and vim.bo[buffer].buftype == "" and vim.api.nvim_buf_line_count(buffer) == 1
              and vim.api.nvim_get_current_line() == ""
          end
          if not still_empty() then return end
          local function open_tabs()
            if not still_empty() then return end
            require("lazy").load({ plugins = { "forge-local" } })
            local harness = require("forge.views.harness")
            -- BufEnter sets Unix line endings, which marks the empty Windows buffer modified.
            vim.bo[buffer].modified = false
            vim.cmd.ForgeStatus()
            local status_tab = vim.api.nvim_get_current_tabpage()
            if status_tab ~= startup_tab then
              vim.cmd("tabmove 0")
              vim.api.nvim_set_current_tabpage(startup_tab)
            end
            vim.bo[buffer].bufhidden = "wipe"
            harness.new_session(nil, { open_mode = "current" })
            if status_tab ~= startup_tab and vim.api.nvim_tabpage_is_valid(status_tab) then
              vim.api.nvim_set_current_tabpage(status_tab)
            end
          end
          if vim.fs.root(workspace, ".git") then
            open_tabs()
          elseif vim.fn.executable("git") == 1 then
            vim.system({ "git", "rev-parse", "--git-dir" }, { cwd = workspace }, vim.schedule_wrap(function(result)
              if result.code == 0 then open_tabs() end
            end))
          end
        end,
      })
      for _, build in ipairs({
        { name = "ForgeBuild", profile = "dev", description = "Build the Forge debug executable with Cargo" },
        { name = "ForgeBuildRelease", profile = "release", description = "Build the Forge release executable with Cargo" },
      }) do
        vim.api.nvim_create_user_command(build.name, function()
          local builder = require("forge.builder").for_profile(build.profile)
          builder.build(function(result)
            if not result.ok then
              vim.notify(result.message or "Forge build failed", vim.log.levels.ERROR, { title = build.name })
              return
            end
            local artifact_path = result.path or builder.binary_path()
            local runtime_instruction = "Restart Neovim to load the rebuilt host."
            if (vim.g.forge_build_profile or "dev") ~= build.profile then
              runtime_instruction = ('Set vim.g.forge_build_profile = "%s". %s'):format(build.profile, runtime_instruction)
            end
            vim.notify("Forge executable built: " .. artifact_path .. "\n" .. runtime_instruction,
              vim.log.levels.INFO, { title = build.name })
          end)
        end, { desc = build.description })
      end
      vim.api.nvim_create_user_command("ForgeStatus", function()
        local started_at = vim.uv.hrtime()
        local log = require("forge.startup_log")
        log.write("status.command.invoked", nil, started_at)
        require("lazy").load({ plugins = { "forge-local" } })
        log.write("status.plugin.loaded", { elapsed_us = math.floor((vim.uv.hrtime() - started_at) / 1000) })
        require("forge").open(started_at)
      end, { desc = "Review git changes" })
    end,
    opts = {
      harness = { config_dir = vim.fs.dirname(config_root) },
      diff_logging = true,
      log_level = "info",
      status_cursor_prewarm = true,
      status_cursor_prewarm_max_hunks = 2,
      walkthrough_inventory = "sem",
      keymaps = {
        harness = { delete_completed_path = "q" },
      },
    },
    config = function(_, opts)
      local forge = require("forge")
      forge.setup(opts)
      vim.api.nvim_create_user_command("ForgeWorktreeOpen", function()
        require("forge.views.status.worktree").open_current()
      end, { desc = "Open an existing worktree in WezTerm" })
      vim.api.nvim_create_user_command("ForgeCache", function()
        require("forge.views.cache").open()
      end, { desc = "Inspect Forge analysis cache counts" })
      vim.api.nvim_create_user_command("ForgeDebugBackgroundTimeline", function(command)
        forge.open_background_timeline(command.args ~= "" and command.args or nil)
      end, { nargs = "?", desc = "Inspect the Background session timeline" })
      vim.api.nvim_create_user_command("ForgeDebugCommitPromptPreview", function(command)
        require("forge.views.commit_prompt_preview").open({ comparison = command.args ~= "" and command.args or "status" })
      end, {
        nargs = "?",
        complete = function() return { "status", "head", "staged", "latest_commit" } end,
        desc = "Preview the exact commit-generation prompt without calling a model",
      })
      vim.api.nvim_create_user_command("ForgeGitConfigCacheReset", function()
        require("forge.git_config_cache").reset()
      end, { desc = "Clear the cached Git configuration location" })
      vim.api.nvim_create_user_command("ForgeStartupLog", function(command)
        local log = command.args == "harness" and require("forge.harness_startup_log") or require("forge.startup_log")
        if log.write then log.write("log.opened") end
        vim.cmd("botright split " .. vim.fn.fnameescape(log.path()))
        vim.cmd("normal! G")
      end, { nargs = "?", complete = function() return { "harness" } end, desc = "Open Forge startup diagnostics" })
      vim.api.nvim_create_user_command("ForgeHarness", function()
        forge.open_harness()
      end, { desc = "Open the Forge AI Harness" })
      vim.api.nvim_create_user_command("ForgeHarnessNew", function(command)
        local prompt_file, context = command.fargs[1], command.fargs[2]
        if #command.fargs > 2 then
          vim.notify("Usage: ForgeHarnessNew [prompt-file] [context]", vim.log.levels.ERROR, { title = "ForgeHarness" })
          return
        end
        if not prompt_file then
          require("forge.views.harness").new_session(nil, { reuse_empty_tab = true })
          return
        end
        local path = vim.fs.abspath(prompt_file)
        local readable, lines = pcall(vim.fn.readfile, path)
        if not readable then
          vim.notify("Could not read the initial Harness prompt: " .. tostring(lines), vim.log.levels.ERROR,
            { title = "ForgeHarness" })
          return
        end
        local prompt = vim.trim(table.concat(lines, "\n"))
        if prompt == "" then
          vim.notify("The initial Harness prompt is empty: " .. path, vim.log.levels.ERROR, { title = "ForgeHarness" })
          return
        end
        if context then prompt = prompt .. "\n\n" .. context end
        forge.new_harness_session(prompt)
      end, { nargs = "*", desc = "Create a fresh Harness session, optionally sending a prompt file" })
      vim.api.nvim_create_user_command("ForgeInline", function(command)
        require("forge.views.harness.editor_prompt").open("edit", command)
      end, { nargs = "?", range = true, desc = "Send a code edit request to Harness" })
      vim.api.nvim_create_user_command("ForgeAsk", function(command)
        require("forge.views.harness.editor_prompt").open("ask", command)
      end, { nargs = "?", range = true, desc = "Ask Harness about the current code" })
      vim.api.nvim_create_user_command("ForgeConfig", function()
        require("forge.views.harness.session_actions").open_config()
      end, { desc = "Open the Harness configuration picker" })
      vim.api.nvim_create_user_command("ForgeHistoryClear", clear_history, { desc = "Stop Forge and delete local Harness, prompt, and Background history" })
      vim.api.nvim_create_user_command("ForgePrune", function()
        require("forge.client").prune_history()
      end, { desc = "Reclaim unreachable local Harness history while Forge is idle" })
      vim.api.nvim_create_user_command("ForgeHarnessLog", function(command)
        local active = require("forge.session").harness.session
        if not active then
          vim.notify("Open a Harness session first", vim.log.levels.ERROR, { title = "ForgeHarness" })
          return
        end
        require("forge.views.harness.settings").log(active.id, command.args ~= "" and command.args or "open")
      end, {
        nargs = "?",
        complete = function() return { "on", "off", "open" } end,
        desc = "Open or control the Harness protocol trace",
      })
      vim.api.nvim_create_user_command("ForgePermissions", function()
        require("forge.views.permissions").open()
      end, { desc = "Edit Harness permissions" })
      local revisions = require("forge.revisions")
      revisions.setup()
      local complete_branches = revisions.values

      vim.api.nvim_create_user_command("ForgeDiffBeforeAfter", function(command)
        if command.args == "" then
          require("forge.source_document").open_before_after(vim.fn.getcwd())
        else
          forge.open_branch_diff(command.args)
        end
      end, {
        nargs = "?",
        complete = complete_branches,
        desc = "Review before/after file pairs or integration edits against a Git revision",
      })

      vim.api.nvim_create_user_command("ForgeBranchDiff", function(command)
        forge.open_branch_diff(command.args)
      end, {
        nargs = 1,
        complete = complete_branches,
        desc = "Diff the index against a branch or revision",
      })
      vim.api.nvim_create_user_command("ForgeBranchDiffFile", function(command)
        local file, branch = command.fargs[1], command.fargs[2]
        if not (file and branch) then
          vim.notify("Usage: ForgeBranchDiffFile <file> <branch>", vim.log.levels.WARN, { title = "ForgeBranchDiff" })
          return
        end
        forge.open_branch_diff(branch, { file = file })
      end, {
        nargs = "+",
        complete = function(arglead, cmdline)
          local args = vim.split(vim.trim((cmdline:gsub("^%S+%s*", ""))), "%s+", { trimempty = true })
          local completing_file = #args == 0 or (#args == 1 and arglead ~= "")
          if completing_file then
            return vim.fn.getcompletion(arglead, "file")
          end
          return complete_branches(arglead)
        end,
        desc = "Diff one indexed path against a branch or revision",
      })
      vim.api.nvim_create_user_command("ForgeFileRevision", function(command)
        local file, rev = command.fargs[1], command.fargs[2]
        if not (file and rev) then
          vim.notify("Usage: ForgeFileRevision <file> <commit>", vim.log.levels.WARN, { title = "ForgeFileRevision" })
          return
        end
        forge.open_file_revision(file, rev)
      end, {
        nargs = "+",
        complete = function(arglead, cmdline)
          local args = vim.split(vim.trim((cmdline:gsub("^%S+%s*", ""))), "%s+", { trimempty = true })
          local completing_file = #args == 0 or (#args == 1 and arglead ~= "")
          if completing_file then
            return vim.fn.getcompletion(arglead, "file")
          end
          return complete_branches(arglead)
        end,
        desc = "Open a file read-only as it exists at a git revision",
      })
    end,
  },
}
