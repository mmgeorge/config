-- test

local key = require("keyboard_layout").key

return {
  {
    'akinsho/git-conflict.nvim',
    config = function()
      require "git-conflict".setup({
        -- disable buffer local mapping created by this plugin
        default_mappings = false,
      })
    end,
  },
  -- foo
  {
    "NeogitOrg/neogit",
    commit = "0f48491ae0046796841aaa97d439267982fe72db",
    dependencies = {
      "nvim-lua/plenary.nvim",  -- required
      "sindrets/diffview.nvim", -- optional - Diff integration
      "folke/snacks.nvim",
    },
    keys = {
      {
        key("og"),
        "<cmd>ForgeStatus<cr>",
        desc = "ForgeStatus",
      }
    },
    config = function()
      local neogit = require("neogit")
      vim.api.nvim_create_autocmd("FileType", {
        group = vim.api.nvim_create_augroup("ForgeActiveSessionNeogit", { clear = true }),
        pattern = "Neogit*",
        callback = function(event)
          -- Neogit installs its popup mappings after setting the filetype.
          vim.schedule(function()
            if not vim.api.nvim_buf_is_valid(event.buf) then return end
            local mapping = vim.api.nvim_buf_call(event.buf, function()
              return vim.fn.maparg("oa", "n", false, true)
            end)
            if mapping.buffer ~= 1 or type(mapping.callback) ~= "function" then return end
            vim.keymap.set("n", "oa", function()
              if not require("forge.views.harness").open_active() then mapping.callback() end
            end, { buffer = event.buf, silent = true, nowait = true, desc = "Open active Harness or cherry-pick" })
          end)
        end,
      })
      neogit.setup {
        disable_hint = false,
        disable_context_highlighting = true,
        process_spinner = true,
        disable_signs = true,
        -- Changes what mode the Commit Editor starts in. `true` will leave nvim in normal mode,
        -- `false` will change nvim to insert mode, and `"auto"` will change nvim to insert mode
        -- IF the commit message is empty, otherwise leaving it in
        disable_insert_on_commit = true,
        -- disable_insert_on_commit = "auto",
        -- When enabled, will watch the `.git/` directory for changes and refresh the status
        -- buffer in response to filesystem
        filewatcher = {
          interval = 1000,
          enabled = true,
        },
        -- "ascii"   is the graph the git CLI generates
        -- "unicode" is the graph like https://github.com/rbong/vim-flog
        graph_style = "unicode",
        -- Used to generate URL's for branch popup action "pull request".
        -- git_services = {
        --   ["github.com"] = "https://github.com/${owner}/${repository}/compare/${branch_name}?expand=1",
        -- },
        initial_branch_name = "matt9222/",
        -- Persist the values of switches/options within and across sessions
        remember_settings = true,
        -- Scope persisted settings on a per-project basis
        use_per_project_settings = true,
        -- Table of settings to never persist. Uses format "Filetype--cli-value"
        ignored_settings = {
          "NeogitPushPopup--force-with-lease",
          "NeogitPushPopup--force",
          "NeogitPullPopup--rebase",
          "NeogitCommitPopup--allow-empty",
          "NeogitRevertPopup--no-edit",
        },
        -- Configure highlight group features
        -- highlight = {
        --   italic = true,
        --   bold = true,
        --   underline = true
        -- },
        -- Neogit refreshes its internal state after specific events, which can be
        -- expensive depending on the repository size. Disabling `auto_refresh`
        auto_refresh = true,
        -- Value used for `--sort` option for `git branch` command
        -- By default, branches will be sorted by commit date descending
        -- Flag description: https://git-scm.com/docs/git-branch#Documentation/git-branch.txt---sortltkeygt
        -- Sorting keys: https://git-scm.com/docs/git-for-each-ref#_options
        sort_branches = "-committerdate",
        -- Change the default way of opening neogit
        kind = "tab",
        -- Disable line numbers and relative line numbers
        disable_line_numbers = true,
        -- The time after which an output console is shown for slow running commands
        console_timeout = 2000,
        -- Automatically show console if a command takes more than console_timeout milliseconds
        auto_show_console = true,
        auto_close_console = true,
        status = {
          recent_commit_count = 10,
        },
        commit_editor = {
          -- kind = "tab",
          kind = "auto",
          show_staged_diff = false,
          spell_check = true
        },
        commit_select_view = {
          kind = "tab",
        },
        commit_view = {
          kind = "vsplit",
          -- kind = "tab",
          -- Can be set to true or false, otherwise we try to find the binary
          verify_commit = vim.fn.executable("gpg") == 1,
        },
        log_view = {
          kind = "tab",
        },
        rebase_editor = {
          kind = "auto",
        },
        reflog_view = {
          kind = "tab",
        },
        merge_editor = {
          kind = "auto",
        },
        tag_editor = {
          kind = "auto",
        },
        preview_buffer = {
          kind = "split",
        },
        popup = {
          kind = "split",
        },
        -- signs = {
        --   -- { CLOSED, OPENED }
        --   hunk = { "##", "##" },
        --   item = { ">", "v" },
        --   section = { ">", "v" },
        -- },
        -- Each Integration is auto-detected through plugin presence, however, it can be disabled by setting to `false`
        integrations = {
          snacks = true,
          diffview = false,
        },
        use_default_keymaps = false,
        mappings = {
          commit_editor = {
            -- ["q"] = "Close",
            ["<c-c><c-c>"] = "Submit",
            ["<c-c><c-k>"] = "Abort",
            ["<m-p>"] = "PrevMessage",
            ["<m-n>"] = "NextMessage",
            ["<m-r>"] = "ResetMessage",
          },
          commit_editor_I = {
            ["<c-c><c-c>"] = "Submit",
            ["<c-c><c-k>"] = "Abort",
          },
          rebase_editor = {
            -- ["p"] = "Pick",
            ["R"] = "Reword",
            ["E"] = "Edit",
            ["S"] = "Squash",
            ["F"] = "Fixup",
            ["X"] = "Execute",
            ["D"] = "Drop",
            ["B"] = "Break",
            ["q"] = "Close",
            ["<cr>"] = "OpenCommit",
            ["gk"] = "MoveUp",
            ["gj"] = "MoveDown",
            ["<c-c><c-c>"] = "Submit",
            ["<c-c><c-k>"] = "Abort",
            -- ["[c"] = "OpenOrScrollUp",
            -- ["]c"] = "OpenOrScrollDown",
          },
          rebase_editor_I = {
            ["<c-c><c-c>"] = "Submit",
            ["<c-c><c-k>"] = "Abort",
          },
          finder = {
            ["<cr>"] = "Select",
            ["<c-c>"] = "Close",
            ["<esc>"] = "Close",
            ["<c-n>"] = "Next",
            ["<c-p>"] = "Previous",
            ["<down>"] = "Next",
            ["<up>"] = "Previous",
            ["<tab>"] = "InsertCompletion",
            ["<space>"] = "MultiselectToggleNext",
            ["<s-space>"] = "MultiselectTogglePrevious",
            ["<c-j>"] = "NOP",
            ["<ScrollWheelDown>"] = "ScrollWheelDown",
            ["<ScrollWheelUp>"] = "ScrollWheelUp",
            ["<ScrollWheelLeft>"] = "NOP",
            ["<ScrollWheelRight>"] = "NOP",
            ["<LeftMouse>"] = "MouseClick",
            ["<2-LeftMouse>"] = "NOP",
          },
          -- Setting any of these to `false` will disable the mapping.
          popup = {
            ["?"] = "HelpPopup",
            ["oa"] = "CherryPickPopup",
            ["od"] = "DiffPopup",
            ["oR"] = "RemotePopup",
            ["op"] = "PushPopup",
            ["oX"] = "ResetPopup",
            ["oz"] = "StashPopup",
            ["oi"] = "IgnorePopup",
            -- ["t"] = "TagPopup",
            ["ob"] = "BranchPopup",
            ["oB"] = "BisectPopup",
            ["ow"] = "WorktreePopup",
            ["c"] = "CommitPopup",
            ["of"] = "FetchPopup",
            ["ol"] = "LogPopup",
            ["om"] = "MergePopup",
            ["oP"] = "PullPopup",
            ["or"] = "RebasePopup",
            ["ov"] = "RevertPopup",
          },
          status = {
            -- ["j"] = "MoveDown",
            -- ["k"] = "MoveUp",
            -- ["o"] = "OpenTree",
            ["<Esc>"] = "Close",
            ["q"] = "Close",
            ["I"] = "InitRepo",
            ["1"] = "Depth1",
            ["2"] = "Depth2",
            ["3"] = "Depth3",
            ["4"] = "Depth4",
            ["Q"] = "Command",
            ["<tab>"] = "Toggle",
            ["j"] = "Discard",
            -- ["s"] = "Stage",
            -- ["S"] = "StageUnstaged",
            ["S"] = "Stage",
            ["s"] = "MoveUp",
            ["t"] = "MoveDown",
            ["<c-s>"] = "StageAll",
            -- ["u"] = "Unstage",
            ["U"] = "Unstage",
            ["K"] = "Untrack",
            -- ["U"] = "UnstageStaged",
            ["<C-u>"] = "UnstageStaged",
            ["y"] = "ShowRefs",
            ["$"] = "CommandHistory",
            ["Y"] = "YankSelected",
            ["<c-r>"] = "RefreshBuffer",
            ["<cr>"] = "GoToFile",
            ["<s-cr>"] = "PeekFile",
            -- ["<c-v>"] = "VSplitOpen",
            -- ["<c-x>"] = "SplitOpen",
            -- ["<c-t>"] = "TabOpen",
            -- ["{"] = "GoToPreviousHunkHeader",
            -- ["}"] = "GoToNextHunkHeader",
            -- ["[c"] = "OpenOrScrollUp",
            -- ["]c"] = "OpenOrScrollDown",
            -- ["<c-k>"] = "PeekUp",
            -- ["<c-j>"] = "PeekDown",
            -- ["<c-n>"] = "NextSection",
            -- ["<c-p>"] = "PreviousSection",
          },
        },
        sections = {
          -- Reverting/Cherry Picking
          sequencer = {
            folded = false,
            hidden = false,
          },
          untracked = {
            folded = false,
            hidden = false,
          },
          staged = {
            folded = false,
            hidden = false,
          },
          stashes = {
            folded = true,
            hidden = false,
          },
          unpulled_upstream = {
            folded = true,
            hidden = false,
          },
          unmerged_upstream = {
            folded = false,
            hidden = false,
          },
          unpulled_pushRemote = {
            folded = true,
            hidden = false,
          },
          unmerged_pushRemote = {
            folded = false,
            hidden = false,
          },
          recent = {
            folded = false,
            hidden = false,
          },
          rebase = {
            folded = true,
            hidden = true,
          },
        },
      }
    end
  },

  {
    'echasnovski/mini.diff',
    version = '*',
    opts = {
      view = {
        signs = { add = '┃', change = '┃', delete = '▁' }
      }
    }
  },
  {
    "lewis6991/gitsigns.nvim",
    lazy = false,
    config = function()
      require('gitsigns').setup({
        signcolumn = false, -- let mini.diff handle gutter signs
        numhl = false,
        linehl = false,
        word_diff = false,
        -- gitsigns has NO default keymaps; available purely for API:
        -- get_hunks(), stage_hunk(), preview_hunk_inline(), nav_hunk()
      })
    end
  }
}
