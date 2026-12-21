
return {
  {
    'akinsho/git-conflict.nvim',
    config = function()
      require "git-conflict".setup({
        default_mappings = false,
      })
    end,
  },
  {
    "NeogitOrg/neogit",
    commit = "0f48491ae0046796841aaa97d439267982fe72db",
    cmd = "Neogit",
    dependencies = {
      "nvim-lua/plenary.nvim",  -- required
      "sindrets/diffview.nvim", -- optional - Diff integration
      "folke/snacks.nvim",
    },
    config = function()
      local neogit = require("neogit")
      neogit.setup {
        disable_hint = false,
        disable_context_highlighting = true,
        process_spinner = true,
        disable_signs = true,
        disable_insert_on_commit = true,
        filewatcher = {
          interval = 1000,
          enabled = true,
        },
        graph_style = "unicode",
        initial_branch_name = "matt9222/",
        remember_settings = true,
        use_per_project_settings = true,
        ignored_settings = {
          "NeogitPushPopup--force-with-lease",
          "NeogitPushPopup--force",
          "NeogitPullPopup--rebase",
          "NeogitCommitPopup--allow-empty",
          "NeogitRevertPopup--no-edit",
        },
        auto_refresh = true,
        sort_branches = "-committerdate",
        kind = "tab",
        disable_line_numbers = true,
        console_timeout = 2000,
        auto_show_console = true,
        auto_close_console = true,
        status = {
          recent_commit_count = 10,
        },
        commit_editor = {
          kind = "auto",
          show_staged_diff = false,
          spell_check = true
        },
        commit_select_view = {
          kind = "tab",
        },
        commit_view = {
          kind = "vsplit",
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
        integrations = {
          snacks = true,
          diffview = false,
        },
        use_default_keymaps = false,
        mappings = {
          commit_editor = {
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
          popup = {
            ["?"] = "HelpPopup",
            ["od"] = "DiffPopup",
            ["oR"] = "RemotePopup",
            ["op"] = "PushPopup",
            ["oX"] = "ResetPopup",
            ["oz"] = "StashPopup",
            ["oi"] = "IgnorePopup",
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
            ["S"] = "Stage",
            ["s"] = "MoveUp",
            ["t"] = "MoveDown",
            ["<c-s>"] = "StageAll",
            ["U"] = "Unstage",
            ["K"] = "Untrack",
            ["<C-u>"] = "UnstageStaged",
            ["y"] = "ShowRefs",
            ["$"] = "CommandHistory",
            ["Y"] = "YankSelected",
            ["<c-r>"] = "RefreshBuffer",
            ["<cr>"] = "GoToFile",
            ["<s-cr>"] = "PeekFile",
          },
        },
        sections = {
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
}
