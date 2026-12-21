return {
  {
    'stevearc/overseer.nvim',
    dependencies = {
      { "akinsho/toggleterm.nvim" },
      { "stevearc/dressing.nvim" },
    },
    keys = {
      {
        "<leader>tp",
        "<cmd>OverseerRun<CR>",
        mode = { "n", "x" },
        desc = "Pick Task",
      },
      {
        "<leader>tl",
        "<cmd>OverseerToggle<CR>",
        mode = { "n", "x" },
        desc = "Open Last Task",
      },

      {
        "<leader>to",
        "<cmd>OverseerToggle<CR>",
        mode = { "n", "x" },
        desc = "Open Tasks",
      },
    },
    config = function()
      require("overseer").setup({
        strategy = {
          "toggleterm",
          use_shell = false,
          direction = nil,
          highlights = nil,
          auto_scroll = nil,
          close_on_exit = false,
          quit_on_exit = "never",
          open_on_start = false,
          hidden = false,
          on_create = nil,
        },
        templates = { "builtin" },
        auto_detect_success_color = true,
        dap = true,
        task_list = {
          default_detail = 1,
          max_width = { 100, 0.2 },
          min_width = { 40, 0.1 },
          width = nil,
          max_height = { 20, 0.1 },
          min_height = 8,
          height = nil,
          direction = "bottom",
          bindings = {
            ["?"] = "ShowHelp",
            ["g?"] = "ShowHelp",
            ["<CR>"] = "RunAction",
            ["<C-e>"] = "Edit",
            ["o"] = "Open",
            ["<C-v>"] = "OpenVsplit",
            ["<C-s>"] = "OpenSplit",
            ["<C-f>"] = "OpenFloat",
            ["<C-q>"] = "OpenQuickFix",
            ["p"] = "TogglePreview",
            ["<C-l>"] = "IncreaseDetail",
            ["<C-h>"] = "DecreaseDetail",
            ["L"] = "IncreaseAllDetail",
            ["H"] = "DecreaseAllDetail",
            ["["] = "DecreaseWidth",
            ["]"] = "IncreaseWidth",
            ["{"] = "PrevTask",
            ["}"] = "NextTask",
            ["<C-k>"] = "ScrollOutputUp",
            ["<C-j>"] = "ScrollOutputDown",
            ["q"] = "Close",
          },
        },
        actions = {},
        form = {
          border = "rounded",
          zindex = 40,
          min_width = 80,
          max_width = 0.9,
          width = nil,
          min_height = 10,
          max_height = 0.9,
          height = nil,
          win_opts = {
            winblend = 0,
          },
        },
        task_launcher = {
          bindings = {
            i = {
              ["<C-s>"] = "Submit",
              ["<C-c>"] = "Cancel",
            },
            n = {
              ["<CR>"] = "Submit",
              ["<C-s>"] = "Submit",
              ["q"] = "Cancel",
              ["?"] = "ShowHelp",
            },
          },
        },
        task_editor = {
          bindings = {
            i = {
              ["<CR>"] = "NextOrSubmit",
              ["<C-s>"] = "Submit",
              ["<Tab>"] = "Next",
              ["<S-Tab>"] = "Prev",
              ["<C-c>"] = "Cancel",
            },
            n = {
              ["<CR>"] = "NextOrSubmit",
              ["<C-s>"] = "Submit",
              ["<Tab>"] = "Next",
              ["<S-Tab>"] = "Prev",
              ["q"] = "Cancel",
              ["?"] = "ShowHelp",
            },
          },
        },
        confirm = {
          border = "rounded",
          zindex = 40,
          min_width = 20,
          max_width = 0.5,
          width = nil,
          min_height = 6,
          max_height = 0.9,
          height = nil,
          win_opts = {
            winblend = 0,
          },
        },
        task_win = {
          padding = 2,
          border = "rounded",
          win_opts = {
            winblend = 0,
          },
        },
        help_win = {
          border = "rounded",
          win_opts = {},
        },
        component_aliases = {
          default = {
            "on_exit_set_status",
            { "on_complete_dispose", require_view = { "SUCCESS", "FAILURE" } },
          },
          default_vscode = {
            "default",
            "on_result_diagnostics",
          },
        },
        bundles = {
          save_task_opts = {
            bundleable = true,
          },
          autostart_on_load = true,
        },
        preload_components = {},
        default_template_prompt = "allow",
        template_timeout = 3000,
        template_cache_threshold = 100,
        log = {
          {
            type = "echo",
            level = vim.log.levels.WARN,
          },
          {
            type = "file",
            filename = "overseer.log",
            level = vim.log.levels.WARN,
          },
        },
      })

      require("overseer").register_template({
        name = "Tsgo Watch",
        desc = "Run tsgo --noEmit --watch and publish project diagnostics",
        builder = function()
          return {
            cmd = { "npx", "tsgo" },
            args = { "--noEmit", "--watch" },
            components = {
              {
                "on_output_parse",
                problem_matcher = "$tsc-watch",
              },
              "config.watch_diagnostics",
              "on_result_notify",
              "default",
            },
          }
        end,
        condition = {
          filetype = { "typescript", "typescriptreact", "javascript", "javascriptreact" },
        },
      })

    end,
  }
}
