return {
  {
    "stevearc/oil.nvim",
    lazy = false, 
    keys = {
      {
        "or",
        function() require('oil').open_float(nil, {})  end,
        mode = { "n", "x" },
        desc = "Oil file browser",
      }
    },
    config = function ()

      require("oil").setup({
        default_file_explorer = true,
        columns = {
          "icon",
        },
        buf_options = {
          buflisted = false,
          bufhidden = "hide",
        },
        win_options = {
          wrap = false,
          signcolumn = "no",
          cursorcolumn = false,
          foldcolumn = "0",
          spell = false,
          list = true,
          conceallevel = 3,
          concealcursor = "nvic",
        },
        delete_to_trash = false,
        skip_confirm_for_simple_edits = false,
        prompt_save_on_select_new_entry = true,
        cleanup_delay_ms = 2000,
        lsp_file_methods = {
          enabled = true,
          timeout_ms = 5000,
          autosave_changes = false,
        },
        constrain_cursor = "editable",
        watch_for_changes = false,
        keymaps = {
          ["<Esc>"] = { "actions.close", mode = "n" },
          ["<CR>"] = { "actions.select", opts = { close = false }},
          ["<BS>"] = "actions.parent",
          ["w"] = "actions.open_cwd",
          ["<Tab>"] = "actions.toggle_hidden",
        },
        use_default_keymaps = false,
        view_options = {
          show_hidden = false,
          is_hidden_file = function(name, bufnr)
            return vim.startswith(name, ".") or vim.endswith(name, "js") or vim.endswith(name, "map") 
          end,
          is_always_hidden = function(name, bufnr)
            return false
          end,
          natural_order = true,
          case_insensitive = false,
          sort = {
            { "type", "asc" },
            { "name", "asc" },
          },
        },
        extra_scp_args = {},
        git = {
          add = function(path)
            return false
          end,
          mv = function(src_path, dest_path)
            return false
          end,
          rm = function(path)
            return false
          end,
        },
        float = {
          padding = 0,
          max_width = 0,
          max_height = 25,
          border = "rounded",
          win_options = {
            winblend = 0,
          },
          override = function(conf)
            local width = vim.api.nvim_win_get_width(0)
            local height = vim.api.nvim_win_get_height(0)
            local size = 20

            return {
              relative = "win", 
              row = height - size, 
              col = 0, 
              width = width,
              height = size + 1,
            }
          end,
        },
        preview_win = {
          border = "none", 
          update_on_cursor_moved = true,
          preview_method = "fast_scratch",
          disable_preview = function(filename)
            return false
          end,
          win_options = {
            winblend = 0
          },
        },
        preview = {
          max_width = 1.,
          min_width = { 40, 0.4 },
          width = nil,
          max_height = 0.9,
          min_height = { 5, 0.1 },
          height = nil,
          border = "rounded",
          win_options = {
            winblend = 0,
          },
          update_on_cursor_moved = true,
        },
        progress = {
          max_width = 0.9,
          min_width = { 40, 0.4 },
          width = nil,
          max_height = { 10, 0.9 },
          min_height = { 5, 0.1 },
          height = nil,
          border = "rounded",
          minimized_border = "none",
          win_options = {
            winblend = 0,
          },
        },
        ssh = {
          border = "rounded",
        },
        keymaps_help = {
          border = "rounded",
        },
      }) 
    end
  },
}
