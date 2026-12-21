local kinds = {
  full = {
    "Class",
    "Constructor",
    "Enum",
    "Function",
    "Method",
    "Interface",
    "Module",
    "Namespace",
    "Package",
    "Object",
    "Struct",
    "Property",
    "EnumMember",
    "Variable",
    "Constant",
  },
  minimal = {
    "Class",
    "Constructor",
    "Enum",
    "Function",
    "Method",
    "Interface",
    "Module",
    "Namespace",
    "Package",
    "Object",
    "Struct",
  },
}

return {
  {
    "onsails/lspkind.nvim",
    opts = {}
  },
  {
    "stevearc/aerial.nvim",
    keys = {
      {
        "oo",
        desc = "Find Symbols",
        function()
          local bufnr = vim.api.nvim_get_current_buf()
          local mode = "minimal"
          local level = 2

          require("aerial").snacks_picker({
            win = {
              input = {
                keys = {
                  ["<C-o>"] = { "symbol_toggle", mode = { "n", "i" } },
                  ["<C-u>"] = { "level_toggle", mode = { "n", "i" } },
                  ["<C-l>"] = { "symbol_fold", mode = { "n", "i" } },
                }
              }
            },
            actions = {
              symbol_fold = {
                name = "symbol_fold",
                desc = "Symbol Fold",
                action = function(self, item)
                  self:find() -- rerun transfrom
                end
              },
              symbol_toggle = {
                name = "symbol_toggle",
                desc = "Symbol Toggle",
                action = function(self, item)
                  if mode == "full" then
                    mode = "minimal"
                  elseif mode == "minimal" then
                    mode = "full"
                  end
                  self:find() -- rerun transfrom
                end
              },
              level_toggle = {
                name = "level_toggle",
                desc = "Level Toggle",
                action = function(self, item)
                  if level == 1 then
                    level = 2
                  elseif level == 2 then
                    level = 1
                  end
                  self:find() -- rerun transfrom
                end
              }
            },
            preview = function(ctx)
              ctx.item.buf = ctx.item.buf or bufnr
              return Snacks.picker.preview.file(ctx)
            end,
            transform = function(item, _context)
              item.buf = bufnr
              local selection = item.item.selection_range
              if selection then
                item.pos = { selection.lnum, selection.col }
                item.end_pos = { selection.end_lnum, selection.end_col }
              end

              local has_kind = vim.tbl_contains(kinds[mode], item.item.kind)
              return not item.hidden and has_kind and item.item.level < level
            end,
            format = function(item, picker)
              local config = require("aerial.config")
              local highlight = require("aerial.highlight")
              local collapsed = false

              ---@type aerial.Symbol
              local symbol = item.item
              local icon = config.get_icon(bufnr, symbol.kind, collapsed)
              local icon_hl = highlight.get_highlight(symbol, true, false) or "NONE"

              local ret = {} ---@type snacks.picker.Highlight[]
              vim.list_extend(ret, Snacks.picker.format.tree(item, picker))
              table.insert(ret, { icon .. " ", icon_hl })

              local text = item.text

              Snacks.picker.highlight.format(item, text, ret)

              return ret
            end,

          })
        end
      }
    },
    opts = {
      backends = { "treesitter", "markdown", "asciidoc", "man" },

      layout = {
        max_width = { 40, 0.2 },
        width = nil,
        min_width = 10,
        win_opts = {},
        default_direction = "prefer_right",
        placement = "window",
        resize_to_content = true,
        preserve_equality = false,
      },

      attach_mode = "window",

      close_automatic_events = {},

      keymaps = {
        ["?"] = "actions.show_help",
        ["g?"] = "actions.show_help",
        ["<CR>"] = "actions.jump",
        ["<2-LeftMouse>"] = "actions.jump",
        ["<C-v>"] = "actions.jump_vsplit",
        ["<C-s>"] = "actions.jump_split",
        ["p"] = "actions.scroll",
        ["<C-j>"] = "actions.down_and_scroll",
        ["<C-k>"] = "actions.up_and_scroll",
        ["{"] = "actions.prev",
        ["}"] = "actions.next",
        ["[["] = "actions.prev_up",
        ["]]"] = "actions.next_up",
        ["q"] = "actions.close",
        ["o"] = "actions.tree_toggle",
        ["za"] = "actions.tree_toggle",
        ["O"] = "actions.tree_toggle_recursive",
        ["zA"] = "actions.tree_toggle_recursive",
        ["l"] = "actions.tree_open",
        ["zo"] = "actions.tree_open",
        ["L"] = "actions.tree_open_recursive",
        ["zO"] = "actions.tree_open_recursive",
        ["h"] = "actions.tree_close",
        ["zc"] = "actions.tree_close",
        ["H"] = "actions.tree_close_recursive",
        ["zC"] = "actions.tree_close_recursive",
        ["zr"] = "actions.tree_increase_fold_level",
        ["zR"] = "actions.tree_open_all",
        ["zm"] = "actions.tree_decrease_fold_level",
        ["zM"] = "actions.tree_close_all",
        ["zx"] = "actions.tree_sync_folds",
        ["zX"] = "actions.tree_sync_folds",
      },

      lazy_load = true,

      disable_max_lines = 10000,

      disable_max_size = 2000000, -- Default 2MB

      filter_kind = kinds.full,

      highlight_mode = "split_width",

      highlight_closest = true,

      highlight_on_hover = false,

      highlight_on_jump = 300,

      autojump = false,

      icons = {
        rust = {
          Class = "impl"
        }
      },

      ignore = {
        unlisted_buffers = false,
        diff_windows = true,
        filetypes = {},

        buftypes = "special",

        wintypes = "special",
      },

      manage_folds = false,

      link_folds_to_tree = false,

      link_tree_to_folds = true,

      on_attach = function(bufnr) end,

      on_first_symbols = function(bufnr) end,

      open_automatic = false,

      post_jump_cmd = "normal! zz",

      close_on_select = false,

      update_events = "TextChanged,InsertLeave",

      show_guides = false,

      lsp = {
        diagnostics_trigger_update = false,

        update_when_errors = true,

        update_delay = 300,

        priority = {
        },
      },

      treesitter = {
        update_delay = 300,
      },

      markdown = {
        update_delay = 300,
      },

      asciidoc = {
        update_delay = 300,
      },

      man = {
        update_delay = 300,
      },
    }
  }
}
