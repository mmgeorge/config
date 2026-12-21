local key = require("keyboard_layout").key

local colors = {
  red = "#ef3573",
  off_white = "#ccdbed",
  green = "#5bff94",
  yellow = "#ffe18e",
  gray = "#696969",
  light_gray = "#8a929c",
  white = "#e9e9e9",
  light_blue = "#3ec5ff",
  teal = "#9dffe7"
}

return {
  {
    'Mr-LLLLL/interestingwords.nvim',
    config = function()
      require("interestingwords").setup {
        colors = { colors.red, colors.green, colors.yellow, colors.light_blue },
        search_count = true,
        navigation = true,
        scroll_center = true,
        search_key = "<leader>XX",
        cancel_search_key = "<leader>XX",
        color_key = "<leader>" .. key("h"),
        cancel_color_key = "<leader>" .. key("H"),
      }
    end
  },
  {
    "RRethy/vim-illuminate",
    config = function()
      return require('illuminate').configure({
        providers = {
          'lsp',
          'treesitter',
        },
        delay = 100,
        filetype_overrides = {},
        filetypes_denylist = {
          'dirbuf',
          'dirvish',
          'fugitive',
        },
        filetypes_allowlist = {},
        modes_denylist = {},
        modes_allowlist = {},
        providers_regex_syntax_denylist = {},
        providers_regex_syntax_allowlist = {},
        under_cursor = true,
        large_file_cutoff = nil,
        large_file_overrides = nil,
        min_count_to_highlight = 1,
        should_enable = function(bufnr) return true end,
        case_insensitive_regex = false,
      })
    end,
  }
}
