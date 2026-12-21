local colors = require("theme.palette")

return {
  {
    "slugbyte/lackluster.nvim",
    lazy = false,
    priority = 1000,
    init = function()
      local lackluster = require("lackluster")
      lackluster.setup({
        tweak_color = {
          lack = colors.white,
          luster = colors.white,
          gray1 = colors.gray,
          gray2 = colors.gray,
          gray3 = colors.gray,
          gray4 = colors.gray,

          gray5 = colors.light_gray, -- controls snacks text
          gray6 = colors.white,
        },
        tweak_background = {
          normal = 'none',
          menu = colors.black,  -- nvim_cmp, wildmenu ... (bad idea to transparent)
          popup = colors.black, -- lazy, mason, whichkey ... (bad idea to transparent)
        },
        tweak_syntax = {
          string = colors.light_blue,
          string_escape = colors.light_blue,
          comment = colors.light_gray,
          builtin = colors.yellow, -- builtin modules and functions
          type = colors.green,
          keyword = colors.yellow,
          keyword_return = colors.yellow,
          keyword_exception = colors.yellow,
        },
        disable_plugin = {
          todo_comments = true,
          trouble = true,
          git_gutter = true,
          git_signs = true,
          headlines = true,
          render_markdown = true,
          cmp = true,
          bufferline = true
        }
      })

      vim.cmd.colorscheme("lackluster")

      -- Semantic
      vim.api.nvim_set_hl(0, "@tag.attribute", { fg = colors.white })
      vim.api.nvim_set_hl(0, "@comment", { fg = colors.light_gray })
      vim.api.nvim_set_hl(0, "@parameter", { fg = colors.white })
      vim.api.nvim_set_hl(0, "@constant", { fg = colors.white })
      vim.api.nvim_set_hl(0, "@variable", { fg = colors.white })
      vim.api.nvim_set_hl(0, "@variable.member", { fg = colors.white })
      vim.api.nvim_set_hl(0, "@variable.parameter", { fg = colors.white })
      vim.api.nvim_set_hl(0, "@property", { fg = colors.red })
      vim.api.nvim_set_hl(0, "@include", { fg = colors.yellow })
      vim.api.nvim_set_hl(0, "@conditional", { fg = colors.yellow })
      vim.api.nvim_set_hl(0, "@constructor", { fg = colors.red })
      vim.api.nvim_set_hl(0, "@constructor.lua", { fg = colors.white })
      vim.api.nvim_set_hl(0, "@lsp.type.enumMember", { fg = colors.green })
      vim.api.nvim_set_hl(0, "@lsp.mod.declaration", { fg = colors.red })
      vim.api.nvim_set_hl(0, "@declaration", { fg = colors.red })
      vim.api.nvim_set_hl(0, "@boolean", { fg = colors.teal })
      vim.api.nvim_set_hl(0, "@primitive", { fg = colors.teal })
      vim.api.nvim_set_hl(0, "@number", { fg = colors.teal })
      vim.api.nvim_set_hl(0, "@tag", { fg = colors.white })
      vim.api.nvim_set_hl(0, "@tag.delimiter", { fg = colors.white })
      vim.api.nvim_set_hl(0, "@tag.builtin.tsx", { fg = colors.green })
      vim.api.nvim_set_hl(0, "@tag.tsx", { fg = colors.green })
      vim.api.nvim_set_hl(0, "@type.builtin", { fg = colors.teal })
      vim.api.nvim_set_hl(0, "@number.float", { fg = colors.teal })
      vim.api.nvim_set_hl(0, "@builtin", { fg = colors.yellow })
      vim.api.nvim_set_hl(0, "@variable.builtin", { fg = colors.yellow })
      vim.api.nvim_set_hl(0, "@module.builtin", { fg = colors.yellow })
      vim.api.nvim_set_hl(0, "@module", { fg = colors.white })
      vim.api.nvim_set_hl(0, "@keyword", { fg = colors.yellow })
      vim.api.nvim_set_hl(0, "@function.method.call", { fg = colors.red })
      vim.api.nvim_set_hl(0, "@function.call", { fg = colors.red })
      vim.api.nvim_set_hl(0, "@function", { fg = colors.red })
      vim.api.nvim_set_hl(0, "@decorator", { fg = colors.red })
      vim.api.nvim_set_hl(0, "@function.macro.rust", { fg = colors.red })

      vim.api.nvim_set_hl(0, "SpellBad", { fg = colors.red, underline = true })

      -- StatusLine
      vim.api.nvim_set_hl(0, "StatusLineError", { fg = colors.error })

      -- Git
      vim.api.nvim_set_hl(0, "MiniDiffSignAdd", { fg = colors.green })
      vim.api.nvim_set_hl(0, "MiniDiffSignDelete", { fg = colors.red })
      vim.api.nvim_set_hl(0, "MiniDiffSignChange", { fg = colors.yellow })
      vim.api.nvim_set_hl(0, "NeogitDiffAdd", { fg = colors.green })
      vim.api.nvim_set_hl(0, "NeogitDiffDelete", { fg = colors.red })
      vim.api.nvim_set_hl(0, "NeogitDiffChange", { fg = colors.yellow })
      vim.api.nvim_set_hl(0, "NeogitDiffContext", { fg = colors.white })
      vim.api.nvim_set_hl(0, "NeogitDiffHeader", { fg = colors.black, bg = colors.light_gray })
      vim.api.nvim_set_hl(0, "NeogitHunkHeader", { fg = colors.black, bg = colors.light_gray })
      vim.api.nvim_set_hl(0, "NeogitActiveItem", { bg = colors.visual })
      vim.api.nvim_set_hl(0, "NeogitBranch", { fg = colors.yellow })
      vim.api.nvim_set_hl(0, "NeogitBranchHead", { fg = colors.yellow })
      vim.api.nvim_set_hl(0, "NeogitRemote", { fg = colors.light_blue })
      vim.api.nvim_set_hl(0, "NeogitSectionHeader", { fg = colors.white })
      vim.api.nvim_set_hl(0, "NeogitPopupActionKey", { fg = colors.white })
      vim.api.nvim_set_hl(0, "BufferLineGroupSeparator", { bg = colors.black })
      vim.api.nvim_set_hl(0, "StatusLine", { bg = colors.black })
      vim.api.nvim_set_hl(0, "StatusLineTerm", { bg = colors.black })
      vim.api.nvim_set_hl(0, "MsgSeparator", { bg = colors.black })

      -- Backgrounds
      vim.api.nvim_set_hl(0, "BufferLineBackground", { bg = "none" })
      vim.api.nvim_set_hl(0, "RenderMarkdownInlineHighlight", { bg = colors.black })
      vim.api.nvim_set_hl(0, "RenderMarkdownCodeInline", { bg = colors.black })
      vim.api.nvim_set_hl(0, "RenderMarkdownCode", { bg = colors.black })
      vim.api.nvim_set_hl(0, "RenderMarkdownCodeBorder", { bg = colors.black })
      vim.api.nvim_set_hl(0, "RenderMarkdownH1", { fg = colors.black, bg = colors.white })
      vim.api.nvim_set_hl(0, "RenderMarkdownH1Bg", { fg = colors.black, bg = colors.white })
      vim.api.nvim_set_hl(0, "RenderMarkdownH2", { fg = colors.white, bg = colors.gray })
      vim.api.nvim_set_hl(0, "RenderMarkdownH2Bg", { fg = colors.white, bg = colors.gray })
      vim.api.nvim_set_hl(0, "RenderMarkdownH3", { link = "@markup.heading.5.markdown" })
      vim.api.nvim_set_hl(0, "RenderMarkdownH3Bg", { link = "Visual" })
      vim.api.nvim_set_hl(0, "RenderMarkdownH4", { fg = colors.light_blue })
      vim.api.nvim_set_hl(0, "RenderMarkdownH4Bg", { fg = colors.light_blue, bg = "none" })
      vim.api.nvim_set_hl(0, "RenderMarkdownH5", { link = "@markup.heading.3.markdown" })
      vim.api.nvim_set_hl(0, "RenderMarkdownH5Bg", { link = "DiffChange" })
      vim.api.nvim_set_hl(0, "@markup.strong.markdown_inline", { fg = colors.white, bold = true })
      vim.api.nvim_set_hl(0, "@markup.italic.markdown_inline", { italic = true })
      vim.api.nvim_set_hl(0, "@markup.strikethrough.markdown_inline", { strikethrough = true })


      -- Tabline
      vim.api.nvim_set_hl(0, "TabLine", { fg = colors.white })
      vim.api.nvim_set_hl(0, "TabLineSel", { fg = colors.black, bg = colors.white })
      vim.api.nvim_set_hl(0, "TabLineFill", { fg = colors.white })

      -- Keyhelp bottom dock
      vim.api.nvim_set_hl(0, "KeyhelpSection", { fg = colors.white, bold = true })
      vim.api.nvim_set_hl(0, "KeyhelpSelected", { fg = colors.salmon, bold = true })
      vim.api.nvim_set_hl(0, "KeyhelpKey", { fg = colors.yellow, bold = true })
      vim.api.nvim_set_hl(0, "KeyhelpHint", { fg = colors.gray })

      -- Selection
      vim.api.nvim_set_hl(0, "SnacksPickerSearch", { bg = colors.visual })
      vim.api.nvim_set_hl(0, "SnacksPickerPickWinCurrent", { bg = colors.visual })
      vim.api.nvim_set_hl(0, "MatchParen", { bg = colors.visual })
      vim.api.nvim_set_hl(0, "Visual", { bg = colors.visual })
      vim.api.nvim_set_hl(0, "Substitute", { bg = colors.visual })

      vim.api.nvim_set_hl(0, "DropBarFileName", { fg = colors.white, italic = true, bold = false })
      vim.api.nvim_set_hl(0, "DropBarPath", { fg = colors.white, bold = false })

      -- Diagnostics
      vim.api.nvim_set_hl(0, "DiagnosticUnnecessary", { fg = colors.light_gray, underline = true })

      vim.api.nvim_set_hl(0, "DiagnosticUnderlineError", {
        fg = colors.error,
        underline = true,
      })

      vim.api.nvim_set_hl(0, "DiagnosticUnderlineHint", {
        underline = true
      })

      vim.api.nvim_set_hl(0, "DiagnosticUnderlineWarn", {
        fg = "yellow",
        underline = true
      })

      vim.api.nvim_set_hl(0, "DiagnosticUnderlineHint", {
        underline = true,
      })

    end,
  }
}
