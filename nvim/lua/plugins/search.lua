return {
  {
    'MagicDuck/grug-far.nvim',
    keys = {
      {
        "<leader>nt",
        function()
          require('grug-far').with_visual_selection()
        end,
        mode = { "n", "x" },
        desc = "Search and replace",
      },
    },
    init = function()
      vim.api.nvim_create_user_command(
        'SearchReplace',
        function()
          require('grug-far').with_visual_selection()
        end,
        {
          desc = "Search and replace text"
        }
      )
    end,
    config = function()
      require('grug-far').setup({
        smartInputHandling = false,

        debounceMs = 100,

        helpLine = {
          enabled = true
        },

        minSearchChars = 2,

        maxSearchMatches = 1000,

        searchOnInsertLeave = false,

        maxWorkers = 4,

        engines = {
          ripgrep = {
            path = 'rg',

            extraArgs = '',

            placeholders = {
              enabled = true,

              search = 'ex: foo    foo([a-z0-9]*)    fun\\(',
              replacement = 'ex: bar    ${1}_foo    $$MY_ENV_VAR ',
              filesFilter = 'ex: *.lua     *.{css,js}    **/docs/*.md',
              flags = 'ex: --help --ignore-case (-i) --replace= (empty replace) --multiline (-U)',
              paths = 'ex: /foo/bar   ../   ./hello\\ world/   ./src/foo.lua',
            },
          },
        },

        engine = 'ripgrep',

        windowCreationCommand = 'sp',

        disableBufferLineNumbers = true,

        maxSearchCharsInTitles = 30,

        staticTitle = nil,

        startInInsertMode = true,

        startCursorRow = 2,

        wrap = true,

        transient = true,

        visualSelectionUsage = 'ignore',

        openTargetWindow = {
          preferredLocation = "above"
        },

        keymaps = {
          replace = { n = '<localleader>r' },
          qflist = { n = '<C-q>' },
          previewLocation = { n = '<localleader>i' },
          close = { n = '<Esc>' },
        },

        resultsHighlight = true,

        reportDuration = true,

        icons = {
          enabled = false,
        },

        previewWindow = {
          border = "rounded"
        },

        prefills = {
          search = nil,
          replacement = nil,
          filesFilter = nil,
          flags = "--ignore-case",
          paths = nil,
        },

        history = {
          maxHistoryLines = 10000,

          historyDir = vim.fn.stdpath('state') .. '/grug-far',

          autoSave = {
            enabled = true,

            onReplace = true,

            onSyncAll = true,

            onBufDelete = true,
          },
        },


        folding = {
          enabled = false,

          foldlevel = 1,

          foldcolumn = '1',
        },
      });
    end
  },
  {
    "chrisgrieser/nvim-rip-substitute",
    keys = {
      {
        "<leader>s",
        function() require("rip-substitute").sub() end,
        mode = { "n", "x" },
        desc = "? rip substitute",
      }
    },
    config = function ()
      require("rip-substitute").setup {
        popupWin = {
          title = "Replace",
          border = "single",
          matchCountHlGroup = "Keyword",
          noMatchHlGroup = "ErrorMsg",
          hideSearchReplaceLabels = false,
          ---@type "top"|"bottom"
          position = "top",
        },
        prefill = {
          ---@type "cursorWord"| false
          normal = "cursorWord", -- "cursorWord"|false
          ---@type "selectionFirstLine"| false does not work with ex-command (see README).
          visual = "selectionFirstLine",
          startInReplaceLineIfPrefill = true,
          alsoPrefillReplaceLine = true,
        },
        keymaps = { -- normal & visual mode, if not stated otherwise
          abort = "<Esc>",
          confirmAndSubstituteInBuffer = "<CR>",
          insertModeConfirmAndSubstituteInBuffer = "<C-CR>",
          prevSubst = "<Up>",
          nextSubst = "<Down>",
          toggleFixedStrings = "<C-f>",
          openAtRegex101 = "R",
        },
        incrementalPreview = {
          matchHlGroup = "IncSearch",
          rangeBackdropBrightness = 50,
        },
      }
    end
  }
}
