return {
  {
    "rgroli/other.nvim",
    config = function()
      require("other-nvim").setup({

        mappings = {
          {
            pattern = "/esri/(.*)/([^.]*).ts$",
            target = "/tests/unitTests/esri/%1/%2.spec.ts",
            context = "unit" -- optional
          },
          {
            pattern = "/esri/(.*)/([^.]*).ts$",
            target = "/tests/integrationTests2d/esri/%1/%2.spec.ts",
            context = "integration" -- optional
          },
          {
            pattern = "/esri/(.*)/([^.]*).ts$",
            target = "/tests/screenshotTests2d/esri/%1/%2.spec.ts",
            context = "screenshot" -- optional
          },
          {
            pattern = "/esri/(.*)/([^.]*).ts$",
            target = "/tests/performanceUnitTests/esri/%1/%2.spec.ts",
            context = "performance" -- optional
          },
          {
            pattern = "/tests/.*/esri/(.*)/(.*).spec.ts$",
            target = "/esri/%1/%2.ts",
            context = "source" -- optional
          },
        },

        showMissingFiles = true,

        rememberBuffers = false,

        keybindings = {
          ["<cr>"] = "open_file_by_command()",
          ["<esc>"] = "close_window()",
          t = "open_file_tabnew()",
          o = "open_file()",
          q = "close_window()",
          v = "open_file_vs()",
          s = "open_file_sp()",
        },

        hooks = {
          filePickerBeforeShow = function(files)
            local out = {}

            for i = 1, #files do
              local exists = files[i].exists;
              local filename = files[i].filename;
              local context = files[i].context;

              if not exists then
                context = context .. "*"
              end

              out[i] = { filename = filename, context = context, exists = exists }
            end

            return out
          end,

          onOpenFile = function(filename, exists)
            if not exists then
              local dir = vim.fn.fnamemodify(filename, ':h')
              if vim.fn.isdirectory(dir) == 0 then
                vim.fn.mkdir(dir, 'p')
              end
              local f = io.open(filename, 'w')
              if f then
                f:close()
              else
                vim.notify('Failed to create file: ' .. filename, vim.log.levels.ERROR)
                return false
              end
            end
            return true
          end,

          onFindOtherFiles = function(matches)
            return matches
          end,

        },

        style = {
          border = "rounded",

          seperator = "|",

          newFileIndicator = "",

          width = .85,

          minHeight = 2,
        },

      })
    end
  }
}
