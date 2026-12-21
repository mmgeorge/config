return {
  -- Lsp package manager
  {
    "williamboman/mason.nvim",
    config = function()
      require("mason").setup()
    end
  },

  -- Bridge mason.nvim & lspconfig
  {
    "williamboman/mason-lspconfig.nvim",
    config = function()
      require("mason-lspconfig").setup({
        automatic_installation = true,
        automatic_enable = { exclude = { 'harper_ls' } },
        ensure_installed = {
          "jsonls",
          "lua_ls",
          "eslint",
          "ts_query_ls",
          "terraformls",
          "cssls",
          "html",
          "tailwindcss",
          "harper_ls",
          "texlab",
          "tsgo",
          "pyright",
          "ruff"
        }

      })
    end
  },

  -- Install mason tools automatically --
  {
    "WhoIsSethDaniel/mason-tool-installer.nvim",
    config = function()
      require("mason-tool-installer").setup({
        ensure_installed = { "prettierd" },
        auto_update = true,
        run_on_start = true,
        debounce_hours = 5,
      })
    end
  },

  -- Setup servers via lspconfig --
  {
    "neovim/nvim-lspconfig",
    init = function()
      -- Skip build artifacts and installed dependencies before LSP watchers inspect file events.
      local watchfiles = require("vim.lsp._watchfiles")
      local exclusions = watchfiles._poll_exclude_pattern
      local patterns = {
        "**/target",
        "**/target/**",
        "**/*.[bB][iI][nN]",
        "**/node_modules",
        "**/node_modules/**",
      }
      if type(exclusions) == "table" then
        vim.list_extend(exclusions, patterns)
      elseif type(exclusions) == "userdata" then
        for _, pattern in ipairs(patterns) do
          exclusions = exclusions + vim.glob.to_lpeg(pattern)
        end
        watchfiles._poll_exclude_pattern = exclusions
      end
    end,
    dependencies = {
      'saghen/blink.cmp',
      'yioneko/nvim-vtsls',
      'barreiroleo/ltex_extra.nvim'
    },
    config = function()
      vim.lsp.log.set_level(vim.lsp.log.levels.OFF)

      vim.diagnostic.config({
        virtual_text = {
          prefix = '●', -- Could be '●', '▎', 'x', '■', , 
        },
        float = { border = "single" },
      })

      vim.lsp.config('*', { capabilities = require('forge.lsp.rename').capabilities() })
      local capabilities = require('blink.cmp').get_lsp_capabilities()

      -- Forge owns attachment so native drafts and comments share its prose guards.
      vim.lsp.enable('harper_ls', false)
      require('forge.text').setup()

      vim.lsp.enable('nushell')

      vim.lsp.enable('texlab')
      vim.lsp.config("ltex_plus", {
        capabilities = capabilities,
        on_attach = function(client, bufnr)
          -- rest of your on_attach process.
          require("ltex_extra").setup {
            path = vim.fn.stdpath("config") .. "/ltex"
          }
        end,
        filetypes = {
          "bib",
          "context",
          "gitcommit",
          "html",
          "markdown",
          "org",
          "pandoc",
          "plaintex",
          "quarto",
          "mail",
          "mdx",
          "rmd",
          "rnoweb",
          "rst",
          "tex",
          "text",
          "typst",
          "xhtml",
          "typescript",
          "typescriptreact"
        },
        settings = {
          ltex = {
            enabled = {
              "bibtex",
              "context",
              "context.tex",
              "html",
              "latex",
              "markdown",
              "mdx",
              "typst",
              "asciidoc",
              "neorg",
              "org",
              "quarto",
              "restructuredtext",
              "rsweave",
              "typescript",
              "typescriptreact"
            },
            diagnosticSeverity = "hint",
            completionEnabled = true,
          }
        }
      })

      vim.lsp.enable("ltex_plus", false)

      local action_key = "<Leader>" .. require("keyboard_layout").key("a")
      vim.api.nvim_create_autocmd('LspAttach', {
        group = vim.api.nvim_create_augroup('UserLspConfig', {}),
        callback = function(ev)
          local client = vim.lsp.get_client_by_id(ev.data.client_id)
          if not client then return end
          client.server_capabilities.semanticTokensProvider = nil
          if client:supports_method("textDocument/codeAction", ev.buf) then
            require("cursor_picker").bind_code_actions(ev.buf, action_key)
          end
        end,
      })

      vim.lsp.config('terraformls', {
        capabilities = capabilities,
      })

      vim.lsp.config('lua_ls', {
        capabilities = capabilities,
      })

      vim.lsp.config('jsonls', {
        capabilities = capabilities,
        settings = {
          json = {
            validate = { enable = true },
            schemas = {
              {
                fileMatch = { ".walkthrough.json" },
                url = vim.uri_from_fname(vim.fs.joinpath(vim.fn.stdpath("config"), "lua", "forge", "walkthrough.schema.json")),
              },
            },
          },
        },
      })

      vim.lsp.enable('jsonls')

      vim.lsp.config('html', {
        capabilities = capabilities,
      })

      vim.lsp.enable('html')

      vim.lsp.config('wesl_ls', {
        cmd = { 'wesl-ls' },
        filetypes = { 'wesl' },
        root_markers = { 'wesl.toml' },
      })

      vim.lsp.enable("wesl_ls")
      vim.lsp.enable("wgsl_analyzer")

      vim.lsp.config('rust_analyzer', {
        cmd = function(dispatchers, config)
          return vim.lsp.rpc.start({ "rust-analyzer" }, dispatchers, {
            cwd = config.cmd_cwd or config.root_dir,
            env = config.cmd_env,
            detached = config.detached,
          })
        end,
        capabilities = capabilities,
        before_init = function(_, config)
          local root = config.root_dir
          local normalized_root = root and vim.fs.normalize(root)
          if normalized_root and (vim.fs.basename(normalized_root) == "librust"
              or normalized_root:match("/zellij/sessions$")) then
            local settings = config.settings["rust-analyzer"]
            settings.cargo.target = "wasm32-unknown-unknown"
            settings.check.targets = { "wasm32-unknown-unknown", "host-tuple" }
          end
        end,
        settings = {
          ["rust-analyzer"] = {
            cargo = {
              allTargets = true,
              features = "all",
            },
            check = {
              allTargets = true,
              workspace = false,
            },
            cachePriming = {
              enable = true,
            },
            diagnostics = {
              -- For tsify
              -- https://github.com/madonoharu/tsify/issues/42#issuecomment-2088746822
              disabled = { "non_snake_case" }
            },
            procMacro = {
              enable = true,
              ignore = {}
            }

          }
        }
      })

      vim.lsp.enable("rust_analyzer", true)

      vim.lsp.config('vtsls', {
        capabilities = capabilities,
        root_markers = { 'tsconfig.json' },
        settings = {
          vtsls = {
          },
          typescript = {
            suggest = {
              objectLiteralMethodSnippets = {
                enabled = false
              },
              -- This can slow things down
              autoImports = true
            },
            tsserver = {
              maxTsServerMemory = 3072,
              experimental = {
                enableProjectDiagnostics = false
              }
            },
            preferences = {
              includeCompletionsForModuleExports = true,
              autoImportSpecifierExcludeRegexes = {
                -- JSSDK
                "@webgis",
                "@amcharts",
                "dist",
                "3d",
                "node_modules",
                "mocha:",
                "mocha",
                "@testing-library",
                "node_modules/lucide-solid",
                "lucide-solid$",
                "lucide-solid/icons/index",
                "solid-js/types",
                "solid-js/web/types",
                "solid-js/store/types/server",
              }
            }
          }
        }
      })
      vim.lsp.enable("vtsls", false)

      vim.lsp.config('tsgo', {
        settings = {
          typescript = {
            tsserver = {
              experimental = {
                enableProjectDiagnostics = true
              }
            },
            preferences = {
              includeCompletionsForModuleExports = true,
              autoImportSpecifierExcludeRegexes = {
                "@amcharts",
                "dist",
                "3d",
                "node_modules",
                "mocha:",
                "mocha",
                "@testing-library",
                "node_modules/lucide-solid",
                "lucide-solid$",
                "lucide-solid/icons/index",
                "solid-js/types",
                "solid-js/web/types",
                "solid-js/store/types/server",
              }
            }
          }
        }
      })
      vim.lsp.enable("tsgo", true)

      vim.lsp.config('tailwindcss', {
        capabilities = capabilities,
      })

      vim.lsp.config('cssls', {
        capabilities = capabilities,
      })

      vim.lsp.config('slangd', {
        capabilities = capabilities,
        cmd = {
          "slangd",
        },
        filetypes = { "slang", "hlsl" },
        single_file_support = false,
        settings = {
          -- The `-style` argument to pass to clang-format
          format = {
            -- 'LLVM'
            -- 'Microsoft'
          },
        }
      })

      vim.lsp.enable('slangd')

      vim.lsp.config("eslint", {
        capabilities = capabilities,
        settings = {
          codeAction = {
            disableRuleComment = {
              enable = true,
              location = "separateLine"
            },
            showDocumentation = {
              enable = true
            }
          },
          problems = {
            shortenToSingleLine = false
          },
          rulesCustomizations = {
            {
              rule = 'prettier/prettier',
              severity = 'off',
            },
            {
              rule = '@typescript-eslint/no-unused-vars',
              severity = 'warn',
            }
          },
          run = "onType",
          validate = "on",
          workingDirectory = {
            mode = "location"
          },
        }
      })

      vim.lsp.enable("pyright")
      vim.lsp.enable("ruff")
      vim.lsp.enable('cue')
    end
  },
  {
    "smjonas/inc-rename.nvim",
    config = function()
      require("inc_rename").setup({
        -- the name of the command
        cmd_name = "IncRename",
        -- the highlight group used for highlighting the identifier's new name
        hl_group = "Substitute",
        -- whether an empty new name should be previewed; if false the command preview will be cancelled instead
        preview_empty_name = false,
        -- whether to display a `Renamed m instances in n files` message after a rename operation
        show_message = true,
        -- Recalling an IncRename history entry can trigger its live preview.
        save_in_cmdline_history = false,
        -- the type of the external input buffer to use (the only supported value is currently "dressing")
        input_buffer_type = nil,
        -- callback to run after renaming, receives the result table (from LSP handler) as an argument
        post_hook = nil,
      })
    end
  },
}
