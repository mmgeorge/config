return {
  {
    'kevinhwang91/nvim-bqf', 
    config = function ()
      require('bqf').setup({
        func_map = {
          open = "", 
          openc = "",
          drop = "",
          tabdrop = "", 
          tab = "",
          tabb = "",
          tabc = "",
          split = "", 
          vsplit = "",  	
          prevfile = "",  	
          nextfile = "", 	
          prevhist = "", 
          nexthist = "",	
          lastleave = "",
          stoggleup = "",
          stoggledown = "<Tab>",
          pscrollorig = "",
          ptogglemode = "", 
          ptoggleitem = "", 
          ptoggleauto = "",
          filter = "zn", 	
          filterr = "",
          fzffilter = "zf" 	        
        }
      })
      
      vim.api.nvim_set_hl(0, 'BqfPreviewBorder', { fg = "#ffffff" })
    end
  },
  {
    'stevearc/quicker.nvim',

    event = "FileType qf",
    keys = {
    },
    config = function ()
      require("quicker").setup({
        opts = {
          buflisted = false,
          number = false,
          relativenumber = false,
          signcolumn = "auto",
          winfixheight = true,
          wrap = false,
        },
        use_default_opts = true,
        keys = {
          { ">", "<cmd>lua require('quicker').expand()<CR>", desc = "Expand quickfix content" },
        },
        on_qf = function(bufnr) end,
        edit = {
          enabled = true,
          autosave = "unmodified",
        },
        constrain_cursor = true,
        highlight = {
          treesitter = true,
          lsp = true,
          load_buffers = true,
        },
        trim_leading_whitespace = true,
        max_filename_width = function()
          return math.floor(math.min(95, vim.o.columns / 2))
        end,
        header_length = function(type, start_col)
          return vim.o.columns - start_col
        end,
      }) 
    end
  }
}
