return {
  {
    "yioneko/nvim-vtsls",
    config = function()
      require("vtsls").config {}
    end
  },
  {
    -- Provides much better indenting than treesitter
    "https://github.com/MaxMEllon/vim-jsx-pretty",
    config = function()
    end
  }
}
