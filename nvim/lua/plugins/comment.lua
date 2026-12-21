local key = require("keyboard_layout").key

return {
  {
    'numToStr/Comment.nvim',
    lazy = false,
    opts = {
      padding = true,
      sticky = true,
      ignore = nil,
      toggler = {
        line = key('gcc'),
        block = key('gbc'),
      },
      opleader = {
        line = key('gc'),
        block = key('gb'),
      },
      extra = {
        above = 'gcO',
        below = 'gco',
        eol = 'gcA',
      },
      mappings = {
        basic = true,
        extra = true,
      },
      pre_hook = nil,
      post_hook = nil,
    }
  }  
}
