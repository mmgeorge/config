return {
  {
    'numToStr/Comment.nvim',
    lazy = false,
    opts = {
      padding = true,
      sticky = true,
      ignore = nil,
      toggler = {
        line = 'kmm',
        block = 'kvm',
      },
      opleader = {
        line = 'km',
        block = 'kv',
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
