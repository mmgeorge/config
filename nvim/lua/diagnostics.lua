vim.diagnostic.config({
  virtual_text = {
    severity = {
      vim.diagnostic.severity.ERROR,
    }
  },
  signs = false,
  underline = {
    severity = {
      vim.diagnostic.severity.HINT,
      vim.diagnostic.severity.WARN,
      vim.diagnostic.severity.ERROR,
    }
  },
  update_in_insert = true,
  severity_sort = false,
})
