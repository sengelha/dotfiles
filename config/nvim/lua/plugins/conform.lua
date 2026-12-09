-- conform autoformat
return {
  'stevearc/conform.nvim',
  event = { 'BufWritePre' },
  cmd = { 'ConformInfo' },
  keys = {
    {
      '<leader>f',
      function() require('conform').format { async = true } end,
      mode = '',
      desc = '[F]ormat buffer',
    },
  },
  opts = {
    notify_on_error = false,
    format_on_save = function(bufnr)
      local ft = vim.bo[bufnr].filetype
      local enabled_filetypes = { lua = true, rust = true, python = true, go = true, sh = true, c = true, cpp = true }
      if not enabled_filetypes[ft] then return nil end
      -- Only run when a formatter is actually installed, so saving never warns
      if #require('conform').list_formatters(bufnr) == 0 then return nil end
      -- Don't impose clang-format's default style on projects without a .clang-format
      if (ft == 'c' or ft == 'cpp') and #vim.fs.find({ '.clang-format', '_clang-format' }, { path = vim.api.nvim_buf_get_name(bufnr), upward = true }) == 0 then
        return nil
      end
      return { timeout_ms = 500 }
    end,
    default_format_opts = {
      lsp_format = 'fallback',
    },
    formatters_by_ft = {
      lua = { 'stylua' },
      rust = { 'rustfmt' },
      python = { 'ruff_format' },
      go = { 'gofmt' },
      sh = { 'shfmt' },
      c = { 'clang-format' },
      cpp = { 'clang-format' },
    },
  },
}
