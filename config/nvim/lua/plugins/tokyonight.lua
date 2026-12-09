-- Tokyo Night color scheme
return {
  'folke/tokyonight.nvim',
  priority = 1000, -- Load before all other
  config = function()
    require('tokyonight').setup {
      styles = {
        comments = { italic = false }, -- Disable italics in comments
      },
    }
    vim.cmd.colorscheme 'tokyonight-night'
  end,
}
