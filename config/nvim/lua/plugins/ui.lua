-- Interface: status line and file tree
return {
  -- Lualine status line
  {
    'nvim-lualine/lualine.nvim',
    dependencies = { 'nvim-tree/nvim-web-devicons' },
    config = function()
      require('lualine').setup({
        options = {
          theme = 'auto',
        },
      })
    end,
  },

  -- nvim-tree: file tree in sidebar
  {
    'nvim-tree/nvim-tree.lua',
    config = function()
      require("nvim-tree").setup({
        hijack_directories = {
          enable = true,
          auto_open = true,
        },
      })
    end
  },
}
