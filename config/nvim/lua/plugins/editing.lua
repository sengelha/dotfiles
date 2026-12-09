-- Small editing helpers
return {
  -- Highlight todo, notes, etc. in comments
  {
    'folke/todo-comments.nvim',
    event = 'VimEnter',
    dependencies = { 'nvim-lua/plenary.nvim' },
    opts = { signs = false },
  },

  -- Collection of various small independent plugins/modules
  {
    'nvim-mini/mini.nvim',
    config = function()
      -- Better around/inside textobjects
      require('mini.ai').setup { n_lines = 500 }
      -- Add/delete/replace surroundings
      require('mini.surround').setup()
    end,
  },
}
