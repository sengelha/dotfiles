-- Add git related signs to the gutter
return {
  'lewis6991/gitsigns.nvim',
  opts = {
    signs = {
      add = { text = '+' },
      change = { text = '~' },
      delete = { text = '_' },
      topdelete = { text = '‾' },
      changedelete = { text = '~' },
    },
    on_attach = function(bufnr)
      local gs = require 'gitsigns'
      local map = function(mode, lhs, rhs, desc) vim.keymap.set(mode, lhs, rhs, { buffer = bufnr, desc = desc }) end

      -- Navigation (fall back to the built-in diff motions in diff mode)
      map('n', ']c', function()
        if vim.wo.diff then
          vim.cmd.normal { ']c', bang = true }
        else
          gs.nav_hunk 'next'
        end
      end, 'Jump to next git [c]hange')
      map('n', '[c', function()
        if vim.wo.diff then
          vim.cmd.normal { '[c', bang = true }
        else
          gs.nav_hunk 'prev'
        end
      end, 'Jump to previous git [c]hange')

      -- Actions on hunks
      map('v', '<leader>hs', function() gs.stage_hunk { vim.fn.line '.', vim.fn.line 'v' } end, 'git [s]tage hunk')
      map('v', '<leader>hr', function() gs.reset_hunk { vim.fn.line '.', vim.fn.line 'v' } end, 'git [r]eset hunk')
      map('n', '<leader>hs', gs.stage_hunk, 'git [s]tage hunk')
      map('n', '<leader>hr', gs.reset_hunk, 'git [r]eset hunk')
      map('n', '<leader>hS', gs.stage_buffer, 'git [S]tage buffer')
      map('n', '<leader>hR', gs.reset_buffer, 'git [R]eset buffer')
      map('n', '<leader>hp', gs.preview_hunk, 'git [p]review hunk')
      map('n', '<leader>hb', function() gs.blame_line { full = true } end, 'git [b]lame line')
      map('n', '<leader>hd', gs.diffthis, 'git [d]iff against index')
      map('n', '<leader>hD', function() gs.diffthis '@' end, 'git [D]iff against last commit')

      -- Toggles
      map('n', '<leader>tb', gs.toggle_current_line_blame, '[T]oggle git show [b]lame line')
    end,
  },
}
