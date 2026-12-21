-- org-mode support
return {
  'nvim-orgmode/orgmode',
  event = 'VeryLazy',
  ft = { 'org' },
  config = function()
    local function find_org_root()
      for _, dir in ipairs { '~/proj/github/sengelha/org-mode', 'D:/proj/github/sengelha/org-mode' } do
        -- isdirectory() returns 0 or 1, and 0 is truthy in Lua
        if vim.fn.isdirectory(vim.fn.expand(dir)) == 1 then return vim.fn.expand(dir) end
      end
      return nil
    end
    local org_root = find_org_root()
    if not org_root then return end -- No notes repository on this machine
    -- pcall: a failed parser install (e.g. locked temp files on Windows) must
    -- not abort the keymap/LSP setup below; it is retried on the next start.
    local ok, err = pcall(require('orgmode').setup, {
      org_agenda_files = { org_root .. '/agenda/**/*' },
      org_capture_templates = {
        j = {
          description = 'Journal',
          template =  '\n*** %<%Y-%m-%d> %<%A>\n**** %U\n\n%?',
          target = org_root .. '/journal/%<%Y-%m-%d>.org'
        }
      }
    })
    if not ok then vim.notify('orgmode setup failed: ' .. tostring(err), vim.log.levels.WARN) end

    vim.keymap.set('n', '<leader>oj', "<cmd>lua require('orgmode').capture:open_template_by_shortcut('j')<CR>", { desc = 'Org Journal' })
    vim.lsp.enable('org')
  end,
}
