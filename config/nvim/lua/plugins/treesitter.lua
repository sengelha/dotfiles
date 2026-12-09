-- Treesitter: syntax highlighting, indenting and folding (main branch).
-- Building parsers needs the `tree-sitter` CLI (brew install tree-sitter-cli)
-- and a C compiler. The org parser is handled by orgmode itself.
return {
  'nvim-treesitter/nvim-treesitter',
  branch = 'main',
  lazy = false,
  build = ':TSUpdate',
  config = function()
    local parsers = {
      'bash', 'c', 'c_sharp', 'cmake', 'cpp', 'diff', 'dockerfile', 'gitcommit',
      'go', 'json', 'lua', 'markdown', 'markdown_inline', 'python', 'query',
      'regex', 'rust', 'toml', 'vim', 'vimdoc', 'yaml',
    }
    -- Installs only what is missing; runs asynchronously
    if vim.fn.executable 'tree-sitter' == 1 then require('nvim-treesitter').install(parsers) end

    vim.api.nvim_create_autocmd('FileType', {
      group = vim.api.nvim_create_augroup('my-treesitter', { clear = true }),
      desc = 'Start treesitter highlighting, indenting and folding when a parser exists',
      callback = function(args)
        local lang = vim.treesitter.language.get_lang(args.match)
        if not lang or not pcall(vim.treesitter.start, args.buf, lang) then return end
        vim.bo[args.buf].indentexpr = "v:lua.require'nvim-treesitter'.indentexpr()"
        vim.wo[0][0].foldmethod = 'expr'
        vim.wo[0][0].foldexpr = 'v:lua.vim.treesitter.foldexpr()'
        vim.wo[0][0].foldlevel = 99 -- Start with everything unfolded
      end,
    })
  end,
}
