-- Main LSP Configuration
return {
  'neovim/nvim-lspconfig',
  dependencies = {
    {
      'mason-org/mason.nvim',
      opts = {},
    },
    'mason-org/mason-lspconfig.nvim',
    'WhoIsSethDaniel/mason-tool-installer.nvim',
    { 'j-hui/fidget.nvim', opts = {} },
  },
  config = function()
    vim.api.nvim_create_autocmd('LspAttach', {
      group = vim.api.nvim_create_augroup('kickstart-lsp-attach', { clear = true }),
      callback = function(event)
        local map = function(keys, func, desc, mode)
          mode = mode or 'n'
          vim.keymap.set(mode, keys, func, { buffer = event.buf, desc = 'LSP: ' .. desc })
        end

        map('grn', vim.lsp.buf.rename, '[R]e[n]ame')
        map('gra', vim.lsp.buf.code_action, '[G]oto Code [A]ction', { 'n', 'x' })
        map('grD', vim.lsp.buf.declaration, '[G]oto [D]eclaration')

        local client = vim.lsp.get_client_by_id(event.data.client_id)
        if client and client:supports_method('textDocument/documentHighlight', event.buf) then
          local highlight_augroup = vim.api.nvim_create_augroup('kickstart-lsp-highlight', { clear = false })
          vim.api.nvim_create_autocmd({ 'CursorHold', 'CursorHoldI' }, {
            buffer = event.buf,
            group = highlight_augroup,
            callback = vim.lsp.buf.document_highlight,
          })

          vim.api.nvim_create_autocmd({ 'CursorMoved', 'CursorMovedI' }, {
            buffer = event.buf,
            group = highlight_augroup,
            callback = vim.lsp.buf.clear_references,
          })

          vim.api.nvim_create_autocmd('LspDetach', {
            group = vim.api.nvim_create_augroup('kickstart-lsp-detach', { clear = true }),
            callback = function(event2)
              vim.lsp.buf.clear_references()
              vim.api.nvim_clear_autocmds { group = 'kickstart-lsp-highlight', buffer = event2.buf }
            end,
          })
        end

        if client and client:supports_method('textDocument/inlayHint', event.buf) then
          map('<leader>th', function() vim.lsp.inlay_hint.enable(not vim.lsp.inlay_hint.is_enabled { bufnr = event.buf }) end, '[T]oggle Inlay [H]ints')
        end
      end,
    })

    local servers = {
      rust_analyzer = {}, -- Rust
      clangd = {}, -- C and C++
      bashls = {}, -- Shell scripts
      gopls = {}, -- Go
      ruff = {}, -- Python linting, code actions and formatting
      basedpyright = {}, -- Python types and navigation
      csharp_ls = {}, -- C#
      taplo = {}, -- TOML
      yamlls = {},
      jsonls = {},
      lua_ls = {
        on_init = function(client)
          client.server_capabilities.documentFormattingProvider = false -- Disable formatting (formatting is done by stylua)

          if client.workspace_folders then
            local path = client.workspace_folders[1].name
            if path ~= vim.fn.stdpath 'config' and (vim.uv.fs_stat(path .. '/.luarc.json') or vim.uv.fs_stat(path .. '/.luarc.jsonc')) then return end
          end

          client.config.settings.Lua = vim.tbl_deep_extend('force', client.config.settings.Lua, {
            runtime = {
              version = 'LuaJIT',
              path = { 'lua/?.lua', 'lua/?/init.lua' },
            },
            workspace = {
              checkThirdParty = false,
              -- NOTE: this is a lot slower and will cause issues when working on your own configuration.
              --  See https://github.com/neovim/nvim-lspconfig/issues/3189
              library = vim.tbl_extend('force', vim.api.nvim_get_runtime_file('', true), {
                '${3rd}/luv/library',
                '${3rd}/busted/library',
              }),
            },
          })
        end,
        settings = {
          Lua = {
            format = { enable = false }, -- Disable formatting (formatting is done by stylua)
          },
        },
      },
    }

    -- Toolchain Mason needs to install each server; without it (and without the
    -- server already on PATH) the server is skipped instead of failing noisily.
    local installer = { gopls = 'go', bashls = 'npm', yamlls = 'npm', jsonls = 'npm', basedpyright = 'python3' }

    -- csharp-ls is a .NET tool, and Mason's install fails when the installed SDK is
    -- older than the .NET version its latest release targets (11 as of csharp-ls
    -- 0.29). Raise this number when a newer csharp-ls requires a newer SDK.
    local csharp_ls_min_dotnet = 11

    -- Returns true when `dotnet` is at least `min_major`.
    local function dotnet_at_least(min_major)
      if vim.fn.executable 'dotnet' == 0 then return false end
      local out = vim.fn.system { 'dotnet', '--list-sdks' }
      for major in out:gmatch '(%d+)%.%d+%.%d+' do
        if tonumber(major) >= min_major then return true end
      end
      return false
    end

    local ensure_installed = {}
    for name, server in pairs(servers) do
      vim.lsp.config(name, server)
      local cmd = vim.lsp.config[name].cmd
      local on_path = type(cmd) == 'table' and vim.fn.executable(cmd[1]) == 1
      if on_path then
        vim.lsp.enable(name) -- Already installed (e.g. clangd, rust-analyzer): don't duplicate it in Mason
      elseif name == 'csharp_ls' then
        if dotnet_at_least(csharp_ls_min_dotnet) then
          table.insert(ensure_installed, name)
          vim.lsp.enable(name)
        end
      elseif not installer[name] or vim.fn.executable(installer[name]) == 1 then
        table.insert(ensure_installed, name)
        vim.lsp.enable(name)
      end
    end

    -- Non-LSP tools (formatters, etc.) to install through Mason
    vim.list_extend(ensure_installed, {
      'stylua', -- Lua formatting
      'shfmt', -- Shell formatting
    })

    require('mason-tool-installer').setup { ensure_installed = ensure_installed }
  end,
}
