-- init.lua: My NeoVIM config
--
-- Based on https://github.com/nvim-lua/kickstart.nvim
--
-- Layout:
--   lua/config/options.lua   editor options and diagnostics
--   lua/config/keymaps.lua   global keymaps
--   lua/config/autocmds.lua  global autocommands
--   lua/config/lazy.lua      lazy.nvim bootstrap
--   lua/plugins/*.lua        one file per plugin (or group of related plugins)

require 'config.options'
require 'config.keymaps'
require 'config.autocmds'
require 'config.lazy'

-- vim: ts=2 sts=2 sw=2 et
