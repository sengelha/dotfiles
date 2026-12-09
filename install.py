#!/usr/bin/env python3

import logging
import os
import re
import shutil
import sys

DOTFILES_CONFIG = {
    'win32': {
        'config/nvim': "%LOCALAPPDATA%/nvim",
        'emacs.d': "%APPDATA%/.emacs.d",
    },
    'linux|darwin': {
        'config': '~/.config',
        'emacs.d': '~/.emacs.d',
        'gitconfig': '~/.gitconfig',
        'gitignore_global': '~/.gitignore_global',
        'mutt': '~/.mutt',
        'muttrc': '~/.muttrc',
        'zshrc': '~/.zshrc',
    }
}

# External programs the configs rely on. Each entry is
# (any-of executables, what needs it, Homebrew package, platforms or None).
# Everything is optional at runtime (the configs skip missing tools), so
# missing ones only produce a warning.
REQUIRED_TOOLS = [
    (['git'], 'magit, lazy.nvim', 'git', None),
    (['emacs'], 'emacs config', 'emacs', None),
    (['nvim'], 'neovim config', 'neovim', None),
    (['cc', 'gcc', 'clang'], 'building Jinx, tree-sitter parsers, telescope-fzf-native', 'xcode-select --install', None),
    (['make'], 'telescope-fzf-native (nvim)', 'make', None),
    (['pkgconf', 'pkg-config'], 'building Jinx (emacs)', 'pkgconf', None),
    (['enchant-2', 'enchant'], 'Jinx spell checking (emacs)', 'enchant', None),
    (['tree-sitter'], 'nvim-treesitter parser builds (nvim)', 'tree-sitter-cli', None),
    (['rg'], 'consult-ripgrep (emacs), telescope live grep (nvim)', 'ripgrep', None),
    (['fd'], 'consult-fd (emacs), telescope find files (nvim)', 'fd', None),
    (['gls'], 'dired directory grouping (emacs)', 'coreutils', r'darwin'),
    (['direnv'], 'envrc (emacs)', 'direnv', None),
    (['plantuml'], 'plantuml-mode, org-babel (emacs)', 'plantuml', None),
    (['node', 'npm'], 'Mason: bashls, yamlls, jsonls (nvim)', 'node', None),
    (['go'], 'Mason: gopls (nvim); gofmt', 'go', None),
    (['python3'], 'Mason: basedpyright (nvim)', 'python', None),
    (['dotnet'], 'Mason: csharp-ls (nvim)', 'dotnet', None),
    (['clangd'], 'C/C++ language server (emacs, nvim)', 'llvm', None),
    (['clang-format'], 'C/C++ format on save (emacs, nvim)', 'clang-format', None),
    (['rust-analyzer'], 'Rust language server (emacs, nvim)', 'rust-analyzer', None),
    (['rustfmt'], 'Rust format on save (emacs, nvim)', 'rustup', None),
    (['black'], 'Python format on save (emacs)', 'black', None),
    (['shfmt'], 'shell format on save (emacs)', 'shfmt', None),
]

def check_dependencies():
    missing = [t for t in REQUIRED_TOOLS
               if not (t[3] and not re.fullmatch(t[3], sys.platform))
               and not any(shutil.which(exe) for exe in t[0])]
    if not missing:
        return
    logging.warning("Some programs the configs use were not found on PATH:")
    for exes, why, pkg, _ in missing:
        logging.warning(f"  {' or '.join(exes)}: {why}")
    if sys.platform == 'darwin' and shutil.which('brew'):
        pkgs = sorted({pkg for _, _, pkg, _ in missing if ' ' not in pkg})
        logging.warning(f"Try: brew install {' '.join(pkgs)}")

def copy_file(src, dst):
    if not os.path.exists(dst) or os.path.getmtime(src) > os.path.getmtime(dst):
        logging.info(f"Copying {src} to {dst}")
        dst_dir = os.path.dirname(dst)
        if not os.path.exists(dst_dir):
            os.makedirs(dst_dir)
        shutil.copy2(src, dst)
    elif os.path.getmtime(dst) > os.path.getmtime(src):
        logging.warning(f"{dst} has modification time after {src}, skipping")
    else:
        logging.debug(f"{dst} has same modification time as {src}, nothing to do")

def copy_dir(src, dst):
    shutil.copytree(src, dst, dirs_exist_ok=True, copy_function=copy_file)

def canonicalize_path(p):
    p = p.replace("/", os.sep)
    p = os.path.expandvars(p)
    p = os.path.expanduser(p)
    return p

def copy_all_dotfiles():
    for k, v in DOTFILES_CONFIG.items():
        if re.fullmatch(k, sys.platform):
            for src, dst in v.items():
                src = canonicalize_path(src)
                dst = canonicalize_path(dst)
                if os.path.isdir(src):
                   copy_dir(src, dst)
                elif os.path.isfile(src):
                   copy_file(src, dst)
                else:
                    raise Exception(f"{src}: Unrecognized file type")

def main():
    logging.basicConfig(level=logging.INFO, format='%(levelname)s %(message)s')
    copy_all_dotfiles()
    check_dependencies()

if __name__ == '__main__':
    main()
