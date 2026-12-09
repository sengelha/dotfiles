# dotfiles

[![CI](https://github.com/sengelha/dotfiles/actions/workflows/ci.yml/badge.svg)](https://github.com/sengelha/dotfiles/actions/workflows/ci.yml)

Personal config for Emacs, Neovim, zsh, git and mutt.

## Install

```sh
make
```

Copies the files into place (only if the repo copy is newer) and warns about
missing external programs. After updating nvim plugins, run
`make pull-nvim-lock` to copy `lazy-lock.json` back into the repo.
