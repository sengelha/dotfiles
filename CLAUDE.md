# CLAUDE.md

Personal dotfiles: Emacs, Neovim, zsh, git and mutt config. See `README.md`.

## Git workflow

**Do not create a commit, push a branch or open a pull request until the user
explicitly asks** (e.g. "commit", "commit and push", "open a PR"). Editing files
in the working tree is fine; stop there and wait. Approval for one commit does
not carry over to the next: ask again each time.

Once asked, changes must go through a pull request. **Never commit or push
directly to `main`.**

1. Create a branch from an up-to-date `main` (e.g. `git switch -c <topic>`).
   Creating or switching local branches does not need approval.
2. Commit there and push the branch.
3. Open a pull request with `gh pr create`. Wait for CI (`.github/workflows/ci.yml`)
   to pass before merging.
4. Do not merge the PR unless the user asks.

This applies to small fixes too. If the working tree has uncommitted changes
while on `main`, move them to a branch first.

## Layout

- `emacs.d/`: `init.el`, `early-init.el`, and `lisp/my-*.el` modules
  (core, theme, ui, completion, global-keybindings, editor, modes, tools).
  New Emacs config goes in the matching module, not `init.el`.
- `config/nvim/`: Neovim config (lazy.nvim; plugins in `lua/plugins/`).
  `lazy-lock.json` is synced back with `make pull-nvim-lock`.
- `zshrc`, `gitconfig`, `gitignore_global`, `muttrc`, `mutt/`.
- `install.py` (run via `make`): copies files into `$HOME` only when the repo
  copy is newer, and warns about missing external programs. Add new dotfiles
  to `DOTFILES_CONFIG`, and new tool dependencies to `REQUIRED_TOOLS`.

## Conventions

- The configs must tolerate missing tools and directories: guard with
  `:if`/`when` (see `my-org-dir` in `my-modes.el`) instead of failing at startup.
- Paths to other repos (e.g. the notes repo) go through helper functions, with
  macOS/Linux and Windows candidates.
- Org-mode notes live in the separate `org-mode` repo; the Emacs config here
  (org, org-roam, org-journal, agenda commands) points at it. Keep notes
  content out of this repo.

## Verifying changes

CI runs on every PR and push to `main`; reproduce locally before pushing:

- `python3 -m py_compile install.py`
- `zsh -n zshrc`
- Elisp: `check-parens` and `read` over `emacs.d/init.el`, `early-init.el` and
  `lisp/*.el` (see the "Elisp syntax" step in `ci.yml`).
- Lua: `luajit -bl <file>` for each file under `config/nvim`.
- Installer: `HOME=$(mktemp -d) python3 install.py`, then check
  `$HOME/.emacs.d/init.el` and `$HOME/.config/nvim/init.lua` exist.

## Rules

- Never commit secrets, tokens, or machine-specific private data.
- Keep commit messages short and descriptive.
