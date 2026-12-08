# Add extra directories to path (keeping PATH free of duplicates when
# this file is re-sourced)
typeset -U path
for d in $HOME/go/bin $HOME/.dotnet/tools $HOME/.cargo/bin $HOME/.local/bin /Applications/Docker.app/Contents/Resources/bin; do
  if [[ -d $d ]]; then
    path=($d $path)
  fi
done

export ZSH="$HOME/.oh-my-zsh"
ZSH_THEME="agnoster"
ZSH_THEME_RANDOM_CANDIDATES=(maran geoffgarside tonotdo michelebologna)

# Enable agent forwarding support
zstyle :omz:plugins:ssh-agent agent-forwarding yes

# Which plugins to load
plugins=(bazel brew dirhistory docker dotnet git golang rust ssh-agent zsh-autosuggestions)

source $ZSH/oh-my-zsh.sh

# Preferred editor for local and remote sessions
export EDITOR='nvim'
# Custom aliases
alias vim="nvim"

if [[ -o interactive ]] && (( $+commands[fortune] )); then
  fortune
fi
