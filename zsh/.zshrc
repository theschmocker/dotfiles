if [[ -f /opt/homebrew/bin/brew ]]; then
	eval "$(/opt/homebrew/bin/brew shellenv)"
fi

VI_MODE_DISABLE_CLIPBOARD=true
VI_MODE_SET_CURSOR=true
KEYTIMEOUT=1

# Path to oh-my-zsh installation.
export ZSH="$HOME/.oh-my-zsh"

# See https://github.com/robbyrussell/oh-my-zsh/wiki/Themes
ZSH_THEME="af-magic"

zstyle ':omz:update' frequency 30
plugins=(
  git
  nvm
  vi-mode
  zsh-syntax-highlighting
)

source "$ZSH/oh-my-zsh.sh"
# Clean up af-magic theme prompt a bit
RPS1=""
function afmagic_dashes { }


# /oh-my-zsh


# Preferred editor for local and remote sessions
if [[ -n $SSH_CONNECTION ]]; then
  export EDITOR='vim'
else
  export EDITOR='nvim'
fi

source ~/.bash_aliases

# bindkey '^K' up-line-or-history
# bindkey '^J' down-line-or-history
bindkey '^P' up-line-or-history
bindkey '^N' down-line-or-history

autoload -Uz edit-command-line
zle -N edit-command-line
# wraps edit-command-line to set an environment variable I can use to detect
# command line editing in my neovim config
my-edit-command-line() {
	local -x __ZSH_EDIT_COMMAND="1"
	edit-command-line
}
zle -N my-edit-command-line
bindkey '^F' my-edit-command-line


# Go
export GOPATH=$HOME/go
export PATH=$PATH:${GOPATH//://bin:}/bin

# Deno
export DENO_INSTALL="$HOME/.deno"
export PATH="$DENO_INSTALL/bin:$PATH"

# Emacs
export PATH=$HOME/.emacs.d/bin:$PATH
export PATH=$HOME/.config/emacs/bin:$PATH

# Various path inclusions
export PATH=$HOME/bin:$PATH
export PATH=$HOME/.local/bin:$PATH
export PATH=$HOME/.composer/vendor/bin:$PATH

# FZF
# Set up fzf key bindings and fuzzy completion
source <(fzf --zsh)

export FZF_DEFAULT_COMMAND='ag --hidden --ignore .git -g ""'

export DOTNET_CLI_TELEMETRY_OPTOUT=1

export MANPAGER="bat -l man -p"

export HISTSIZE=500000
export SAVEHIST=$HISTSIZE

nvc () {
	local config_path="$DOTFILES_PATH/nvim/.config/nvim"
	nvim "$config_path" -c "cd $config_path"
}

dots () {
	cd "$DOTFILES_PATH"
}

prj () {
	local projects_path="$HOME/projects"
	local choice="$(ls $projects_path | fzf --prompt 'cd to project:')"
	cd "$HOME/projects/$choice"
}

if [[ -f $HOME/.env.zsh ]]; then
  source $HOME/.env.zsh
fi

if uname -s | grep -q "Linux"; then
    alias open="xdg-open"
    alias pbpaste="wl-paste"
    alias pbcopy="wl-copy"
fi

z() {
	if ! [ -z "$ZELLIJ" ]; then
		echo "Already inside of a zellij session"
		return 1
	fi

	zellij -s "$(basename $(pwd))"
}

ztab() {
	if [ -z "$ZELLIJ" ]; then
		echo "Must be inside of a zellij session"
		return 1
	fi

	if [ -z "$1" ]; then
		zellij action new-tab
	else
		zellij action new-tab --name "$1"
	fi
}

cdnv() {
	(cd "$1" && nvim)
}

if command -v cowsay &> /dev/null; then
	cowsay "Hello from Computer"
fi
