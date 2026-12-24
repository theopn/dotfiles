#############################
#              __
#  ____  _____/ /_  __________
# /_  / / ___/ __ \/ ___/ ___/
#  / /_(__  ) / / / /  / /__
# /___/____/_/ /_/_/   \___/
##############################

# .zshenv -> .zprofile -> .zshrc -> .zlogin
#
# Interactive shell config


# Shared history across sessions
setopt share_history
# Vim mode & faster key timeout
bindkey -v
KEYTIMEOUT=1
# By default, Normal mode -> / is search
bindkey '^R' history-incremental-search-backward
# C-x C-e to edit the command int $EDITOR
autoload -z edit-command-line
zle -N edit-command-line
bindkey "^X^E" edit-command-line


##### Alias #####
alias cl='clear'

alias ga='git add'
alias gcm='git commit -m'
alias gss='git status'

alias nv='neovide --fork'
alias v=nvim

# --git and --total-size are also useful, but omitted for performance
alias l='eza --color=auto --icons=auto  --long --all --header --time-style=long-iso'


##### Functions #####
mkcd() { mkdir -p $1; cd $1 }

numfiles() {
  num=$(ls -A $1 | wc -l)
  echo "$num files in $1"
}

# c for archive, z for gzip, v for verbose, f for file
tarmake() { tar -czvf ${1}.tar.gz $1 }

# x for extracting, v for verbose, f for file
tarunmake() { tar -zxvf $1 }


##### External Tools #####
if (( $+commands[fd] )); then
  export FZF_DEFAULT_COMMAND='fd --hidden --strip-cwd-prefix --exclude ".git"'
fi
export FZF_DEFAULT_OPTS='--layout=reverse --cycle --height=50% --margin=5% --border=double'

if (( $+commands[fzf] )); then
  source <(fzf --zsh)
fi

if (( $+commands[zoxide] )); then
  eval "$(zoxide init zsh --cmd c)"
fi

