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

# ZSH is my login shell, I don't want anything blocking.
# So my preferred workflow is:
# 1. machine boots up to TTY
# 2. I manually invoke this alias
# 3. Launch my window manager
# 4. Subsequent processes (e.g., terminal running Fish) inherits opened keychain
alias keychain_load='eval "$(keychain --eval id_ed25519 id_rsa)"';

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


##### Very simple prompt with Vim indicator #####
# it always resets to insert mode
typeset -g _vi_mode=I
function zle-keymap-select zle-line-init {
  case $KEYMAP in
    vicmd) _vi_mode="N" ;;
    *)     _vi_mode="I" ;;
  esac
  zle reset-prompt
}
zle -N zle-keymap-select
zle -N zle-line-init

setopt prompt_subst
# %(5~|%-1~/…/%3~|%4~) - IF path_len > 5 THEN print 1st element; print /.../; print last 3 elem; ELSE print 4 elem;
PROMPT='${_vi_mode}| %F{cyan}%K{black}%(5~|%-1~/.../%3~|%4~)%f%k %# '

##### External Tools #####
if (( $+commands[fd] )); then
  export FZF_DEFAULT_COMMAND='fd --hidden --strip-cwd-prefix --exclude ".git"'
fi

if (( $+commands[fzf] )); then
  export FZF_DEFAULT_OPTS='--layout=reverse --cycle --height=50% --margin=5% --border=double'
  source <(fzf --zsh)
fi

if (( $+commands[zoxide] )); then
  eval "$(zoxide init zsh --cmd c)"
fi

