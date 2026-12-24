#!/usr/bin/env bash

# macOS utilities
if [[ "$OSTYPE" == "darwin"* ]] || [[ "$OSTYPE" == "macOS" ]]; then
  stow aerospace
fi

stow bash
stow fastfetch
# Create symlink for individual "leaf" files instead of directories
stow --no-folding fish
stow git

stow --no-folding kitty

stow lf
stow nvim
stow neovide
stow starship
stow tmux
stow --no-folding vim
stow wezterm
stow zsh

