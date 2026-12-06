#!/bin/sh
# Symlink these configs into ~/.config (backs up anything already there).
set -e
DOT="$(cd "$(dirname "$0")" && pwd)"
mkdir -p "$HOME/.config"
for item in kitty nvim fish fastfetch starship.toml; do
  target="$HOME/.config/$item"
  if [ -e "$target" ] && [ ! -L "$target" ]; then
    mv "$target" "$target.bak"
    echo "backed up $target -> $target.bak"
  fi
  ln -sfn "$DOT/.config/$item" "$target"
  echo "linked $target"
done
