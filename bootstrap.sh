#!/bin/bash

# Wei's Dotfiles Bootstrap Script
# Highly robust, supporting both GNU Stow and zero-dependency fallback symlinking for multiple packages.

set -e

# Define colors for beautiful logging
GREEN='\033[0;32m'
BLUE='\033[0;34m'
YELLOW='\033[1;33m'
RED='\033[0;31m'
NC='\033[0m' # No Color

echo "==========================================="
echo "        🐱 Wei's Dotfiles Bootstrap        "
echo "==========================================="

DOTFILES_DIR="$HOME/dotfiles"

# Check if GNU Stow is installed
if command -v stow >/dev/null 2>&1; then
    echo "[✔] GNU Stow detected! Linking configurations using Stow..."
    cd "$DOTFILES_DIR"
    stow emacs git zsh kitty
    echo "[✔] Stow linking complete!"
else
    echo "[!] GNU Stow not detected. Falling back to zero-dependency symlinking..."
    
    # Ensure directories exist
    mkdir -p "$HOME/.emacs.d"
    mkdir -p "$HOME/.config"
    
    # Link Emacs
    echo "[+] Linking Emacs..."
    ln -sf "$DOTFILES_DIR/emacs/.emacs.d/init.el" "$HOME/.emacs.d/init.el"
    ln -sf "$DOTFILES_DIR/emacs/.emacs.d/early-init.el" "$HOME/.emacs.d/early-init.el"
    ln -sf "$DOTFILES_DIR/emacs/.emacs.d/.gitignore" "$HOME/.emacs.d/.gitignore"
    
    # Link Git
    echo "[+] Linking Git..."
    ln -sf "$DOTFILES_DIR/git/.gitconfig" "$HOME/.gitconfig"
    
    # Link Zsh
    echo "[+] Linking Zsh..."
    ln -sf "$DOTFILES_DIR/zsh/.zshrc" "$HOME/.zshrc"
    ln -sf "$DOTFILES_DIR/zsh/.zprofile" "$HOME/.zprofile"
    
    # Link Kitty
    echo "[+] Linking Kitty..."
    ln -sf "$DOTFILES_DIR/kitty/.config/kitty" "$HOME/.config/kitty"
    
    echo "[✔] Zero-dependency symlinking complete!"
fi

echo "==========================================="
echo "🎉 All configurations successfully linked! "
echo "==========================================="
