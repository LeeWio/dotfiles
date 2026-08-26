# 🐱 Wei's Dotfiles

Welcome to your personal dotfiles repository! This repository is designed to centralize, manage, and version-control your development configurations (Emacs, Shell, Git, etc.) on macOS.

## 📂 Directory Structure

This repository is organized using the **GNU Stow** convention, where each subfolder corresponds to a package (application), mirroring the layout of your home directory (`$HOME`):

```
~/dotfiles/
├── README.md           # This documentation
├── bootstrap.sh        # Zero-dependency symlink & deployment script
└── emacs/              # Emacs configuration package
    └── .emacs.d/       # Mirrors ~/.emacs.d/ in your home directory
        ├── .gitignore  # Ignore caches and packages
        ├── early-init.el # Fast, visual pre-initialization
        └── init.el     # Catppuccin theme, Next.js, and Spring Boot environment
```

---

## 🚀 Getting Started & Syncing

### Method 1: Automatic Bootstrap (Recommended)

Simply run the included `bootstrap.sh` script. It will automatically symlink your configurations. If `stow` is installed (via Homebrew), it will use it; otherwise, it will gracefully fallback to manual symlinks:

```bash
cd ~/dotfiles
chmod +x bootstrap.sh
./bootstrap.sh
```

### Method 2: Using GNU Stow (Standard Unix Way)

If you prefer to manage symlinks manually with GNU Stow, install it via Homebrew:

```bash
brew install stow
```

Then, link your configurations:

```bash
cd ~/dotfiles
stow emacs   # Symlinks ~/.emacs.d/ contents from ~/dotfiles/emacs/
```

To unlink/remove symlinks:

```bash
stow -D emacs
```

---

## 🛠️ Adding New Configurations

You can easily expand this repository to track other tools (e.g., Zsh, Git, VS Code):

### Example: Tracking your Git config (`~/.gitconfig`)

1. Create a directory structure mirroring your home directory:
   ```bash
   mkdir -p ~/dotfiles/git
   ```
2. Move your existing `.gitconfig` into that folder:
   ```bash
   mv ~/.gitconfig ~/dotfiles/git/.gitconfig
   ```
3. Link it:
   ```bash
   cd ~/dotfiles
   stow git  # Or run ./bootstrap.sh
   ```

Now, `~/.gitconfig` is a symlink pointing to your `~/dotfiles/git/.gitconfig`, and you can commit and push it!

---

## 💾 Saving to GitHub / Git Hosting

To save your configurations and back them up online:

1. Initialize a git repository:
   ```bash
   cd ~/dotfiles
   git init
   git add .
   git commit -m "feat: initial dotfiles commit with Emacs config"
   ```
2. Create a repository on GitHub (e.g., `dotfiles`) and push it:
   ```bash
   git remote add origin https://github.com/YOUR_USERNAME/dotfiles.git
   git branch -M main
   git push -u origin main
   ```

Now your entire development environment is backed up and ready to be replicated on any new Mac with a single command!
