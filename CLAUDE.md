# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Overview

This is a personal dotfiles repository that manages shell configurations, Emacs setups, and development tools for macOS. The repository uses a symlink-based approach to deploy configurations from this central location to the home directory.

Most of the repository is dedicated to Emacs configuration.

## Repository Architecture

1. **dotfiles/** - Shell and tool configurations that symlink to `~/`

   - `.zshrc`, `.bashrc`, `.bash_profile`, `.zprofile` - Shell startup files
   - `.tmux.conf` - Tmux configuration
   - `.emacs-profiles.el` - Chemacs2 profile selector

2. **emacs/** - Multiple Emacs configurations using Chemacs2

   - `cfclrk/` - Primary Emacs configuration using Elpaca package manager
   - `min-*` directories - Minimal test configurations for specific features
   - Chemacs2 allows switching between profiles with `emacs --with-profile <name>`

3. **bin/** - Utility scripts that symlink to `~/bin`

4. **.config/** - XDG configuration directory

### Working with the Primary Emacs Config (cfclrk)

The main Emacs configuration (`emacs/cfclrk/`) uses:

- **Elpaca** as the package manager (not package.el or straight.el)
- `init-elpaca.el` - Elpaca bootstrap code
- `init-functions.el` - Custom elisp functions
- `init.el` - Main configuration entry point

When making changes to Emacs configuration, edit files in `emacs/cfclrk/` (they are symlinked to `~/emacs/cfclrk/`).

## Shell Configuration

### Fish Shell (Primary interactive shell)

Fish configuration:

- `.config/fish/config.fish` - Main fish configuration
- `.config/fish/functions/` - Fish functions, one per file (autoloaded)

### Zsh

The zsh configuration uses oh-my-zsh. Key files:

- `dotfiles/.zshrc` - Main zsh configuration
- `dotfiles/.zprofile` - Zsh profile (runs on login shells)

## Terminal Emulator

Rex (https://www.superlogical.com/rex) is the daily driver for terminal use. We are actively learning how to use Rex better. Be on the lookout for better ways to incorporate Rex into daily workflows.

Ghostty is our back-up or alternative terminal emulator.
