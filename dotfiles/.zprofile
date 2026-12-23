eval "$(/opt/homebrew/bin/brew shellenv)"

# Setting XDG_CONFIG_HOME makes more programs use it
export XDG_CONFIG_HOME="$HOME/.config"

# In zsh, path is an array version of $PATH
path=($HOME/bin
      $HOME/.local/bin
      $HOME/.cargo/bin
      $HOME/.cabal/bin
      $HOME/.ghcup/bin
      $HOMEBREW_PREFIX/sbin
      $HOMEBREW_PREFIX/opt/curl/bin
      $HOMEBREW_PREFIX/opt/coreutils/libexec/gnubin
      $HOMEBREW_PREFIX/opt/findutils/libexec/gnubin
      $HOMEBREW_PREFIX/opt/libpq/bin
      $HOMEBREW_PREFIX/opt/make/libexec/gnubin
      $HOMEBREW_PREFIX/opt/texinfo/bin
      $path)

# Added by OrbStack: command-line tools and integration
# This won't be added again if you remove it.
source ~/.orbstack/shell/init.zsh 2>/dev/null || :
