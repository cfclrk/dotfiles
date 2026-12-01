#!/bin/bash

eval "$(/opt/homebrew/bin/brew shellenv)"

paths=($HOME/bin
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
       $HOMEBREW_PREFIX/opt/texinfo/bin)

for path in "${paths[@]}"; do
    PATH=$path:$PATH
done

PATH=$(go env GOPATH)/bin:$PATH

# pyenv
if command -v pyenv > /dev/null; then
   eval "$(pyenv init - bash)"
   eval "$(pyenv virtualenv-init -)"
fi

. ~/.bashrc
