if not set -q TMUX

    set -gx EMACS emacs

    # Quit this one with M-x server-edit (C-x #)
    set -gx EDITOR emacsclient

    # emacsclient uses ALTERNATE_EDITOR if there was a problem. Quit this one
    # with M-x save-buffers-kill-terminal (C-x C-c)
    set -gx ALTERNATE_EDITOR "$EMACS --with-profile minimal"

    /opt/homebrew/bin/brew shellenv | source

    set PATH \
        $HOME/bin \
        $HOME/.local/bin \
        $HOME/.cargo/bin \
        $HOME/.cabal/bin \
        $HOME/.ghcup/bin \
        $HOMEBREW_PREFIX/sbin \
        $HOMEBREW_PREFIX/opt/curl/bin \
        $HOMEBREW_PREFIX/opt/coreutils/libexec/gnubin \
        $HOMEBREW_PREFIX/opt/findutils/libexec/gnubin \
        $HOMEBREW_PREFIX/opt/libpq/bin \
        $HOMEBREW_PREFIX/opt/make/libexec/gnubin \
        $HOMEBREW_PREFIX/opt/texinfo/bin \
        $PATH

    for i in (string split : (go env GOPATH))
        set PATH $i/bin $PATH
    end

    # Setting XDG_CONFIG_HOME makes more programs use it
    set -gx XDG_CONFIG_HOME ~/.config

    # frum for managing ruby versions - this prepends to $PATH
    if command -v frum >/dev/null
        frum init | source
    end

    # jenv for java - this prepends to $PATH
    if command -v jenv >/dev/null
        jenv init - | source
    end

    # pyinstaller options for python binaries
    set -gx PYTHON_CONFIGURE_OPTS --enable-framework
end

if status is-interactive
    # Kubernetes
    abbr -a k kubectl
    abbr -a kn "kubectl config set-context (kubectl config current-context) --namespace"
end
