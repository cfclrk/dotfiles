case $- in
    *i*) ;;
    *) return;;
esac

HISTCONTROL=ignoreboth
shopt -s histappend
HISTSIZE=10000
HISTFILESIZE=20000

shopt -s checkwinsize

PS1='\[\e[34m\]\w \[\e[36m\]\$\[\e[0m\] '

# Read a .env file
s() { set -a; . "${1:?file path required}"; set +a; }
