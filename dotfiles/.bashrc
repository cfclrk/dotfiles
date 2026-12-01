# ~/.bashrc: executed by bash(1) for non-login shells.

# If not running interactively, don't do anything
case $- in
    *i*) ;;
    *) return;;
esac

# don't put duplicate lines or lines starting with space in the history.
# See bash(1) for more options
HISTCONTROL=ignoreboth

# append to the history file, don't overwrite it
shopt -s histappend

# for setting history length see HISTSIZE and HISTFILESIZE in bash(1)
HISTSIZE=1000
HISTFILESIZE=2000

# check window size after each command, update LINES and COLUMNS if necessary
shopt -s checkwinsize

# If set, the pattern "**" used in a pathname expansion context will
# match all files and zero or more directories and subdirectories.

# Note: Apple bash does not support globstar
#shopt -s globstar

. ~/bin/colors.sh
. ~/.functions.sh
if [ -e ~/.extras.sh ]; then
    . ~/.extras.sh
fi

case "$TERM" in
    xterm*|rxvt*|screen*)
        PS1="${Blue}\w ${Cyan}\$ ${Color_Off}"
        ;;
    *)
        # term is probably dumb, e.g. doing an scp operation
        ;;
esac

if [ $(uname -s) = 'Darwin' ]; then
    if [ -f $(brew --prefix)/etc/bash_completion ]; then
        . $(brew --prefix)/etc/bash_completion
    fi
fi

# aws CLI yumminess
complete -C aws_completer aws
