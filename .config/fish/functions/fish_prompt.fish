function fish_prompt --description 'Write out the prompt'
    set -l last_status $status

    set -l status_color (set_color -o green)

    if test $last_status -ne 0
        set status_color (set_color -o red)
    end

    set -l normal (set_color normal)

    printf '%s❯%s %s%s%s %s(%s)%s\n%s$%s ' \
        "$(set_color -o brmagenta)" "$normal" \
        "$(set_color green)" (prompt_pwd --dir-length 0) "$normal" \
        "$status_color" $last_status "$normal" \
        "$(set_color -o red)" "$normal"
end
