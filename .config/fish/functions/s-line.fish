function s-line
    test -z "$argv[1]"; and echo "Error [s-line]: arg1 must be a string"; and return 1
    set line $argv[1]
    set item (string split -m 1 '=' $line)
    eval set -gx $item[1] $item[2]
end
