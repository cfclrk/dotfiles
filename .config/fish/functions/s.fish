function s --description "Export environment variables from a file"
    test -z "$argv[1]"; and echo "Error: arg1 must be a file path"; and return 1
    set envFile $argv[1]
    for line in (cat $envFile)
        if test -n $line
            # Another option is to just do "export $line", but that doesn't
            # expand ~, and probably some other things.
            s-line "$line"
        end
    end
end
