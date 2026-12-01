function ruby-uninstall-gems
    for gem in (gem list --no-versions)
        gem uninstall $gem -aIx
    end
end
