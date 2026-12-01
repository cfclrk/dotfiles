#!/usr/bin/env bash

s() {
    [[ -n "$1" ]] || {
        echo "Error: arg1 must be a file path."
        return 1
    }
    envFile="$1"

    # Probably don't need to go line by line. Just run export on the whole
    # thing.
    while read -r line; do
        if test -n "$line"; then
            eval "export $line"
        fi
    done <"$envFile"
}

function concatPdf {
    gs -q -sPAPERSIZE=letter -dNOPAUSE -dBATCH -sDEVICE=pdfwrite \
       -sOutputFile=output.pdf file1.pdf file2.pdf
}
