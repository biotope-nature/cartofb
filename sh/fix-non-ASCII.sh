#!/usr/bin/env bash

set -e

echo "Starting conversion of non-ASCII characters in R/*.R files..."

for file in R/*.R; do
    if [ -f "$file" ]; then
        echo "Processing: $file"

        awk '
        {
            if (index($0, "#") > 0) {
                comment_pos = index($0, "#")
                code_part = substr($0, 1, comment_pos - 1)
                comment_part = substr($0, comment_pos)

                gsub(/é/, "\\u00e9", code_part)
                gsub(/è/, "\\u00e8", code_part)
                gsub(/ê/, "\\u00ea", code_part)
                gsub(/ë/, "\\u00eb", code_part)
                gsub(/à/, "\\u00e0", code_part)
                gsub(/â/, "\\u00e2", code_part)
                gsub(/ä/, "\\u00e4", code_part)
                gsub(/ç/, "\\u00e7", code_part)
                gsub(/ù/, "\\u00f9", code_part)
                gsub(/û/, "\\u00fb", code_part)
                gsub(/ü/, "\\u00fc", code_part)
                gsub(/ô/, "\\u00f4", code_part)
                gsub(/ö/, "\\u00f6", code_part)
                gsub(/î/, "\\u00ee", code_part)
                gsub(/ï/, "\\u00ef", code_part)
                gsub(/É/, "\\u00c9", code_part)
                gsub(/È/, "\\u00c8", code_part)
                gsub(/Ê/, "\\u00ca", code_part)
                gsub(/À/, "\\u00c0", code_part)
                gsub(/Ç/, "\\u00c7", code_part)
                gsub(/Ù/, "\\u00d9", code_part)
                gsub(/Ô/, "\\u00d4", code_part)

                print code_part comment_part
            } else {
                gsub(/é/, "\\u00e9")
                gsub(/è/, "\\u00e8")
                gsub(/ê/, "\\u00ea")
                gsub(/ë/, "\\u00eb")
                gsub(/à/, "\\u00e0")
                gsub(/â/, "\\u00e2")
                gsub(/ä/, "\\u00e4")
                gsub(/ç/, "\\u00e7")
                gsub(/ù/, "\\u00f9")
                gsub(/û/, "\\u00fb")
                gsub(/ü/, "\\u00fc")
                gsub(/ô/, "\\u00f4")
                gsub(/ö/, "\\u00f6")
                gsub(/î/, "\\u00ee")
                gsub(/ï/, "\\u00ef")
                gsub(/É/, "\\u00c9")
                gsub(/È/, "\\u00c8")
                gsub(/Ê/, "\\u00ca")
                gsub(/À/, "\\u00c0")
                gsub(/Ç/, "\\u00c7")
                gsub(/Ù/, "\\u00d9")
                gsub(/Ô/, "\\u00d4")

                print
            }
        }
        ' "$file" > "$file.tmp" && mv "$file.tmp" "$file"

    fi
done

echo "All replacements complete! Run devtools::check() to verify."
