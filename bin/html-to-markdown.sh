#!/usr/bin/bash

function convert() {
    sed -e 's/<a href="\([^"]*\)">\([^<]*\)<\/a>/[\2](\1)/g' \
        -e 's/<strong>\([^<]*\)<\/strong>/**\1**/g' \
        -e 's/<b[^>]*>\([^<]*\)<\/b>/**\1**/g' \
        -e 's/<em>\([^<]*\)<\/em>/*\1*/g' \
        -e 's/<i>\([^<]*\)<\/i>/*\1*/g' \
        -e 's/<code>\([^<]*\)<\/code>/`\1`/g' \
        -e 's/<h1[^>]*>/\n# /g' \
        -e 's/<h2[^>]*>/\n## /g' \
        -e 's/<h3[^>]*>/\n### /g' \
        -e 's/<h4[^>]*>/\n#### /g' \
        -e 's/<h5[^>]*>/\n##### /g' \
        -e 's/<h6[^>]*>/\n###### /g' \
        -e 's/<p[^>]*>/\n\n/g' \
        -e 's/<div[^>]*>/\n\n/g' \
        -e 's/<li[^>]*>/\n* /g' \
        -e 's/<hr[^>]*>/\n---\n/g' \
        -e 's/<br[^>]*>/\n/g' \
        -e 's/<[^>]*>//g' \
        -e 's/&lt;/</g' \
        -e 's/&gt;/>/g' \
        -e 's/&amp;/\&/g' \
        -e 's/&quot;/"/g' \
        -e 's/&nbsp;/ /g' \
        -e $'s/\u00a0/ /g' \
        -e 's/^[ \t]*//' \
        -e '/^$/N;/\n$/D'
}

function trim_newlines() {
    tr -d '\r'
}

function trim_leading_empty_lines() {
    awk 'NF {p=1} p'
}

function trim_trailing_new_lines() {
    tac | trim_leading_empty_lines | tac
}

convert | trim_newlines | trim_leading_empty_lines | trim_trailing_new_lines
