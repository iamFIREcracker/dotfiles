" The default `yamlComment` region definition will mark even the spacve
"
"     syn region  yamlComment         display oneline start='\%\(^\|\s\)#' end='$'
"                 \                   contains=yamlTodo
"
" Instead, I only want to match from the sharpsign till the end of the line,
" hence the use of a zero-width look-behind assertion (\@<=)
syn clear yamlComment
syn region  yamlComment         display oneline start='\%\(^\|\s\)\@<=#' end='$'
            \                   contains=yamlTodo
