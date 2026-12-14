setlocal omnifunc=javacomplete#Complete
inoremap <buffer> <expr> <c-n> pumvisible() ? "\<c-n>" : "\<c-x>\<c-o>"

" Abbreviations {{{

call MakeSpacelessBufferIabbrev('if',      'if (HERE)')
call MakeSpacelessBufferIabbrev('rt',      'return HERE;')
call MakeSpacelessBufferIabbrev('for',     'for (HERE) {}<left><cr>')
call MakeSpacelessBufferIabbrev('while',   'while (HERE) {}<left><cr>')
call MakeSpacelessBufferIabbrev('println', 'System.out.println(HERE);')

" }}}
