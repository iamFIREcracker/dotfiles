setlocal suffixesadd+=.ts,.js

setl matchpairs=(:),{:},[:],<:>

inoremap <buffer> <expr> <c-n> pumvisible() ? "\<c-n>" : "\<c-x>\<c-o>"

setl formatexpr=NeoformatExpr()
call PrettierIndentInit()

" Soft-wrap: automatic indentation of 3 characters (it's 2 there, but then there
" is an additional one used by `:h showbreak`
setl wrap
setl breakindent
setl breakindentopt+=shift:2

" " Abbreviations {{{

" call MakeSpacelessBufferIabbrev('if',      'if (HERE)')
" call MakeSpacelessBufferIabbrev('rt',      'return HERE;')
" call MakeSpacelessBufferIabbrev('for',     'for (HERE) {}<left><cr>')
" call MakeSpacelessBufferIabbrev('while',   'while (HERE) {}<left><cr>')
" call MakeSpacelessBufferIabbrev('clog', 'console.log();<left><left>')
" call MakeSpacelessBufferIabbrev('cerr', 'console.error(HERE);')

" " }}}
