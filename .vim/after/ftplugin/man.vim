setlocal colorcolumn=0 nolist textwidth=0 relativenumber


function! MoveToSection(reverse) abort "{{{
      call search('^[A-Z]\+', a:reverse ? 'bW' : 'W')
endfunction "}}}"

nnoremap [[ :call MoveToSection(1)<CR>
nnoremap ]] :call MoveToSection(0)<CR>
