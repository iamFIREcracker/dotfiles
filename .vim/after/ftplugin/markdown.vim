setlocal spell
let b:delimitMate_nesting_quotes = ['`']

" Soft wrap
setl wrap
setl breakindent

setl formatoptions+=r " Pressing enter does not break out of the _comment_
setl formatoptions+=o " Pressing o/O does not break out of the _comment_

setl commentstring=>\ %s

nnoremap <buffer> <localleader>cc :STTConnect
nnoremap <buffer> <localleader>cd :STTDisconnect
nnoremap <buffer> <C-J> :<C-U>call SelectAndSendToTerminal('vv')<cr>
xnoremap <buffer> <C-J> :<C-U>call SendSelectionToTerminal(visualmode())<cr>

xnoremap <buffer> [4~ :w! /tmp/vim_selection<CR>:0tab terminal sh -c "cat /tmp/vim_selection \| vipe \| mdown-to-cb; rm /tmp/vim_selection"<CR>
nnoremap <buffer> [4~ :w! /tmp/vim_selection<CR>:0tab terminal sh -c "cat /tmp/vim_selection \| vipe \| mdown-to-cb; rm /tmp/vim_selection"<CR>
