setlocal colorcolumn=0 nolist

function! SwitchBufOpen(sbmode) abort
    let switchbufsave = &switchbuf
    let &switchbuf = a:sbmode
    execute "normal \<CR>"
    let &switchbuf = switchbufsave
endfunction
nnoremap <buffer> o      :call SwitchBufOpen('split')<CR>
nnoremap <buffer> <C-X>  :call SwitchBufOpen('split')<CR>
nnoremap <buffer> gO     :call SwitchBufOpen('vsplit')<CR>
nnoremap <buffer> <C-V>  :call SwitchBufOpen('vsplit')<CR>
nnoremap <buffer> O      :call SwitchBufOpen('newtab')<CR>
nnoremap <buffer> <C-T>  :call SwitchBufOpen('newtab')<CR>

nnoremap <buffer> gq :cclose<CR>
