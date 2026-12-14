setl foldmethod=marker

setl commentstring=--%s
setl tw=0
function! DadbodInit() abort
    let line = getline(".")

    if line =~ ';DB '
        execute line[1:]
        echo 'Loaded: ' . line[1:]
    else
        echohl ErrorMsg
        echo 'Line not starting with `;DB `: ' . line
        echohl NONE
    endif
endfunction

nnoremap <buffer> <silent> <localleader>cc :call DadbodInit()<CR>
nnoremap <buffer> <silent> <Enter> vap:DB w:db<CR>
xnoremap <buffer> <silent> <Enter> :DB w:db<CR>

setl formatexpr=NeoformatExpr()
call PrettierIndentInit()

nnoremap <buffer> <silent> <C-Q> vip:Neoformat<CR>
setl foldmethod=marker
