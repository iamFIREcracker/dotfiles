setlocal suffixesadd+=.js,.ts

let b:tbone_join_lines_with = '@@' " I have @@ configured as multi-line marker inside node-rlwrap
let b:tbone_always_send_cr = v:true " Always send CR, even for one-liners

function! SelectTopLevelExpression(around) abort " {{{
    let motion = ''

    " Let's start by jumping to the end of the line: that's because
    " the cursor might be at the befinning of a function declaration (i.e.
    " with no outermost pair to jump to), so this hopefully moves the cursor to
    " the opening curly brace
    let motion .= 'g_'

    " However, the previous motion might have moved the cursor on a `;` char,
    " one that does not have a pair defined; so in that case, move the cursor
    " one char to the left (i.e. on a closing curly brace)
    let line = getline('.')
    if line[len(line) - 1] == ';'
        let motion .= 'h'
    endif

    " Jump to the outmost _pair_; this should gracefully handle the case where
    " the cursor is in the middle of:
    "
    " - array definitions (single, and nested ones)
    " - function parameters (i.e. its signature)
    " - or simply inside a nested block
    let motion .= '99[%'

    if a:around
        let motion .= 'V%'
    else
        let motion .= 'vi{'
    endif

    " Finally run the motion.  Note, `normal` instead of `normal!` needs to be
    " used, or otherwise we won't be able to use user-defined mappings
    echom motion
    execute "normal " . motion
endfunction " }}}
vnoremap <buffer> <silent>af :<C-U>call SelectTopLevelExpression(1)<CR>
onoremap <buffer> <silent>af :normal Vaf<CR>
vnoremap <buffer> <silent>if :<C-U>call SelectTopLevelExpression(0)<CR>
onoremap <buffer> <silent>if :normal vif<CR>

function! HighlightJavascriptRepl() abort " {{{
    syn match replPrompt /\v\>/
    syn match replComment /\v^\/\/.*/

    " syn match replResult /\v^#\<[^>]+\>$/
    hi def link replResult Debug
    hi def link replComment Comment
endfunction "}}}

function! InitializeJavascriptRepl() abort "{{{
    call HighlightJavascriptRepl()
endfunction "}}}

function! JavascriptCurrentWindowPlusNodeOnes() abort " {{{
    let focused_win = win_getid()

    for tab in gettabinfo()
        for win in tab.windows
            if win != focused_win
                let bufname = bufname(winbufnr(win))

                if bufname !~? 'node'
                    let winnr = win_id2win(win)
                    execute winnr . 'close'
                endif
            endif
        endfor
    endfor
endfunction " }}}

function! SetupJavascriptProjectMappings() abort " {{{
    nnoremap <buffer> <C-W>o :call JavascriptCurrentWindowPlusNodeOnes()<cr>
    nnoremap <buffer> <C-W>O :call JavascriptCurrentWindowPlusNodeOnes()<cr>
    nnoremap <buffer> <C-W><C-O> :call JavascriptCurrentWindowPlusNodeOnes()<cr>
endfunction " }}}

" function! OpenNodeRepl() abort "{{{
"     call term_start("bash -c node-repl", {
"                 \ "term_finish": "close",
"                 \ "vertical": 1
"                 \ })
"     call InitializeJavascriptRepl()
"     call SetupJavascriptProjectMappings()
" endfunction "}}}
" nnoremap <buffer> <localleader>o :call OpenNodeRepl()<cr>

" function! ConnectNodeInspect() abort "{{{
"     let l:host = input("Host: ", "localhost")
"     let l:port = input("Port: ", "9229")
"     let l:cmd = "node --experimental-repl-await inspect " . l:host . ":" . l:port

"     belowright call term_start(l:cmd, {
"                 \ "term_finish": "close",
"                 \ })
"     wincmd k
" endfunction " }}}
" nnoremap <buffer> <localleader>cc :call ConnectNodeInspect()<cr>
" nnoremap <buffer> <localleader>cd :STTDisconnect

" Fix windows:
" - <c-w>j: select window below -- Vlime Connection
" - <c-w>J: move it to the far bottom (and expand horizontally)
" - <c-w>k: select window above --  the actual lisp buffer
" - <c-w>H: move it to the far right (and expand vertically)
" nnoremap <buffer> <localleader>W <c-w>j<c-w>J<c-w>k<c-w>H


" function! InModule() abort "{{{
"     let modules = split(system('grep --fixed-strings "inModule(module.id)" ' . fnameescape(expand("%")) . '| uniq')) " its fine
"     if len(modules) == 0
"         echom "Could not find any inModule lines..."
"         return
"     elseif len(modules) > 1
"         echom "Found too many inModule lines..."
"         return
"     endif
"
"     call SendToTerminal('inModule("' . fnameescape(expand("%:p")) . '")')
" endfunction " }}}
" nnoremap <buffer> <silent> <localleader>i :call InModule()<cr>

" Sometimes I create a Javascript buffer starting from a .plan one (via
" :NarrowRegion); the problem with that though, is that I have a custom `gq`
" mapping defined for plan files, a mapping which I don't want to use while
" editing javascript files.
"
" Hence we nuke it!
silent! unmap <buffer> gq

nnoremap <buffer> <localleader>cc :let g:tbone_write_pane=input('tbone_write_pane (e.g., right, last): ')<cr>
xnoremap <buffer> [4~ :Twrite!<CR>
nmap <buffer> [4~ :call Saveview()<CR>Vaf:Twrite!<CR>:call Restoreview()<CR>

setl formatexpr=NeoformatExpr()
call PrettierIndentInit()

" Soft-wrap: automatic indentation of 3 characters (it's 2 there, but then there
" is an additional one used by `:h showbreak`
setl wrap
setl breakindent
setl breakindentopt+=shift:2

" " Abbreviations {{{

" call MakeSpacelessBufferIabbrev('if',   'if (HERE)')
" call MakeSpacelessBufferIabbrev('rt',   'return HERE;')
" call MakeSpacelessBufferIabbrev('clog', 'console.log(HERE);')
" call MakeSpacelessBufferIabbrev('cerr', 'console.error(HERE);')
" call MakeSpacelessBufferIabbrev('pclog', 'console.log(JSON.stringify(HERE, null, 2));')
" call MakeSpacelessBufferIabbrev('dolog', 'do(console.log)')
" call MakeSpacelessBufferIabbrev('maplog', 'map(e => console.log(e) \|\| e)')
" call MakeSpacelessBufferIabbrev('thenlog', 'then(e => console.log(e) \|\| e)')

" " }}}
