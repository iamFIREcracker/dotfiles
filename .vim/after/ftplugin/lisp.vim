function! HighlightLispRepl() abort " {{{
    syn match replPrompt /\v^\[([a-z A-Z])+\] [-._a-zA-Z0-9]+\>/
    syn match replComment /\v^;.*/

    hi def link replResult Debug
    hi def link replComment Comment
endfunction "}}}

function! InitializeLispRepl() abort "{{{
    call HighlightLispRepl()
endfunction "}}}

function! LispCurrentWindowPlusVlimeOnes() abort " {{{
    let focused_win = win_getid()

    for tab in gettabinfo()
        for win in tab.windows
            if win != focused_win
                let bufname = bufname(winbufnr(win))

                if (bufname !~? 'bash.*-vlime') && (bufname !~? 'vlime | repl')
                    let winnr = win_id2win(win)
                    execute winnr . 'close'
                endif
            endif
        endfor
    endfor
endfunction " }}}

function! SetupLispProjectMappings() abort " {{{
endfunction " }}}

function! OpenLispReplSBCL() abort "{{{
    Start -title=REPL "sbcl-vlime"
    " call term_start("sbcl-vlime", {
    "     \ "term_finish": "close",
    "     \ "vertical": 1
    " \ })
    " call InitializeLispRepl()
    call SetupLispProjectMappings()
endfunction "}}}

function! OpenLispReplPrompt() abort "{{{
    Start! -title=REPL input("? ")
    " call term_start("bash -c " . input("? "), {
    "     \ "term_finish": "close",
    "     \ "vertical": 1
    " \ })
    " call InitializeLispRepl()
    call SetupLispProjectMappings()
endfunction "}}}

function! MotionToSelectTopLevelLispForm() abort " {{{
    return 'vaF'
endfunction "}}}

function! SelectToplevelLispFormAndSendToVlimeREPL() abort "{{{
    let view = winsaveview()
    let reg_save = @@
    let motion = MotionToSelectTopLevelLispForm()

    execute "normal " . motion . "y"
    call vlime#plugin#SendToREPL(@@)

    let @@ = reg_save
    call winrestview(view)
endfunction "}}}

function! SelectToplevelLispFormAndSendToTerminal() abort "{{{
    let view = winsaveview()
    let reg_save = @@
    let motion = MotionToSelectTopLevelLispForm()

    execute "normal " . motion . "y"
    call SendToTerminal(@@)

    let @@ = reg_save
    call winrestview(view)
endfunction "}}}

function! IndentToplevelLispForm() abort "{{{
    let view = winsaveview()
    let cursor = getpos('.')

    let reg_save = @@
    let motion = MotionToSelectTopLevelLispForm()

    execute "normal " . motion . "="

    let @@ = reg_save

    call setpos('.', cursor)
    call winrestview(view)
endfunction "}}}

function! QuickprojectMakePrompt() abort "{{{
    let l:path = getcwd()
    let l:guessed_name = split(l:path, '/')[-1]
    let l:name = input("? ", guessed_name)

    call vlime#plugin#SendToREPL("(quickproject:make-project #p\"" . l:path . "\" :name \"" . l:name . "\")\n")
endfunction " }}}

function! PickASDFSystem() abort "{{{
    let systems = split(system("asdf-system-picker"))
    if len(systems) == 0
        echom "Could not find any system to load..."
        return
    elseif len(systems) > 1
        echom "Found too many systems to load..."
        return
    endif

    return systems[0]
endfunction " }}}

function! QuickloadLispSystem() abort "{{{
    let system = PickASDFSystem()
    if system != ""
        call vlime#plugin#SendToREPL("(ql:quickload :" . system . ")")
    endif
endfunction " }}}

function! QuickloadLispPrompt() abort "{{{
    call vlime#plugin#SendToREPL("(ql:quickload :" . input("? ") . ")\n")
endfunction " }}}

function! TestLispSystem() abort "{{{
    let system = PickASDFSystem()
    if system != ""
        call vlime#plugin#SendToREPL("(asdf:test-system :" . system . ")")
    endif
endfunction " }}}

function! TestLispPrompt() abort "{{{
    call vlime#plugin#SendToREPL("(asdf:test-system :" . input("? ") . ")\n")
endfunction " }}}


function! s:calc_indent_lvl(lnum) abort " {{{
    " Get the content of the current buffer
    "
    " Note: `lispindent` would not try to indent _empty_ lines (i.e. lines
    " containing whitespace only), so if the current line happens to be
    " _empty_, we replace it with something else (i.e. something that hopefully
    " would not break the syntax)
    let l:buff_lines = getline(1, '$')
    if l:buff_lines[a:lnum - 1] !~ '\v\S'
      let l:buff_lines[a:lnum - 1] = ';lispindent-was-here'
    endif
    let l:buff = join(l:buff_lines, "\n")
    let l:buff_indented = systemlist(&equalprg, buff)
    let l:indented_line = l:buff_indented[a:lnum - 1]

    " Return the position of the first non-whitespace character
    let l:level = 0
    while l:indented_line[l:level] == ' '
      let l:level += 1
    endwhile
    return l:level
endfunction " }}}
setlocal nolisp
setlocal equalprg=cl-indentify
setlocal indentexpr=<sid>calc_indent_lvl(v:lnum)

setlocal iskeyword+=!,?,%,-
" Stop on package qualifier
setlocal iskeyword-=:
" add ] for reader macro
" setlocal iskeyword+=]
" allow periods
setlocal iskeyword+=.
setlocal suffixesadd+=.lisp
setlocal foldmethod=marker

" Add support for _proper_ indentation for bulleted lists
" https://superuser.com/questions/99138/bulleted-lists-for-plain-text-documents-in-vim
setl formatlistpat=^\\s*[0-9*\\-]\\+[\\]:.)}\\t\ ]\\s*

" Vlime supports fuzzy finding, meaning you can type "mvb", trigger the
" completion, and among the suggestions, you are expected to find
" "[m]ultiple-[v]alue-[b]ind"
"
" That does not play well with `longest`, as it might end up swallowing
" everything you typed so far.
"
" For example, imagine the user had typed "make", and these were some of the
" suggestions:
"
" - [make]-list
" - sy[m]bol-p[ak]ag[e]
"
" If `longest` was on, and given that make-list and symbol-package do not share
" a common prefix, Vim would end up deleting everything that you had already
" typed.
"
" That's annoying...hence when fuzzy search is on (like in this case), then we
" make sure `longest` is disabled.
"
setlocal completeopt-=longest

" Fix windows:
" - <c-w>j: select window below -- Vlime Connection
" - <c-w>J: move it to the far bottom (and expand horizontally)
" - <c-w>k: select window above --  the actual lisp buffer
" - <c-w>H: move it to the far right (and expand vertically)
nnoremap <buffer> <localleader>W <c-w>j<c-w>J<c-w>k<c-w>H

let b:match_skip = 's:comment\|string\|escape\|symbol'

setl matchpairs=(:),[:]
let b:delimitMate_quotes = "\""
let b:stt_substitute_eol_with = '@@'

" Sometimes I create a Javascript buffer starting from a .plan one (via
" :NarrowRegion); the problem with that though, is that I have a custom `gq`
" mapping defined for plan files, a mapping which I don't want to use while
" editing javascript files.
"
" Hence we nuke it!
silent! unmap <buffer> gq

inoremap <buffer> <expr> <c-n> pumvisible() ? "\<c-n>" : "\<c-x>\<c-o>"

nnoremap <buffer> <silent> <localleader>o :call OpenLispReplSBCL()<cr>
nnoremap <buffer> <silent> <localleader>O :call OpenLispReplPrompt()<cr>
nnoremap <buffer> <silent> <localleader>n :call QuickprojectMakePrompt()<cr>
nnoremap <buffer> <silent> <localleader>q :call QuickloadLispSystem()<cr>
nnoremap <buffer> <silent> <localleader>Q :call QuickloadLispPrompt()<cr>
" nnoremap <buffer> <silent> <localleader>t :call TestLispSystem()<cr>
" nnoremap <buffer> <silent> <localleader>T :call TestLispPrompt()<cr>
nnoremap <buffer> <silent> <C-Q> :call IndentToplevelLispForm()<cr>
nnoremap <buffer> <silent> == :call IndentToplevelLispForm()<cr>
" nnoremap <buffer> <silent> g<C-J> :<C-U>call SelectToplevelLispFormAndSendToTerminal()<CR>
" xnoremap <buffer> <silent> g<C-J> :<C-U>call SendSelectionToTerminal(visualmode())<cr>
nmap <buffer> <silent> cpp :let eval_view = winsaveview()<CR>vaf:<C-U>call SaveSelectedLispExpression(visualmode(), v:count)<CR>:call winrestview(eval_view)<CR>
nmap <buffer> <silent> K <localleader>ddo
nnoremap <buffer> <silent> <C-]> :call vlime#plugin#FindDefinition(vlime#ui#CurAtom())<CR>
nnoremap <buffer> <silent> <leader>* :call vlime#plugin#XRefSymbol("CALLS", vlime#ui#CurAtom())<CR>
nnoremap <buffer> <silent> <C-S> :call vlime#plugin#SendToREPL()<CR>
nnoremap <buffer> <C-W>o :call LispCurrentWindowPlusVlimeOnes()<cr>
nnoremap <buffer> <C-W>O :call LispCurrentWindowPlusVlimeOnes()<cr>
nnoremap <buffer> <C-W><C-O> :call LispCurrentWindowPlusVlimeOnes()<cr>

" augroup vlime_hilight_curr_expr_vlime_is_not_good_enough_at_skipping_regions {{{
"     autocmd!

"     hi link LispCurrExpr MatchParen
"     if empty(prop_type_get('lisp_curr_expr'))
"         call prop_type_add('lisp_curr_expr', {'highlight': 'LispCurrExpr'})
"     endif

"     function! s:HilightCurrExpr() abort
"         call prop_remove({'type': 'lisp_curr_expr', 'all': v:true})

"         " TODO: if inside a string, get past it
"         " TODO: use sexp af instead
"         let expr = vlime#ui#CurExpr(1)
"         if expr[0] == '' || expr[1][0] == 0
"             return
"         endif

"         let [line1, col1] = expr[1]
"         let [line2, col2] = expr[2]
"         let l:options = {
"                     \   'type': 'lisp_curr_expr',
"                     \   'end_lnum': line2,
"                     \   'end_col': col2 + 1,
"                     \ }
"         call prop_add(line1, col1, l:options)
"     endfunction

"     autocmd CursorMoved,CursorMovedI <buffer> call s:HilightCurrExpr()
" augroup end }}}
" augroup vlime_hilight_curr_expr_sexp_but_fucks_with_jump_list {{{
"     autocmd!

"     hi link LispCurrExpr MatchParen
"     if empty(prop_type_get('lisp_curr_expr'))
"         call prop_type_add('lisp_curr_expr', {'highlight': 'LispCurrExpr'})
"     endif

"     function! s:HilightCurrExpr() abort
"         call prop_remove({'type': 'lisp_curr_expr', 'all': v:true})

"         " Bail out if not insert or normal mode -- sexp works by _selecting_
"         " the surrounded form, and we don want that selection to override
"         " the user one (hence...the skipping part)
"         if index(['i', 'n'], mode()) < 0
"             return
"         endif

"         " Bail out if empty top level line
"         " ...or of inside a comment
"         " ...or if inside excluded region
"         let stack = synstack(line('.'), col('.'))
"         if !len(stack) ||
"                     \ (synIDattr(get(stack, -1, ''), 'name') =~? 'comment') ||
"                     \ (synIDattr(get(stack, -2, ''), 'name') =~? 'comment') ||
"                     \ (synIDattr(get(stack, -1, ''), 'name') =~? 'lispExcludedContentStart')
"             return
"         endif

"         try
"             let view = winsaveview()
"             " This seems to fuck up with the jump list real bad:
"             " - sexp internally sets selection markers to figure out where to
"             "   move next
"             " - winrestview moves the cursor back, but leave some garbage in
"             "   the jump list
"             " - if you then try to go back, this function will be invoked
"             "   again, adding a new entry inside the jumplist, and fucking
"             "   things up even more...
"             execute "normal vaf\<Esc>"

"             let [line1, col1] = [line("'<"), col("'<")]
"             let [line2, col2] = [line("'>"), col("'>")]
"         finally
"             call winrestview(view)
"         endtry

"         let l:options = {
"                     \   'type': 'lisp_curr_expr',
"                     \   'end_lnum': line2,
"                     \   'end_col': col2 + 1,
"                     \ }
"         call prop_add(line1, col1, l:options)
"     endfunction

"     autocmd CursorMoved <buffer> call s:HilightCurrExpr()
"     autocmd CursorMovedI <buffer> call s:HilightCurrExpr()
" augroup end }}}
augroup vlime_hilight_curr_expr " {{{
    autocmd!

    " if empty(prop_type_get('lisp_curr_expr'))
    "     call prop_type_add('lisp_curr_expr', {'highlight': 'LispCurrExpr'})
    " endif

    " let s:opening_bracket = '\v\(|\[|\{'
    " let s:closing_bracket = '\v\)|\]|\}'
    " let s:string_region = '\vstring|regex|pattern'
    " let s:ignored_region = s:string_region . '|comment|character|escape|symbol'
    " let s:match_ignored_region_fn = 's:syntax_match(s:ignored_region, line("."), col("."))'


    " if exists('*synstack')
    "     function! s:syntax_match(pat, line, col)
    "         let stack = synstack(a:line, a:col)
    "         return (synIDattr(get(stack, -1, ''), 'name') =~? a:pat) ||
    "              \ (synIDattr(get(stack, -2, ''), 'name') =~? a:pat)
    "     endfunction
    " else
    "     function! s:syntax_match(pat, line, col)
    "         return synIDattr(synID(a:line, a:col, 0), 'name') =~? a:pat
    "     endfunction
    " endif

    " function! s:nearest_bracket(closing, ...)
    "     let flags = a:closing ? 'nW' : 'bnW'
    "     let stopline = g:sexp_maxlines > 0
    "                    \ ? max([1, line('.') + ((a:closing ? 1 : -1) * g:sexp_maxlines)])
    "                    \ : 0
    "     let open = a:0 ? a:1 : s:opening_bracket
    "     let close = a:0 ? a:2 : s:closing_bracket
    "     let [line, col] = searchpairpos(open, '', close, flags, s:match_ignored_region_fn, stopline)
    "     return line > 0 ? [0, line, col, 0] : [0, 0, 0, 0]
    " endfunction

    " function! s:HilightCurrExpr() abort
    "     call s:UnhilightCurrExpr()

    "     " Bail out if not insert or normal mode -- sexp works by _selecting_
    "     " the surrounded form, and we don want that selection to override
    "     " the user one (hence...the skipping part)
    "     if index(['i', 'n'], mode()) < 0
    "         return
    "     endif

    "     " Bail out if empty top level line
    "     " ...or of inside a comment
    "     " ...or if inside excluded region
    "     let stack = synstack(line('.'), col('.'))
    "     if !len(stack) ||
    "                 \ (synIDattr(get(stack, -1, ''), 'name') =~? 'comment') ||
    "                 \ (synIDattr(get(stack, -2, ''), 'name') =~? 'comment') ||
    "                 \ (synIDattr(get(stack, -1, ''), 'name') =~? 'lispExcludedContentStart')
    "         return
    "     endif

    "     " XXX not working with square brackets... don't know why
    "     if stridx("([", getline('.')[col('.') - 1]) >= 0
    "         let line1 = line('.')
    "         let col1 = col('.')
    "     else
    "         let pos1 = s:nearest_bracket(0)
    "         if pos1[1] == 0
    "             return
    "         endif
    "         let line1 = pos1[1]
    "         let col1 = pos1[2]
    "     endif


    "     " XXX not working with square brackets... don't know why
    "     if stridx(")]", getline('.')[col('.') - 1]) >= 0
    "         let line2 = line('.')
    "         let col2 = col('.')
    "     else
    "         let pos2 = s:nearest_bracket(1)
    "         if pos2[1] == 0
    "             return
    "         endif
    "         let line2 = pos2[1]
    "         let col2 = pos2[2]
    "     endif

    "     let l:options = {
    "                 \   'type': 'lisp_curr_expr',
    "                 \   'end_lnum': line2,
    "                 \   'end_col': col2 + 1,
    "                 \ }
    "     call prop_add(line1, col1, l:options)
    " endfunction

    " function! s:UnhilightCurrExpr() abort
    "     call prop_remove({'type': 'lisp_curr_expr', 'all': v:true})
    " endfunction

    " autocmd WinLeave * if &ft == 'lisp' | call s:UnhilightCurrExpr() | endif
    " autocmd WinEnter * if &ft == 'lisp' | call s:HilightCurrExpr() | endif
    " autocmd CursorMoved <buffer> call s:HilightCurrExpr()
    " autocmd CursorMovedI <buffer> call s:HilightCurrExpr()
augroup end " }}}

xnoremap <buffer> <silent> <Enter> :<C-U>call SaveSelectedLispExpression(visualmode(), v:count)<CR>
nnoremap <buffer> <silent> <Enter> :<C-U>call EvalSavedLispExpression()<CR>

if !exists('g:lisp_saved_expressions')
    let g:lisp_saved_expressions = [v:null, v:null, v:null, v:null, v:null]
endif

function! SaveSelectedLispExpression(type, index) abort " {{{
    let expr = GetCurrentSelection(a:type)
    if a:index == 0
        call vlime#plugin#SendToREPL(expr)
    elseif a:index < 1 || a:index > len(g:lisp_saved_expressions)
        echoerr "v:count should be between 1 and" len(g:lisp_saved_expressions) "but was" v:count
        return
    endif
    let g:lisp_saved_expressions[a:index] = {
                \ "package": b:vlime_conn.GetCurrentPackage()[0],
                \ "expr": expr }
endfunction " }}}

function! EvalSavedLispExpression() abort " {{{
    if v:count == 0
        call SelectToplevelLispFormAndSendToVlimeREPL()
        return
    elseif v:count < 1 || v:count > len(g:lisp_saved_expressions)
        echoerr "v:count should be between 1 and" len(g:lisp_saved_expressions) "but was" v:count
        return
    elseif empty(g:lisp_saved_expressions[v:count])
        echoerr "No expression previously saved at position" v:count
        return
    endif
    let package = g:lisp_saved_expressions[v:count].package
    let expr = g:lisp_saved_expressions[v:count].expr
    call b:vlime_conn.WithPackage(package, { -> vlime#plugin#SendToREPL(expr)})
endfunction " }}}
