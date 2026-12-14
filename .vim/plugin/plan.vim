augroup plan_projections
    au!
    autocmd User ProjectionistActivate call s:activate()
augroup END

let g:plan_roots = [
            \ ['.', 'plan.txt'],
            \ [expand('~/plan/private'), 'plan.txt'],
            \ [expand('~/plan/work'), 'plan.txt'],
            \ ]

function! s:activate() abort
    for [root, value] in projectionist#query('plan')
        if has_key(value, 'root_add')
            if has_key(value, 'extension')
                let extension = value.extension
            else
                let extension = 'plan.txt'
            endif
            let plan_root = root .. "/" .. value.root_add
            let pos = indexof(g:plan_roots, "v:val[0] == '".plan_root."'")
            if pos >= 0
                let g:plan_roots[pos][1] = extension
            else
                let g:plan_roots += [[plan_root, extension]]
            endif
        endif
    endfor
endfunction

" selection=-1: force a global reselection
" selection=0:  use existing global selection
" selection>0:  temporarily override selection with the specified one
function! s:today(selection) abort "{{{
    let l:old_plan_selection = get(g:, 'plan_selection', [])
    if a:selection == -1 || len(l:old_plan_selection) != 2
        let g:plan_selection = s:select(a:selection)
    elseif a:selection > 0
        let g:plan_selection = s:select()
    endif

    let [root, extension] = g:plan_selection

    if a:selection > 0
        let g:plan_selection = l:old_plan_selection
    endif
    return root.'/'.strftime('%Y-%m-%d').'.'.extension
endfunction " }}}

" Bang: forces a global reselection
" Count=0 or ++curwin arg: re-uses the current buffer
" Count>0: temporarily override selection by using the count value as selection
command! -bang -nargs=? -count=99999 -complete=custom,ListOpts
            \ PToday
            \ :execute ((<q-args> == '++curwin'|| <count>==0) ? 'edit' : '<mods> split')
            \ s:today("<bang>" == '!' ? -1 : <count> != 99999 ? <count> : 0)

" selection=-1: force a global reselection
" selection=0:  use existing global selection
" selection>0:  temporarily override selection with the specified one
function! s:toc(selection) abort "{{{
    let l:old_plan_selection = get(g:, 'plan_selection', [])
    if a:selection > 0
        let g:plan_selection = s:select(a:selection)
    elseif a:selection == -1 || len(l:old_plan_selection) != 2
        let g:plan_selection = s:select()
    endif

    let [root, extension] = g:plan_selection

    if a:selection > 0
        let g:plan_selection = l:old_plan_selection
    endif
    return root.'/toc.'.extension
endfunction " }}}

" Bang: forces a global reselection
" Count=0 or ++curwin arg: re-uses the current buffer
" Count>0: temporarily override selection by using the count value as selection
command! -bang -nargs=? -count=99999 -complete=custom,ListOpts
            \ PToc
            \ :execute ((<q-args> == '++curwin'|| <count>==0) ? 'edit' : '<mods> split')
            \ s:toc("<bang>" == '!' ? -1 : <count> != 99999 ? <count> : 0)

function! ListOpts(A, L, P) abort
    return '++curwin'
endfunction


" selection=-1: force a global reselection
" selection=0:  use existing global selection
" selection>0:  temporarily override selection with the specified one
function! s:dir(selection) abort "{{{
    let l:old_plan_selection = get(g:, 'plan_selection', [])
    if a:selection > 0
        let g:plan_selection = s:select(a:selection)
    elseif a:selection == -1 || len(l:old_plan_selection) != 2
        let g:plan_selection = s:select()
    endif

    let [root, extension] = g:plan_selection

    if a:selection > 0
        let g:plan_selection = l:old_plan_selection
    endif
    return root.'/'
endfunction " }}}

" Bang: forces a global reselection
" Count=0 or ++curwin arg: re-uses the current buffer
" Count>0: temporarily override selection by using the count value as selection
command! -bang -nargs=? -count=99999 -complete=custom,ListOpts
            \ PDir
            \ :execute ((<q-args> == '++curwin'|| <count>==0) ? 'edit' : '<mods> split')
            \ s:dir("<bang>" == '!' ? -1 : <count> != 99999 ? <count> : 0)
" Todos, Tasks, References {{{

function! s:Todos(force_select, ...) abort "{{{
    let old_grepprg = &l:grepprg
    let &l:grepprg = "plan-todos"
    let l:needle = a:1
    if empty(l:needle)
        let l:needle = "'.*'"
    else
        let l:needle = escape(l:needle, '@')
    endif
    if len(a:000) > 1
        execute "silent grep!" l:needle a:2 " | copen | redraw!"
    else
        if len(get(g:, 'plan_selection', [])) != 2 || a:force_select
            let g:plan_selection = s:select()
        endif
        let [root, extension] = g:plan_selection
        execute "silent grep!" l:needle root "-G" escape('.'..extension, '.')..'$' " | copen | redraw!"
    endif
    let &l:grepprg = old_grepprg
endfunction " }}}
command! -bang -nargs=? PTodos call s:Todos("<bang>" == '!', <q-args>)
command! -bang PTodosThis call s:Todos("<bang>" == '!', '', expand('%'))
command! -bang PTodosMe call s:Todos("<bang>" == '!', '@me\\b')

function! s:References(force_select, ...) abort "{{{
    let old_grepprg = &l:grepprg
    let &l:grepprg = "plan-references"
    let l:needle = a:1
    if empty(l:needle)
        let l:needle = "'" . expand("<cword>") . "'"
    endif
    if len(get(g:, 'plan_selection', [])) != 2 || a:force_select
        let g:plan_selection = s:select()
    endif
    let [root, extension] = g:plan_selection
    execute "silent grep!" l:needle root "-G" escape('.'..extension, '.')..'$'
    let &l:grepprg = old_grepprg
endfunction " }}}
command! -bang -nargs=? PGrep call s:References("<bang>" == '!', <q-args>) | copen | redraw!

function! s:CreateReferenceKey() abort "{{{
  let reg_save = @@

  let @@ = '#' . systemlist('rk -')[0]
  execute "normal A\<Space>\<Esc>p"

  let @@ = reg_save
endfunction " }}}
command! CreateReferenceKey call s:CreateReferenceKey()
nnoremap <leader>k :CreateReferenceKey<cr>

"}}}

function! s:AddTodayTag() abort "{{{
  let reg_save = @@

  let @@ = '@' . strftime('%Y-%m-%d')
  execute "normal A\<Space>\<Esc>p"

  let @@ = reg_save
endfunction " }}}
command! AddTodayTag call s:AddTodayTag()

" a:1: pre-selected choice (optional)
function! s:select(...) abort "{{{
    let choice = len(a:000) == 1 ? a:1 : 0
    if choice == 0
        let i = 0
        for [root, _] in g:plan_roots
            let i += 1
            echo i . ' ' . root
        endfor
        let choice = input('? ')
    endif

    for [root, extension] in g:plan_roots
        if choice == 1
            return [root, extension]
        else
            let choice -= 1
        endif
    endfor
endfunction " }}}
