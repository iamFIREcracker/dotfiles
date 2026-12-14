setlocal suffixesadd+=.plan

" I use dashes for bullet lists, but the default configuration is not quite
" all right.
"
" Imagine I have the following (the cursor is placed where the | is):
"
"   - First item|
"
" When I press <Enter>, I get:
"
"   - First item
"     |
"
" While instead I wanted to create a new item in the list.
"
" This is mostly fault of the default configuration, that ships with `fb:-`
" stuffed inside &comments -- this basically tells Vim to indent the next
" line, but not to add a leading dash (which kind of makes sense, if &wrap
" was enabled (read more at `:h format-comments`))
"
" Anyway, let's remove this default, and add a new one that would add the
" leading dash to the line:
"
"   - First item
"   - |
"
setlocal comments-=fb:-
setlocal comments+=b:-

" Another annoying thing, which is happening by default
"
"   > Some quoted text|
"
" When I press <Enter>, I get:
"
"   > Some quoted text
"   > |
"
" What I want instead -- most of the times at least -- is to break out of
" the quoted area.
"
" This is happening because &comments contains 'n:>' by default
" (read `:help format-comments` for additional info)
" setlocal comments-=n:>

" Make sure @ is included in the current keyword -- quite handy when working
" with tags (read `:help isfname` for additional info)
setlocal iskeyword-=@-@
setlocal iskeyword+=-

setlocal isfname-=#

setlocal spell

setlocal synmaxcol=0
setlocal wrap textwidth=0

nnoremap <buffer> <localleader>cc :STTConnect
nnoremap <buffer> <localleader>cd :STTDisconnect
nnoremap <buffer> <C-J> :<C-U>call SelectAndSendToTerminal('vv')<cr>
xnoremap <buffer> <C-J> :<C-U>call SendSelectionToTerminal(visualmode())<cr>
nmap <buffer> [[ zk
nmap <buffer> ]] zj

nnoremap <buffer> [I :execute 'lgrep! "' . expand('<cword>') . '" %'<cr>:lopen<cr>:redraw!<cr>

" Launching plan-copy-rtf will leave the cursor in a weird state.
" Here we quickly enter/leave INSERT mode to fix that.
xnoremap <buffer> [4~ :w !plan-copy-rtf<CR>a<Esc>
nnoremap <buffer> [4~ :call Saveview()<CR>ggVG:w !plan-copy-rtf<cr>:call Restoreview()<CR>a<Esc>

" Creating new entries {{{

function! s:CreateNewPlanEntry() abort "{{{
    let l:last_ai=&autoindent
    let l:plan_title=strftime('%Y-%m-%d')
    let l:entry_exists=search('# ' . plan_title, 'n')
    setlocal noautoindent

    if l:entry_exists == 0
        " Go to the end of the file, and add a new line
        " Create additional empty line
        " Create the damn entry
        execute "normal! Go\<cr># " . plan_title
    else
        " Go to the end of the file, and add a new line
        " Create additional empty line
        " Create the separator
        execute "normal! Go\<cr>---\<cr>"
    endif

    let &l:autoindent=l:last_ai
endfunction "}}}
" XXX change the following to create it at the end of the folowing day entry
nnoremap <buffer> <localleader>n :call <SID>CreateNewPlanEntry()<cr>o<C-G>u
" XXX ,N to add a note at the end of the file, not the current day entry

" }}}
" Quote/Unquote {{{

function! s:quote(lnum1, lnum2) abort
  for lnum in range(a:lnum1, a:lnum2)
    let line = getline(lnum)
    if line[0] == '>' || line == ''
      let line = '>' . line
    else
      let line = '> ' . line
    endif
    call setline(lnum,line)
  endfor
endfunction
" TODO restore the position after the _change_
command! -range -bar PlQuote call s:quote(<line1>,<line2>)
xnoremap <buffer> <silent> <Plug>PlQuote :<C-U>call <SID>quote(line("'<"), line("'>"))<CR>
"            \ :silent! call repeat#set("\<Plug>PlQuote", v:count)<CR>
nmap <buffer> gcc V<Plug>PlQuote
xmap <buffer> gcc <Plug>PlQuote

function! s:unquote(lnum1, lnum2) abort
  for lnum in range(a:lnum1, a:lnum2)
    let line = getline(lnum)
    if line[0] == '>'
      if line[0:1] == '> '
        let line = line[2:]
      else
        let line = line[1:]
      endif
    endif
    call setline(lnum,line)
  endfor
endfunction
" TODO restore the position after the _change_
command! -range -bar PlUnuote call s:unquote(<line1>,<line2>)
xnoremap <buffer> <silent> <Plug>PlUnquote :<C-U>call <SID>unquote(line("'<"), line("'>"))<CR>
"            \ :silent! call repeat#set("\<Plug>PlUnquote", v:count)<CR>
nmap <buffer> gcu V<Plug>PlUnquote
xmap <buffer> gcu <Plug>PlUnquote

" }}}
" Marking items as done {{{

function! s:MarkAs(type) abort "{{{
    execute "normal! ^s" . a:type
    if getline('.') =~ '^\s*[+~] @[ABC]'
        normal! 2W
    else
        normal! W
    endif
    execute "normal! i@" . strftime('%Y-%m-%d') . " "
endfunction " }}}

nnoremap <buffer> g+ :call <SID>MarkAs('+')<CR>
nnoremap <buffer> g~ :call <SID>MarkAs('~')<CR>

" }}}
" Quickly convert selection to list {{{

function! s:listify(lnum1, lnum2) abort
  for lnum in range(a:lnum1, a:lnum2)
    let line = getline(lnum)
    if line[0] == '-' || line == ''
      let line = '-' . line
    else
      let line = '- ' . line
    endif
    call setline(lnum,line)
  endfor
endfunction
" TODO restore the position after the _change_
command! -range -bar PlListify call s:listify(<line1>,<line2>)
xnoremap <buffer> <silent> <Plug>PlListify :<C-U>call <SID>listify(line("'<"), line("'>"))<CR>
"            \ :silent! call repeat#set("\<Plug>PlListify", v:count)<CR>
nmap <buffer> g- V<Plug>PlListify
xmap <buffer> g- <Plug>PlListify

" }}}
" Code block editing (via NarrowRegion) {{{

nnoremap <buffer> ge :call <SID>NarrowRegionSurroundingCodeBlock()<CR>
" XXX the following conflicts with increment / decrement
" nnoremap <C-X><C-E> :call <SID>NarrowRegionSurroundingCodeBlock()<CR>
inoremap <buffer> <C-X><C-E> <ESC>:call <SID>NarrowRegionSurroundingCodeBlock()<CR>

" We are calling `NarrowRegion` from inside
" `s:NarrowRegionSurroundingCodeBlock`, which is going to trigger the
" creation of a new buffer having:
"
" - the selected area set as its content
" - filetype equal to the filetype of the buffer where the the narrowed region
"   was creatd from (i.e. the current plan file)
"
" At this point, the `plan` ftplugin script will be sourced
" again but it would error out when trying to redefine
" `s:NarrowRegionSurroundingCodeBlock`...because the function is still
" running!
"
" We could move the function definition inside an autoload script, but I would
" rather keep the definition of the function and its usage in the same file,
" so I we are going to guard the function definition with `exists()`!
"
" https://stackoverflow.com/questions/22633115/why-do-i-get-e127-from-this-vimscript
if !exists('*s:NarrowRegionSurroundingCodeBlock')
    function! s:NarrowRegionSurroundingCodeBlock() abort " {{{
      let line1 = search('\v^\S', 'nWb')
      let line2 = search('\v^\S', 'nW')

      " Skip empty lines _above_ the code block
      if line1 > 0
          let line1 += 1
          while getline(line1) == ''
              let line1 += 1
          endwhile
      endif
      " Skip empty lines _below_ the code block
      if line2 > 0
          let line2 -= 1
          while getline(line2) == ''
              let line2 -= 1
          endwhile
      endif
      " Deal with edge-cases: code block as first / last element of the
      " plan file.
      if line1 == 0 && line2 > 0
          let line1 = 1
      elseif line1 > 0 && line2 == 0
          let line2 = line('$')
      endif

      if line1 > line2
        echom "Code block not found!"
      else
        execute ':' . line1 . ',' . line2 . 'NarrowRegion'
      endif
    endfunction " }}}
endif

let b:nrrw_aucmd_create = "%PLUnindent | :PLResetBuffer"
" let b:nrrw_aucmd_writepost = "Neomake"
let b:nrrw_aucmd_close = "%PLIndent"

command! PLResetBuffer call s:reset_buffer()

function! s:reset_buffer() abort " {{{
    func DoIt(timer)
        setlocal nomodified " Ignore changes triggered by :PLUnindent

        " .plan filetype specific resets
        setlocal nospell ft=
        set foldmethod=manual
        set foldexpr= " XXX this should not be required, but NrrwRng seems to be
                      " resetting &foldmethod to its previous value, which is `expr`, causing
                      " folds to be recreated again
        try
            normal! zE
        catch /E490/
            " Do nothing...
        endtry

        try
            " NrrwRng is remapping <leader><space>, but we don't need that
            nunmap <buffer> <leader><space>
        catch /E31/
            "Do nothing...
        endtry

        let filename_with_ext = expand('%') . '.js'
        execute "file" filename_with_ext
        filetype detect

        " NRNoSyncOnWrite
        " au BufWritePost <buffer> :WidenRegion
    endfunc
    call timer_start(200, 'DoIt')
endfunction " }}}

command! -range -bar PLIndent call s:indent(<line1>,<line2>)
command! -range -bar PLUnindent call s:unindent(<line1>,<line2>)

function s:indent(lnum1, lnum2) abort " {{{
  for lnum in range(a:lnum1, a:lnum2)
    let line = getline(lnum)
    if line != ''
        call setline(lnum, '    ' . line)
    endif
  endfor
endfunction " }}}
function s:unindent(lnum1, lnum2) abort " {{{
  for lnum in range(a:lnum1, a:lnum2)
    let line = getline(lnum)
    if line != ''
      call setline(lnum, line[4:])
    endif
  endfor
endfunction " }}}

" }}}
" Folding {{{
setlocal foldmethod=expr foldexpr=GetPlanFold(v:lnum)

function! GetPlanFold(lnum)
    if getline(a:lnum) =~? '\v^\s*$'
        return '-1'
    endif

    let this_indent = IndentLevel(a:lnum)
    let next_indent = IndentLevel(NextNonBlankLine(a:lnum))

    if next_indent == this_indent
        return this_indent
    elseif next_indent < this_indent
        return this_indent
    elseif next_indent > this_indent
        return '>' . next_indent
    endif
endfunction

function! IndentLevel(lnum)
    if getline(a:lnum) =~? '\v^\# [0-9]{4}'
        return 0
    endif
    if getline(a:lnum) =~? '\v^---$'
        return 1
    endif
    return 2
endfunction

function! NextNonBlankLine(lnum)
    let numlines = line('$')
    let current = a:lnum + 1

    while current <= numlines
        if getline(current) =~? '\v\S'
            return current
        endif

        let current += 1
    endwhile

    return -2
endfunction

" }}}
