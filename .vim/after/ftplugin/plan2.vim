runtime! ftplugin/plan.vim

setlocal suffixesadd+=.plan.txt

" Soft wrap
setl wrap
setl breakindent
setl breakindentopt+=shift:1

setl ts=8 sts=4 sw=4

let b:delimitMate_nesting_quotes = ['`']

nnoremap <buffer> <leader>A :PGrep<Space>
nnoremap <buffer> <leader>* :PGrep <C-R><C-W><CR>

" Code block editing (via NarrowRegion) {{{

nnoremap ge :call <SID>NarrowRegionSurroundingCodeBlock()<CR>
" XXX the following conflicts with increment / decrement
" nnoremap <C-X><C-E> :call <SID>NarrowRegionSurroundingCodeBlock()<CR>
inoremap <C-X><C-E> <ESC>:call <SID>NarrowRegionSurroundingCodeBlock()<CR>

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
      let line1 = search('\v```', 'nWb') + 1
      let line2 = search('\v```', 'nW') - 1

      if line1 > line2
        echom "Code block not found!"
      else
        execute ':' . line1 . ',' . line2 . 'NarrowRegion'
      endif
    endfunction " }}}
endif

let b:nrrw_aucmd_create = ":PLResetBuffer"
if exists('b:nrrw_aucmd_writepost')
    unlet b:nrrw_aucmd_writepost
endif
if exists('b:nrrw_aucmd_close')
    unlet b:nrrw_aucmd_close
endif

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

        let filename_with_ext = expand('%') . '.mermaid'
        execute "file" filename_with_ext
        filetype detect

        " NRNoSyncOnWrite
        " au BufWritePost <buffer> :WidenRegion
    endfunc
    call timer_start(200, 'DoIt')
endfunction " }}}

" command! -range -bar PLIndent call s:indent(<line1>,<line2>)
" command! -range -bar PLUnindent call s:unindent(<line1>,<line2>)

" function s:indent(lnum1, lnum2) abort " {{{
"   for lnum in range(a:lnum1, a:lnum2)
"     let line = getline(lnum)
"     if line != ''
"         call setline(lnum, '    ' . line)
"     endif
"   endfor
" endfunction " }}}
" function s:unindent(lnum1, lnum2) abort " {{{
"   for lnum in range(a:lnum1, a:lnum2)
"     let line = getline(lnum)
"     if line != ''
"       call setline(lnum, line[4:])
"     endif
"   endfor
" endfunction " }}}

" }}}
" Folding {{{
setlocal foldmethod=expr foldexpr=GetPlanFold(v:lnum)

function! GetPlanFold(lnum)
    let line = getline(a:lnum)
    if line[0] == ' '
        let fold = 1
        let i = 0
        while line[i] == ' '
            let i += 1
            let fold += 1
        endwhile
        return '>' . fold
    endif

    let syn_stack = synstack(a:lnum, 1)
    if len(syn_stack)
        if synIDattr(syn_stack[0], 'name') == 'planEntryCodeBlock'
            return -1
        endif
    endif
    return '>1'
endfunction

" }}}
