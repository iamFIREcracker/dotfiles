" Add support for _proper_ indentation for bulleted lists
" https://superuser.com/questions/99138/bulleted-lists-for-plain-text-documents-in-vim
setl formatlistpat=^\\s*[0-9*\\-]\\+[\\]:.)}\\t\ ]\\s*

" Let me edit quoted text like the good Lord wants
" c	Auto-wrap comments, and add the comment leader automatically
" r	Automatically add comment leader on enter
" o	Automatically add comment leader on o/O
" q	Allow formatting using gq
setl formatoptions+=croq
setl comments+=n:>

" Enable diff chunk folding -- https://github.com/tpope/vim-fugitive/issues/146
setl foldmethod=syntax
setl foldlevel=1

setl spell


nnoremap <buffer> <C-q> :call GitCommitFormatUserText()<CR>

function! GitCommitFormatUserText() abort
  " Save cursor & view
  let l:view = winsaveview()

  " Find the first line of the comment block
  let l:sep = search('^# Please enter the commit message', 'nw')
  if l:sep == 0
    let l:sep = search('^#', 'nw')
  endif

  " Decide last line of the commit message part
  if l:sep == 0
    let l:last = line('$')          " no comments? format whole buffer
  else
    let l:last = l:sep - 1          " up to the line before the comments
  endif

  " If there's anything to format, select it and gq it
  if l:last >= 1
    " 1G  -> first line
    " V   -> start Visual-line
    " {last}G -> go to last line of message
    " gq  -> format visual selection
    execute 'normal! 1GV' . l:last . 'Ggq'
  endif

  " Restore original cursor & scroll position
  call winrestview(l:view)
endfunction
