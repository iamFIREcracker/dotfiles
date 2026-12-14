" Enable diff chunk folding -- https://github.com/tpope/vim-fugitive/issues/1714#issuecomment-806841493
setl foldmethod=syntax

" Hide trailing whitespaces from `git push` output window
setl nolist

" Hide the textwidth marker from `git push` output window
setl textwidth=0

nnoremap <buffer> gq :bdelete<CR>

" Launching git-commit-prompt will leave the cursor in a weird state.
" Here we quickly enter/leave INSERT mode to fix that.
xnoremap <buffer> [4~ :w !git-commit-prompt<CR>a<Esc>
nnoremap <buffer> [4~ :call Saveview()<CR>ggVG:w !git-commit-prompt<cr>:call Restoreview()<CR>a<Esc>

