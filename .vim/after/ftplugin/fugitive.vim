setl textwidth=0

" Open a command prompt with the file under the cursor.
nnoremap ! :! <C-R><C-F><Home><Right>
nnoremap cmp :Git merge @{push}<Space>
nnoremap cmu :Git merge @{upstream}<Space>

" Prepopulates: :Git rebase --onto <CURSOR_HERE> <COMMIT_UNDER_CURSOR>^
" https://docs.magit.vc/magit/Rebasing.html
" Note:
"  - C-Left to get past the commit ID
"  - Left to put a space in between
nnoremap rS :Git rebase --onto <Space><C-R>=expand("<cword>")<CR>^<C-Left><Left>
