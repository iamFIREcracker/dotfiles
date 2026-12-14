" Here we use setl ft, instead of setf, because we want to override the txt file type
au BufNewFile,BufRead *.plan.txt* setl ft=plan2
au BufNewFile,BufRead *.plan.md* setl ft=plan2
