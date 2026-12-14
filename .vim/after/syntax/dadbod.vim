if exists("b:current_syntax")
    finish
endif

runtime! syntax/sql.vim
let b:current_syntax = 'dadbod'

