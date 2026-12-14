let b:stt_trailing_new_lines = 2

setlocal define=^\s*\\(def\\\\|class\\)

" Jesus tapdancing Christ, built-in Python syntax, you couldn't let me
" override this in a normal way, could you?
if exists("python_space_error_highlight") | unlet python_space_error_highlight | endif

let b:delimitMate_nesting_quotes = ['"']

nnoremap <buffer> <localleader>cc :STTConnect
nnoremap <buffer> <localleader>cd :STTDisconnect
nnoremap <buffer> <C-M> :<C-U>call SelectAndSendToTerminal('vap')<cr>
xnoremap <buffer> <C-M> :<C-U>call SendSelectionToTerminal(visualmode())<cr>

function! OpenPythonRepl() abort "{{{
    call term_start("bash -c python3-rlwrap", {
                \ "term_finish": "close",
                \ "vertical": 1
                \ })
endfunction "}}}
nnoremap <buffer> <localleader>o :call OpenPythonRepl()<cr>

" Abbreviations {{{

call MakeSpacelessBufferIabbrev('rt', 'return ')

" }}}
