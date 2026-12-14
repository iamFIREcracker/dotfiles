augroup JsxCommentstring
    autocmd!
    autocmd CursorMoved,CursorMovedI * call s:UpdateJsxCommentstring()
augroup END

function! s:UpdateJsxCommentstring()
    " Exit if not in a relevant filetype
    if index(['javascript', 'javascriptreact', 'typescript', 'typescriptreact'], &filetype) == -1
        return
    endif

    " Get the name of the syntax group under the cursor.
    " We use synIDtrans to get the final, unlinked group name.
    let l:syn_name = join(map(synstack(line('.'), col('.')), 'synIDattr(v:val, "name")'), " > ")

    " Check if the syntax name suggests a JSX/TSX context. This heuristic targets
    " common syntax group names like 'jsxRegion', 'jsxTag', or 'htmlTag'.
    if l:syn_name =~? 'jsx' || l:syn_name =~? 'tsx' || l:syn_name =~? 'Tag$'
        " This used to be { /* %s */ }, i.e., with a whitespace between the
        " brances and the slash; `prettier` would trim the whitespace though,
        " causing Vim not to realize when a line is already commented out or
        " not, resulting in it double commenting things out!
        setlocal commentstring={/*\ %s\ */}
    else
        setlocal commentstring=//\ %s
    endif
endfunction
