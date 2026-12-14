" Default syntax file can be found at: $VIMRUNTIME/syntax/lisp.vim

" Don't want standard functions to be hilighted differently,
" especially when found inside test/examples forms
syn clear lispFunc

" syn region lispString1 start="\z(\~\{3,\}\)" end="\z1\ze" keepend

" syntax match lispKeywordSymbol /\v<:\w*/ containedin=lispSymbol
" highlight link lispKeywordSymbol Constant

" syntax match lispScratchMarker /\v\#;.*/ containedin=lispEscapeChar
syntax region lispScratchMarker start="#;" end="\%$" containedin=lispEscapeChar contains=@Spell
highlight link lispScratchMarker lispComment


" lispEscapeSpecial which is defined inside $RUNTIME, ends up matching
" escape chars first, so to tell Vim to to still process our lispEscapeChar
" definition, we have to add a `containedin=lispEscapeSpecial`
" https://stackoverflow.com/a/27687580
" Note: the extra \] is so that expressions like: [find _ values :key #'name]
" are processed just fine
syntax match lispEscapeChar /\v\#[^ ()|\]]+/ containedin=lispEscapeSpecial
highlight link lispEscapeChar lispString
syntax cluster lispBaseListCluster add=lispEscapeChar


" [ / LAMBDA reader macro support
" Original: syn match lispAtom		"'[^ \t()]\+"			contains=lispAtomMark
syn match lispAtom		"'[^ \t()\]]\+"			contains=lispAtomMark
" Original: syn match lispSymbol	contained	![^()'`,"; \t]\+!
syn match lispSymbol	contained	![^()'`,";\[] \t]\+! contains=ErrorMsg
syn region lispBRList		matchgroup=lispParen start="\["   skip="|.\{-}|"		matchgroup=lispParen end="]"	contains=@lispListCluster

" 3am tests {{{

" This is to match the TEST form
syntax region lisp3amTest
            \ matchgroup=lisp3amTestOpenParen
            \ start="(test "
            \ skip="|.\{-}|"
            \ matchgroup=lisp3amTestCloseParen
            \ end=")"
            \ contains=@lispAtomCluster,lisp3amTestInner
" This is to match the EXAMPLES form (behaves like TEST)
syntax region lisp3amTest
            \ matchgroup=lisp3amTestOpenParen
            \ start="(examples "
            \ skip="|.\{-}|"
            \ matchgroup=lisp3amTestCloseParen
            \ end=")"
            \ contains=@lispAtomCluster,lisp3amTestInner
" While this is to match _any_ form contained inside TEST
syntax region lisp3amTestInner
            \ contained
            \ matchgroup=lisp3amTestInnerOpenParen
            \ start="("
            \ skip="|.\{-}|"
            \ matchgroup=lisp3amTestInnerCloseParen
            \ end=")"
            \ contains=@lispAtomCluster,lisp3amTestInner

highlight link lisp3amTest Normal
highlight link lisp3amTestOpenParen lisp3amTest
highlight link lisp3amTestCloseParen lisp3amTest
highlight link lisp3amTestInner lisp3amTest
highlight link lisp3amTestInnerOpenParen lisp3amTest
highlight link lisp3amTestInnerCloseParen lisp3amTest

" }}}
" Excluded forms {{{

syntax region lispExcludedList
            \ contained
            \ matchgroup=lispExcludedListOpenParen
            \ start="("
            \ skip="|.\{-}|"
            \ matchgroup=lispExcludedListCloseParen
            \ end=")"
            \ contains=lispExcludedList

" call GoodWolfHL('lispExcluded', 'mediumgravel', 'bg', 'none')
highlight link lispExcluded NonText
highlight link lispExcludedList lispExcluded
highlight link lispExcludedListOpenParen lispExcluded
highlight link lispExcludedListCloseParen lispExcluded
" These are used later, by s:createLispExcludedSyntaxRegion
highlight link lispExcludedContentStart lispExcluded
highlight link lispExcludedContentStop lispExcluded

function! s:createLispExcludedSyntaxRegion(regionName, regionPrefix) abort "{{{
    execute 'syntax region' a:regionName
                \ 'matchgroup=lispExcludedContentStart'
                \ 'start="' . a:regionPrefix . '("'
                \ 'skip="|.\{-}|"'
                \ 'matchgroup=lispExcludedContentStop'
                \ 'end=")"'
                \ 'contains=lispExcludedList'
    execute 'highlight link' a:regionName 'lispExcluded'
    execute 'syntax cluster lispBaseListCluster add=' . a:regionName
    execute 'syntax cluster lispExcludedCluster add=' . a:regionName
endfunction " }}}

" ... with NIL {{{

syntax match lispExcludedElementWithNil /\v\#\+nil *[^(`][^ ]+/
highlight link lispExcludedElementWithNil lispExcluded
syntax cluster lispBaseListCluster add=lispExcludedElementWithNil
syntax cluster lispExcludedCluster add=lispExcludedElementWithNil

call s:createLispExcludedSyntaxRegion("lispExcludedFormWithNil", "#+nil *")
call s:createLispExcludedSyntaxRegion("lispExcludedQuotedFormWithNil", "#+nil *'")
call s:createLispExcludedSyntaxRegion("lispExcludedQuasiQuotedFormWithNil", "#+nil *`")
call s:createLispExcludedSyntaxRegion("lispExcludedSharpsignedDotFormWithNil", "#+nil *#\.")

" }}}
" ... with empty or, i.e. +(or nil) {{{

syntax match lispExcludedElementWithEmptyOr /\v\#\+\(or nil\) *[^(`][^ ]+/
highlight link lispExcludedElementWithEmptyOr lispExcluded
syntax cluster lispBaseListCluster add=lispExcludedElementWithEmptyOr
syntax cluster lispExcludedCluster add=lispExcludedElementWithEmptyOr

call s:createLispExcludedSyntaxRegion("lispExcludedFormWithEmptyOr", "#+(or nil) *")
call s:createLispExcludedSyntaxRegion("lispExcludedQuotedFormWithEmptyOr", "#+(or nil) *'")
call s:createLispExcludedSyntaxRegion("lispExcludedQuasiQuotedFormWithEmptyOr", "#+(or nil) *`")
call s:createLispExcludedSyntaxRegion("lispExcludedSharpsignedDotFormWithEmptyOr", "#+(or nil) *#\.")

" }}}
" ... with #:_description_ {{{

syntax match lispExcludedElementWithDescription /\v\#\+\#:[^ ]+ *[^(`][^ ]+/
highlight link lispExcludedElementWithDescription lispExcluded
syntax cluster lispBaseListCluster add=lispExcludedElementWithDescription
syntax cluster lispExcludedCluster add=lispExcludedElementWithDescription

call s:createLispExcludedSyntaxRegion("lispExcludedFormWithDescription", "#+#:[^ ]\\+ *")
call s:createLispExcludedSyntaxRegion("lispExcludedQuotedFormWithDescription", "#+#:[^ ]\\+ *'")
call s:createLispExcludedSyntaxRegion("lispExcludedQuasiQuotedFormWithDescription", "#+#:[^ ]\\+ *`")
call s:createLispExcludedSyntaxRegion("lispExcludedSharpsignedDotFormWithDescription", "#+#:[^ ]\\+ *#\.")

" }}}

" }}}

" /usr/local/share/vim/vim82
" syn region lispQList			matchgroup=PreProc   start="'("  skip="|.\{-}|"			matchgroup=PreProc   end=")"		contains=@lispListCluster

" highlight link LispCurrExpr MatchParen
