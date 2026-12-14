syntax match planHeader /\v^\#.*/
highlight planHeader cterm=reverse

syntax match planSubHeader /\v^\#{2,6}.*/
highlight link planSubHeader planHeader

syntax match planDayHeader        /\v^\# [0-9]{4}.*/
highlight link planDayHeader planHeader

" syntax match planIndentation  /\v^(\| )+/
" highlight planIndentation ctermfg=238
" syn cluster planInlineElementsCluster add=planIndentation

syntax match planEntryCompleted        /\v^(  )*\*/
highlight planEntryCompleted cterm=bold

syntax match planEntryCompletedLater        /\v^(  )*\+/
highlight link planEntryCompletedLater planEntryCompleted

syntax match planEntryOpen        /\v^(  )*\zs\?\ze/
highlight link planEntryOpen Error

syntax match planEntryDiscarded        /\v^(  )*\~ .*/ contains=@planInlineElementsCluster
highlight link planEntryDiscarded NonText

syntax match planEntrySnippet        /\v^    .*/   contains=@NoSpell
highlight link planEntrySnippet String

syntax match planEntryQuote        /\v^( )*\zs\>[ >]*.*\ze/    contains=@planInlineElementsCluster
highlight link planEntryQuote Comment

" use matchadd instead of syntax match because styles cannot be combined
" https://www.reddit.com/r/vim/comments/2iz7ho/can_it_be_done_syntax_region_background_color/cl70e9q/
" https://github.com/vim/vim/issues/12959
" syntax match planEmphasis /\v<_.{-}_>/
highlight planEmphasis cterm=italic
call matchadd("planEmphasis", "\\<_.\\{-\\}_\\>", -1)
" syn cluster planInlineElementsCluster add=planEmphasis

" use matchadd instead of syntax match because styles cannot be combined
" https://www.reddit.com/r/vim/comments/2iz7ho/can_it_be_done_syntax_region_background_color/cl70e9q/
" https://github.com/vim/vim/issues/12959
" syntax match planStrong /\v\*\*.{-}\*\*/
highlight planStrong cterm=bold
call matchadd("planStrong", "\\*\\*.\\{-\\}\\*\\*", -1)
" syn cluster planInlineElementsCluster add=planStrong

" use matchadd instead of syntax match because styles cannot be combined
" https://www.reddit.com/r/vim/comments/2iz7ho/can_it_be_done_syntax_region_background_color/cl70e9q/
" https://github.com/vim/vim/issues/12959
" syntax match planMono /\v`[^`]*`/ contains=@NoSpell
highlight planMono cterm=italic,bold
call matchadd("planMono", "`[^`]*`", -1)
" syn cluster planInlineElementsCluster add=planMono

syntax region planEntryCodeBlock start="\v```" end="\v```"  keepend contains=@NoSpell
highlight link planEntryCodeBlock planMono

syntax match planEntryCodeBlock2 /\v^(  )*\.\.\.\.*.*/ contains=@NoSpell
highlight link planEntryCodeBlock2 planMono

syntax match planLink        /\vhttps?[^ ,;!)]*/  contains=@NoSpell
highlight link planLink planMono
syn cluster planInlineElementsCluster add=planLink

syntax match planNamedLink        /\v\[[^]]*]\([^)]*\)/  contains=@NoSpell
highlight link planNamedLink planMono
syn cluster planInlineElementsCluster add=planNamedLink

syntax match planTag        /\v(\W|^)\zs\@\k+\ze/  contains=@NoSpell
" highlight planTag ctermfg=214
highlight link planTag planMono
syn cluster planInlineElementsCluster add=planTag
syntax match planTagMultiWord        /\v(\W|^)\zs\@"[^"]*"\ze/  contains=@NoSpell
highlight link planTagMultiWord planMono
syn cluster planInlineElementsCluster add=planTagMultiWord

syntax match planReferenceKey        /\v#[0-9]{8}-\k+/  contains=@NoSpell
highlight link planReferenceKey String
syn cluster planInlineElementsCluster add=planReferenceKey

" 20251212-something
" 2025-12-12-something (for files)
syntax match planReferenceKeyTag        /\v\^([0-9]{8}|[0-9-]{10})-\k+/  contains=@NoSpell
highlight link planReferenceKeyTag planMono
syn cluster planInlineElementsCluster add=planReferenceKeyTag
