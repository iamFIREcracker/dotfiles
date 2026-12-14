syntax match gitCommitMono /\v`[^`]*`/ contains=@NoSpell containedin=gitcommitSummary,gitcommitTrailers
highlight! link gitCommitMono String

syntax match gitCommitItalic /\v<_.{-}_>/ contains=@NoSpell containedin=gitcommitSummary,gitcommitTrailers
highlight! gitCommitItalic cterm=italic gui=italic

syntax match gitCommitQuote /\v^\zs\>\ze\s*/ contains=@NoSpell containedin=gitcommitSummary,gitcommitTrailers
highlight! link gitCommitQuote Comment
