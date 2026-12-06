\version "2.27.6"

\header {
  texidoc = "@code{\\midi {}} works with @code{VaticanaScore}."
}

#(ly:set-option 'warning-as-error #t)

\score {
  \new VaticanaScore { c' }
  \midi {}
}
