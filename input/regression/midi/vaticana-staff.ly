\version "2.27.6"

\header {
  texidoc = "@code{\\midi {}} works with @code{VaticanaStaff}."
}

#(ly:set-option 'warning-as-error #t)

\score {
  \new VaticanaStaff { c' }
  \midi {}
}
