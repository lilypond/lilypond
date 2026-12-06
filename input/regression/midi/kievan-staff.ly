\version "2.27.6"

\header {
  texidoc = "@code{\\midi {}} works with @code{KievanStaff}."
}

#(ly:set-option 'warning-as-error #t)

\score {
  \new KievanStaff { c' }
  \midi {}
}
