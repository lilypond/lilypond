\version "2.27.6"

\header {
  texidoc = "@code{\\midi {}} works with @code{GregorianTranscriptionStaff}."
}

#(ly:set-option 'warning-as-error #t)

\score {
  \new GregorianTranscriptionStaff { c' }
  \midi {}
}
