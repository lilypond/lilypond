\version "2.27.6"

\header {
  texidoc = "@code{\\midi {}} works with @code{GregorianTranscriptionVoice}."
}

#(ly:set-option 'warning-as-error #t)

\score {
  \new GregorianTranscriptionVoice { c' }
  \midi {}
}
