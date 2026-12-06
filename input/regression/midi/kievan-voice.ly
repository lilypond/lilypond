\version "2.27.6"

\header {
  texidoc = "@code{\\midi {}} works with @code{KievanVoice}."
}

#(ly:set-option 'warning-as-error #t)

\score {
  \new KievanVoice { c' }
  \midi {}
}
