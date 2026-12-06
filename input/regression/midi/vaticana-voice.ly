\version "2.27.6"

\header {
  texidoc = "@code{\\midi {}} works with @code{VaticanaVoice}."
}

#(ly:set-option 'warning-as-error #t)

\score {
  \new VaticanaVoice { c' }
  \midi {}
}
