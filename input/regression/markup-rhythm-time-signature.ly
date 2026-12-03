\version "2.27.7"

\header {
  texidoc = "Time signatures can be used within @code{\\markup \\rhythm}.
Notes are automatically beamed according to the meter."
}

#(ly:set-option 'warning-as-error #t)

testMusic = {
  \time 6/8 \*6 8 |
  \senzaMisuraTimeSignatureX
  \senzaMisura \measure { \*6 8 }
}

testMarkup = \markup {
  Lo! \rhythm {
    \testMusic
  }
}

\new StandaloneRhythmStaff \with {
  instrumentName = "not markup"
} {
  \testMusic
}

\markup \fontsize #-6 \testMarkup
\markup \testMarkup
\markup \fontsize #6 \testMarkup
