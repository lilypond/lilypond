\version "2.27.7"

\header {
  texidoc  = "Bends avoid subsequent accidentals or arpeggio."
}

\score {
  {
    \time 3/2 c''2\bendAfter #4 deses''\bendAfter #-4 <ees' bes' g''>\arpeggio
  }
  \layout {
    ragged-right = ##f
    line-width = 80
  }
}
