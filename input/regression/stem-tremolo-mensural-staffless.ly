\version "2.27.7"

\header {
  texidoc = "Stem tremolos are kept clear of mensural flags, whichever
flag glyph is chosen for the stem end, and are placed clear of the
note head on a staff without staff lines."
}

\layout {
  ragged-right = ##t
  \context {
    \Voice
    \autoBeamOff
  }
}

\new Staff {
  \override Flag.style = #'mensural
  \stemUp e'8:16 e':32 c''8:16 c''16:32 f8:32 e'''8:32
  \stemDown e'8:16 e':32 c''8:16 c''16:32 f8:32 e'''8:32
}

\new Staff \with {
  \remove Staff_symbol_engraver
} {
  e'4:8 e':32 c''2:16 e'8:32 c''8:16[ c'':16] e'1:16
  \stemDown c''4:32
}
