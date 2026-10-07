\version "2.27.3"

\header {
  categories = "Ancient notation, Rhythms, Specific notation, Vocal
                music"

  texidoc = "
This form of notation is used for psalm chant, where verses are not
always of the same length.
"

  doctitle = "Chant or psalm notation"
}


stemOff = \hide Staff.Stem
stemOn  = \undo \stemOff

\score {
  {
    \key g \minor
    \senzaMisura
    \stemOff a'\breve bes'4 g'4
    \stemOn a'2 \section
    \stemOff a'\breve g'4 a'4
    \stemOn f'2 \section
    \stemOff a'\breve^\markup { \italic flexe }
    \stemOn g'2 \fine
  }
}
