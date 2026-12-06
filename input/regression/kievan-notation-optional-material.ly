\version "2.27.3"

\header {
  texidoc = "The brackets for optional material in a @code{KievanStaff} have
specialized default values."
}

#(ly:set-option 'warning-as-error #t)

#(set-global-staff-size 40)

\layout {
  ragged-right = ##t
}

\new KievanStaff \with {
  \remove Clef_engraver
} \new KievanVoice \fixed c' {
  \senzaMisura
  \override Score.SpacingSpanner.packed-spacing = ##t
  e1
  \startOptionalMaterial
  f2 g1
  \stopOptionalMaterial
  \caesura
  e2
}
