\version "2.27.7"

\header {
  texidoc = "Fingerings avoid stem tremolos, whether they are attached to
a note or chord or written inside a chord."
}

\layout {
  ragged-right = ##t
}

\relative c' {
  <a' c f>8_5 <a c f>8 <a c f>8 <a c f>8
  \repeat tremolo 4 { <a c f>8_5 }
  c4:8-1 e,4:16^3 \stemUp g4:32_2 \stemNeutral a2:8-4
  \repeat tremolo 4 { <a_5 c f>8 }
  \set fingeringOrientations = #'(down)
  <c-1 e-3>2:8
}
