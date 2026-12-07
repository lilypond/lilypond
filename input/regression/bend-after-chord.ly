\version "2.27.7"

\header {
  texidoc = "Bends work with chords.  It is possible to bend single notes or the
entire chord.  If applied to the chord further in-chord settings are
disregarded."
}

\relative {
  <c'>4\bendAfter 2
  <c e>4\bendAfter 2
  <c e g >4\bendAfter -2
  <c e g c>4\bendAfter -2

  <c\bendAfter -2 e g c >4
  <c e\bendAfter -2 g c >4
  <c e g\bendAfter -2 c >4
  <c e g c\bendAfter -2 >4

  <c e\bendAfter 2 g c\bendAfter 2 >4
  <c e\bendAfter -2 g c\bendAfter 2 >4
  <c\bendAfter 2 e g c\bendAfter 2 >2\bendAfter 2
}
