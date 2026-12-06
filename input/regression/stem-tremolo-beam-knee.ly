\version "2.27.7"

\header {
  texidoc = "A beam with stem tremolos is kneed automatically only if the
strokes of both stem directions leave room for the beam between them,
including the room that keeps the strokes clear of ledger lines.  The strokes
of the up-stems and the down-stems lie on either side of the beam, so the beam
may rise to give each its room, by at most
@code{Beam.details.tremolo-knee-rise} (one staff space).  Otherwise the beam
is not kneed, even if it gets steep.  The second bar repeats the first with
tremolos: its first, third and fourth beams are kneed as without them, the
fifth is not.  The second beam is not kneed without tremolos either.  If the
stem directions alternate, no rise helps all the stems, so the beam is kneed
only if the strokes leave room for a horizontal beam: in the third bar, the
first beam is kneed, the second is not.  The second staff has a larger staff
space, on which the second beam of the first two bars is also kneed."
}

\layout {
  ragged-right = ##t
}

music = \fixed c' {
  c,8[ g'''8] e8[ c''8] g,,16[ a''16] g,,16[ a''16] g,,16[ a''16] r8 |
  c,8:32[ g'''8:32] e8:32[ c''8:32] g,,16:32[ a''16:32]
  g,,16:64[ a''16:64] g,,16:128[ a''16:128] r8 |
  c,16:32[ g''':32 c,:32 g''':32] g,,16:64[ a'':64 g,,:64 a'':64] r2 |
}

\score {
  <<
    \new Staff \music
    \new Staff \with { \magnifyStaff 1.5 } \music
  >>
}
