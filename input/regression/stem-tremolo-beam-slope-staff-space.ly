\version "2.27.7"

\header {
  texidoc = "Stem tremolo strokes on beamed notes follow the slope of the
beam on staves of any size.  The strokes are parallel to the beams on
all three staves: with a larger staff space, with @code{\\magnifyStaff},
and with the default staff space."
}

\layout {
  ragged-right = ##t
}

music = \relative c'' {
  c8:32[ g':32] f,8:32[ c':32] e,16:32[ g:32 b:32 d:32]
  a'16:32[ f:32 d:32 b:32]
}

\new Staff \with { \override StaffSymbol.staff-space = 1.5 } \music
\new Staff \with { \magnifyStaff 1.5 } \music
\new Staff \music
