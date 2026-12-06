\version "2.27.7"

\header {
  texidoc = "Where stem tremolo strokes do not follow the slope of the
beam, with the @code{constant} style or an overridden @code{slope}, the
gap between the beam and the outermost stroke narrows towards one end of
the stroke.  There, it is still as wide as for strokes parallel to the
beam: the stems are lengthened as needed.  On the outer stems of a beam,
the narrow end that lies beyond the beam is not taken into account.  In
the second score, the running 32nd notes space the beams wider, so they
are flatter and need less extra length.  The third score has a larger
staff space."
}

\layout {
  ragged-right = ##t
}

tremolos = \relative c'' {
  \override StemTremolo.style = #'constant
  c8:32[ c,8:32] g'8:32[ c,8:32] c8:32[ c'8:32] e,,8:32[ c''8:32] |
  a'16:32[ f:32 d:32 b:32] b16:32[ d:32 f:32 a:32]
  \revert StemTremolo.style
  \override StemTremolo.slope = 0.5
  c,16:32[ e:32 g:32 b:32] b16:32[ g:32 e:32 c:32] |
}

\score {
  \new Staff \tremolos
}

\score {
  <<
    \new Staff \tremolos
    \new Staff \relative c' {
      \repeat unfold 8 { c32 d e f g a b c }
    }
  >>
}

\score {
  \new Staff \with { \magnifyStaff 1.5 } \tremolos
}
