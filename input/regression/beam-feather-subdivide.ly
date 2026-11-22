\version "2.27.6"

\header  {
  texidoc = "Feathered beams are unaffected by beat structure and subdivision."
}

#(ly:set-option 'warning-as-error #t)

\new RhythmicStaff \with {
  subdivideBeams = ##t
} {
  \time 3/8
  \unset Timing.beamExceptions
  \once \override Beam.grow-direction = #LEFT
  32[ \*10 32 32]
  \once \override Beam.grow-direction = #RIGHT
  32[ \*10 32 32]
}
