\version "2.27.6"

#(ly:expect-warning (G_ "no room for tremolo beam between the notes"))

\header {
  texidoc = "The beams of a chord tremolo between whole notes stop short
of the accidentals of the second note, unless all of them keep clear of
the accidentals; then they reach as close to the note head as they would
without accidentals.  Here the beams pass the sharps in the first two
bars and in the sixth, but not the flats and sharps in the third to fifth
bars.  When the accidentals leave no room for the beams at all, the beams
are left out with a warning (last bar, where @code{Beam.positions} puts
them into the accidentals)."
}

\paper {
  ragged-right = ##t
  indent = 0
}

{
  \repeat tremolo 16 { a'32 cis'' }
  \repeat tremolo 16 { e'32 gis'' }
  \repeat tremolo 16 { c'32 ees' }
  \repeat tremolo 16 { g'32 bes' }
  \repeat tremolo 16 { c''32 dis'' }
  \repeat tremolo 16 { c''32 <dis'' fis'' ais''> }
  \once \override Beam.positions = #'(-2 . -1.5)
  \repeat tremolo 16 { c''32 <dis'' fis'' ais''> }
}
