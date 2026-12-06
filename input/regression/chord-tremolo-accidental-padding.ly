\version "2.27.6"

\header {
  texidoc = "Chord-tremolo beams keep less padding from accidentals than
ordinary beams (@code{Beam.details.tremolo-collision-padding}), so that an
accidental they already clear does not move them a whole staff space
further from the note heads.  In each pair of staves, the tremolo beams
of the upper staff should be no further from the note heads than those
without accidentals, also for half notes whose beams are detached from
the stems with @code{gap-count}; the lower staff uses the padding of
ordinary beams."
}

\layout {
  ragged-right = ##t
}

music = {
  \repeat tremolo 8 { c''32 d'' }
  \repeat tremolo 8 { c''32 <dis'' fis''> } |
  \repeat tremolo 4 { c''32 d'' }
  \repeat tremolo 4 { c''32 <dis''> }
  \repeat tremolo 4 { f'32 <bes'> }
  r4 |
  \repeat tremolo 4 { c''32 <dis'' fis''> }
  r2. |
  \once \override Beam.gap-count = 3
  \repeat tremolo 8 { c''32 <dis'' fis''> }
  r2 |
}

<<
  \new Staff \music
  \new Staff {
    \override Beam.details.tremolo-collision-padding = 0.35
    \music
  }
>>
