\version "2.27.7"

\header {
  texidoc = "The beams of chord tremolos between whole notes keep half
of @code{Beam.gap} from the note heads at each end, and from any
accidentals, however wide the gap is set.  The beams in each system are
shortened by exactly the gap: 0.8 (the default), 2, 4 and 6 staff
spaces.  With the note heads omitted (last system), the default gap is
kept from the stems, as for half notes."
}

\paper {
  ragged-right = ##f
  indent = 0
}

music = {
  \repeat tremolo 8 { a'16 a' }
  \repeat tremolo 8 { a'16 cis'' }
}

{ \music }
{ \override Beam.gap = 2 \music }
{ \override Beam.gap = 4 \music }
{ \override Beam.gap = 6 \music }
{ \omit NoteHead \music }
