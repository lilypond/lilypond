\version "2.27.7"

\header {
  texidoc = "The beams of a chord tremolo between whole notes are
positioned as if the notes had stems: they slope as ordinary beams do,
with the center of the outer beam where the shortest stem would end, and
avoid the note heads in between.  As no stems are printed, the beams
of a tremolo between two notes come closer to the notes than the stems
of beamed notes allow, but keep the same distance from the ledger line
nearest the staff (last two bars).  Beams over more notes (fifth and
sixth bars) keep the usual distance from the note heads in between.
Beams detached from the stems of half notes with @code{Beam.gap-count}
(second system) slope in the same way, but keep the length of the
printed stems.  The third system shows the default for half notes, with
the beams attached to the stems."
}

\paper {
  ragged-right = ##t
  indent = 0
}

\relative c' {
  \repeat tremolo 32 { g64 a'' }
  \repeat tremolo 8 { f,16 b }
  \repeat tremolo 8 { b16 e }
  \repeat tremolo 8 { d16 g }
  \repeat tremolo 4 { f,,16 a d a }
  \repeat tremolo 4 { b d f d }
  \fixed c'' { \repeat tremolo 16 { b32 cis' } }
  \fixed c { \repeat tremolo 8 { f16 g } }
}

\relative c' {
  \once \override Beam.gap-count = 4
  \repeat tremolo 16 { g64 a'' }
  \override Beam.gap-count = 2
  \repeat tremolo 4 { f,16 b }
  \repeat tremolo 4 { b16 e }
  \repeat tremolo 4 { d16 g }
}

\relative c' {
  \repeat tremolo 16 { g64 a'' }
  \repeat tremolo 4 { f,16 b }
  \repeat tremolo 4 { b16 e }
  \repeat tremolo 4 { d16 g }
}
