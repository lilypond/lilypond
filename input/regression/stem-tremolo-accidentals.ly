\version "2.27.7"

\header {
  texidoc = "On down-stems, the left half of each stem tremolo stroke
reaches over the accidentals.  The strokes keep clear of them: unbeamed
stems are lengthened, and beams are moved.  This also holds for a
stroke whose left end is raised by an overridden @code{slope}."
}

\layout {
  ragged-right = ##t
}

\relative c' {
  \clef alto
  \time 3/4
  ces4:32 c8:32 des8:32 d4:32 |
  \override StemTremolo.slope = -0.3
  ces4:32 c8:32 des8:32 d4:32 |
  \revert StemTremolo.slope
  \clef treble
  \fixed c'' { <c gis>4:32 fis4:16 <e fis b>4:32 | }
}
