\version "2.27.7"

\header {
  texidoc = "Stem tremolos on stemless notes far outside the staff are
drawn towards the staff and centered on it, also for chords and forced
stem directions.  Where the staff is too small for the strokes, they
are moved away from the note head only as far as needed to keep the
stroke nearest the head one staff space clear of the head and its
ledger lines.  This holds for many strokes, few staff lines, and staff
lines that are not centered on the middle staff position."
}

\layout {
  ragged-right = ##t
}

notes = {
  g'''1:8 g''':32 g''':128 c''''1:128
  e1:8 e:32 c:128 f,1:128
}

\new Staff \with { instrumentName = "5 lines" } {
  \cadenzaOn
  \notes
  \bar "|"
  <c''' e''' g'''>1:16 <e g b>1:16
  \stemUp c'''1:16 \stemDown a1:16 \stemNeutral
}

\new Staff \with {
  instrumentName = "2 lines"
  \override StaffSymbol.line-count = 2
} {
  \cadenzaOn
  \notes
  \bar "|"
  % Within the staff, and just outside it.
  b'1:32 b':128 e''1:64 g'1:64
}

\new Staff \with {
  instrumentName = "1 line"
  \override StaffSymbol.line-count = 1
} {
  \cadenzaOn
  \notes
}

% The notional stem of a stemless note extends to staff position 0, as
% stems do, but the strokes are centered on the middle of the staff lines.
\new Staff \with {
  instrumentName = "offset"
  \override StaffSymbol.line-positions = #'(0 2 4 6 8)
} {
  \cadenzaOn
  \notes
}
