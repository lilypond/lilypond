\header {
    texidoc = "Tremolos are positioned near the end of the stem, clear
    of the note head and of the flag or beam.  On beamed notes, the
    strokes lie just inside the beam.  Stems are lengthened only where
    needed.  The strokes are shortened and made rectangular on beamed
    notes or on stem-up notes with a flag, and tilted extra on stem-down
    notes with a flag.  Two or more strokes on a note with flags cross the
    stem at the same height as those on beamed notes."
}

\version "2.19.21"
\layout {
    ragged-right = ##T
}

\relative {
  c'16:32 e: f: a: c,4:8 c4:32 c8:16 \noBeam c16:32 \noBeam c16:64 |
  c''16:32 e: f: a: c,4:8 c4:32 c8:16 \noBeam c16:32 \noBeam c16:64 |
  \fixed c { r8 g''8:32 8:32[ 8:32] }
}
