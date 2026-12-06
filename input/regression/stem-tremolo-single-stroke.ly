\version "2.27.7"

\header {
  texidoc = "A single-stroke stem tremolo is one staff space inside the
end of the stem, and at least one staff space clear of the note head and
of the ledger line nearest the staff.  The stem is lengthened only where
that requires it."
}

\layout {
  ragged-right = ##t
}

notes = { a4:8 b:8 c':8 d':8 e':8 f':8 g':8 a':8 b':8 c'':8 d'':8 e'':8
         f'':8 g'':8 a'':8 b'':8 c''':8 }
halves = { a2:8 b:8 c':8 d':8 e':8 f':8 g':8 a':8 b':8 c'':8 d'':8 e'':8
          f'':8 g'':8 a'':8 b'':8 c''':8 }

\new Staff {
  \cadenzaOn
  \stemUp \notes \break
  \stemDown \notes \break
  \stemUp \halves \break
  \stemDown \halves
}
