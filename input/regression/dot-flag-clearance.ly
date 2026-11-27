\version "2.27.6"

\header {
  texidoc = "Augmentation dots keep clear of flags.  A dot is moved
to the right of a flag if any part of the dot would overlap the
flag's box, not only if the dot's center is inside it.  This is
shown for stem lengths that approach the dot gradually."
}

\layout { ragged-right = ##t }

{
  \tempo \markup { \rhythm { 8. } "=" \rhythm { 4 } }
  \time 9/8 \autoBeamOff \stemUp d'8. f' a' c'' e'' g''
}
