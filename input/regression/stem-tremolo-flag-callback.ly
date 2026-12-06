\version "2.27.7"

\header {
  texidoc = "Stem tremolos are kept clear of flags drawn by a stencil
callback such as @code{mensural-flag}, which depends on where the stem
ends, without causing a cyclic dependency."
}

\layout {
  ragged-right = ##t
  \context {
    \Voice
    \autoBeamOff
  }
}

{
  \override Flag.stencil = #mensural-flag
  \stemUp e'8:32 c''8:16 c''16:32
  \stemDown c''8:32 e'8:16 c''16:32
  \revert Flag.stencil
  \override Flag.stencil = #modern-straight-flag
  \stemUp e'8:32 c''8:16 c''16:32
  \stemDown c''8:32 e'8:16 c''16:32
}
