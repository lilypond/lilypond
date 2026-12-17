\version "2.27.7"

\header {
  texidoc  = "If a bend becomes too small, a warning is issued.  Overriding
@code{minimum-length} works reliable."
}

#(ly:expect-warning "BendAfter too small")
#(ly:expect-warning "BendAfter too small")

\score {
  {
    \time 3/2
    c''2\bendAfter #4 deses''\bendAfter #-4 <ees' bes' g''>\arpeggio
    \break
    \override BendAfter.minimum-length = 8
    c''2\bendAfter #4 deses''\bendAfter #-4 <ees' bes' g''>\arpeggio
  }
  \layout {
    ragged-right = ##t
  }
}
