\version "2.27.7"

\header {
  categories = "Expressive marks"

  texidoc = "
The @code{minimum-length} property may be tweaked to adjust
the shape of @emph{falls} and @emph{doits}.
"

  doctitle = "Adjusting the shape of falls and doits"
}


\relative c'' {
  \override BendAfter.minimum-length = 7.0
  c2-\bendAfter 5
  c2-\bendAfter -4.75
  c2-\bendAfter 8.5
  c2-\bendAfter -6
}
