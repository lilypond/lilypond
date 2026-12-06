\version "2.19.8"

\header {
  texidoc = "Controlling the appearance of tremolo slashes.  Property
  @code{slope} is self-explanatory.  Property @code{shape} determines
  whether slashes look like rectangles or like very small beams.  Setting
  these properties directly cause all slashes behave in the specified way.
  However, one usually wants the slashes to behave differently depending on
  whether the note has flags, beams or only a plain stem.  That's what the
  @code{style} property is used for: it sets shape and slope depending on
  the situation.  There are two styles defined: @code{default} and
  @code{constant}.  The @code{upflag-stroke-width} entry of
  @code{details} sets the width of the strokes on up-stems with flags; with
  0, they are not printed."
}

music = {
  a''4:32 a':
  e''8: \noBeam e':
  a'': [ a': ]
  f': [ g':]
  d': [ d': ]
}

\markup \wordwrap { default.  First three notes should have beam-like slashes.
Slash of the third note should be more sloped than first two notes.
Slashes on beamed notes should be rectangular and parallel to the beams. }
\new Staff {
  \music
}

\markup \wordwrap { style=constant.  All slashes should be beam-like.
All slashes should have the same slope except for downstem flagged notes. }
\new Staff {
  \override StemTremolo.style = #'constant
  \music
}

\markup \wordwrap { shape=rectangle.  All slashes should be rectangular.
Slope like in default. }
\new Staff {
  \override StemTremolo.shape = #'rectangle
  \music
}

\markup \wordwrap { shape=beam-like.  All slashes should be beam-like.
Slope like in default. }
\new Staff {
  \override StemTremolo.shape = #'beam-like
  \music
}

\markup \wordwrap { "details.upflag-stroke-width=1." The slashes of the
up-stem flagged note should be as wide as those of the down-stem flagged
note.  Shape, stem lengths and slash positions are unaffected. }
\new Staff {
  \override StemTremolo.details.upflag-stroke-width = 1
  \music
}

\markup \wordwrap { "details.upflag-stroke-width=0." The up-stem flagged
note should have no slashes, in any shape.  Stem lengths and the space for
the slashes are unaffected. }
\new Staff {
  \override StemTremolo.details.upflag-stroke-width = 0
  \music
  \override StemTremolo.shape = #'rectangle
  \music
}

\markup \wordwrap { slope=-0.2  All slashes should have the same downward slope.
  Shape like in default. }
\new Staff {
  \override StemTremolo.slope = #-0.2
  \music
}
