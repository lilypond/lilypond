\version "2.27.5"

\header
{
  texidoc = "In @code{RhythmicStaff}, bar lines have rounded corners."
}

#(ly:set-option 'warning-as-error #t)

\markup \scale #'(20 . 20) \score {
  \layout {
    indent = 0
  }
  \new RhythmicStaff {
    %% Keep the line length short so that the difference detector is more
    %% likely to trigger on minor changes in the bar line.
    \once \override Score.SpacingSpanner.spacing-increment = 0
    \senzaMisura
    s1024 \bar "|"
  }
}
