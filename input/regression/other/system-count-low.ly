\version "2.27.6"

#(ly:set-option 'warning-as-error #t)
#(ly:expect-warning (G_ "cannot find line breaking that satisfies constraints"))

\paper {
  page-breaking = #ly:page-turn-breaking
  system-count = 5
}

\new PianoStaff <<
  \new Staff { \repeat unfold 108 { c'8 c'' } }
  \new Staff { \repeat unfold 108 { c8 c' } }
>>
