\version "2.27.6"

\header {
  texidoc = "Breathing signs will appear in the old Staff when a context change happens at
the same moment in time after them.  @code{\\once \\override} placed before
them will reach them just as well as a tweak does.
@code{Score.skipTypesetting} may be set right after @code{\\breathe} without
causing a crash."
}

<<
  \new Staff = "u" {
    c'4 \once\override BreathingSign.color = #red \breathe\change Staff = "l"
    c'4 \tweak color #red \breathe r4 \breathe \set Score.skipTypesetting = ##t
    \skip 4
    \unset Score.skipTypesetting << \new Voice { \change Staff = "u" R1 } R1 >>
  }
  \new Staff = "l" { \skip 1 }
>>
