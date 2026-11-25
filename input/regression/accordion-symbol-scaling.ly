\version "2.27.6"

\header {
  texidoc = "The dots and their positions in the discant register symbol scale properly with
@code{layout-set-staff-size} in multiple settings of staff size locally and
globally, in page markup and in scores."
}

#(use-modules (lily accreg))


music =
\score {
  \relative c' {
    \discant "111"
    c2 d
    <>^\markup \center-column { \small \discant "20" \stdBass "Master" }
    e2 f
  }
  \layout {  \set Staff.instrumentName = "default" }
  \layout {  \set Staff.instrumentName = "30" #(layout-set-staff-size 30)  }
}

\paper {
  ragged-last-bottom = ##t
  ragged-right = ##t
  tagline = ##f
  page-count = 1
  indent = 150\pt
  paper-height = 0.5\paper-height
}

\header {
  #(use-modules (lily accreg))
  title = \markup { \large \discant "131" Registers \stdBass "Master" }
}

\bookpart {
  #(use-modules (lily accreg))
  \header { subtitle = "Global staff size default" }
  \music
  \markup \fill-line { \fontsize #8 \freeBass "11" }
}

\bookpart {
  #(use-modules (lily accreg))
  \header { subtitle = "Global staff size 25" }
  #(set-global-staff-size 25)
  \music
  \markup \fill-line { \fontsize #8 \freeBass "11" }
}
