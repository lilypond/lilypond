\version "2.27.3"

\header {
  categories = "Fretted strings, Staff notation"

  texidoc = "
In tablatures, the first string is usually printed topmost. If you want
to have it at the bottom, set the @code{stringOneTopmost} context
property to @code{#f}. For a context-wide setting this could be done in
the @code{\\layout} block as well.
"

  doctitle = "Let TabStaff print the topmost string at bottom"
}


%\layout {
%  \context {
%    \Score
%    stringOneTopmost = ##f
%  }
%  \context {
%    \TabStaff
%    tablatureFormat = #fret-letter-tablature-format
%  }
%}

m = {
  \senzaMisura
  e, b, e gis! b e'
  \bar "||"
}

<<
  \new Staff {
    \clef "G_8"
    <>_"default" \m
    <>_"italian (historic)"\m
  }
  \new TabStaff
  {
    \m
    \set Score.stringOneTopmost = ##f
    \set TabStaff.tablatureFormat = #fret-letter-tablature-format
    \m
  }
>>
