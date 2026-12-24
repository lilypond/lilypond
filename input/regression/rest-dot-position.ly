\header {

    texidoc = "Dots of rests should follow the rest positions. "

}

\version "2.27.3"

\layout {
  indent = 0
  \context {
    \Score
    %% Make even short rests prefer a lot of space.  With manual line breaks,
    %% the result is pretty even spacing of rests on a line, rather than
    %% spacing proportional to rest length.
    \override SpacingSpanner.shortest-duration-space = 1000
  }
}
\paper { ragged-right = ##t }

mus = {
  r\longa. r\breve.
  r1. r2. r4.
  \once \override Rest.style = #'classical r4.
  \once \override Rest.style = #'z r4.
  r8. r16. r32. r64. r64.
}

vI = \new Voice { \voiceOne   \mus }
vII = \new Voice { \voiceTwo   \mus }
vIII = \new Voice { \voiceThree \mus }
vIV = \new Voice { \voiceFour  \mus }

{
  \senzaMisura
  \mus
  \bar "" \break
  << \vI \vII >>
  \bar "" \break
  << \vI \vII \vIII >>
  \bar "" \break
  << \vI \vII \vIII \vIV >>
}
