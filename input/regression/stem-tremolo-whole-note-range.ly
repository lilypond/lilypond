\version "2.27.7"

\header {
  texidoc = "Stem tremolos on stemless notes (whole notes and breves) are
at least one staff space clear of the note head.  On notes outside the
staff, the strokes are drawn towards the staff, but no further than its
middle.  Tremolos avoid the notes of other voices."
}

\layout {
  ragged-right = ##t
}

one = { f1:8 g:8 a:8 b:8 c':8 d':8 e':8 f':8 g':8 a':8 b':8 c'':8 d'':8
       e'':8 f'':8 g'':8 a'':8 b'':8 c''':8 d''':8 e''':8 }
two = { f1:16 g:16 a:16 b:16 c':16 d':16 e':16 f':16 g':16 a':16 b':16
       c'':16 d'':16 e'':16 f'':16 g'':16 a'':16 b'':16 c''':16 d''':16
       e''':16 }
three = { f1:32 g:32 a:32 b:32 c':32 d':32 e':32 f':32 g':32 a':32 b':32
         c'':32 d'':32 e'':32 f'':32 g'':32 a'':32 b'':32 c''':32
         d''':32 e''':32 }
four = { f1:64 g:64 a:64 b:64 c':64 d':64 e':64 f':64 g':64 a':64 b':64
        c'':64 d'':64 e'':64 f'':64 g'':64 a'':64 b'':64 c''':64 d''':64
        e''':64 }
breves = { f\breve:32 g:32 a:32 b:32 c':32 d':32 e':32 f':32 g':32 a':32
          b':32 c'':32 d'':32 e'':32 f'':32 g'':32 a'':32 b'':32 c''':32
          d''':32 e''':32 }

\new Staff {
  \cadenzaOn
  \one \break
  \two \break
  \three \break
  \four \break
  \override StemTremolo.direction = #UP
  \three \break
  \override StemTremolo.direction = #DOWN
  \three \break
  \revert StemTremolo.direction
  \breves \break
  % Chords outside and at the edge of the staff.
  <f a c'>1:32 <a c' e'>:32 <c' e' g'>:32
  <e'' g'' b''>:32 <g'' b'' d'''>:32 <b'' d''' f'''>:32 \break
  % Other voices in the staff.
  << { b'1:32 d'':32 } \\ { g'1 b' } >>
  << { e''1 g'' } \\ { c''1:32 e'':32 } >>
  << { b'4 f'2. } \\ { \grace a8 \repeat tremolo 32 <b g'>32 } >>
  % Voice directions keep the tremolo on the far side of the head.
  << { \voiceOne c'''1:32 } \new Voice { \voiceTwo f1:32 } >>
}
