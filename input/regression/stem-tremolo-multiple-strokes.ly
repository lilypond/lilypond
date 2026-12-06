\version "2.27.7"

\header {
  texidoc = "Stem tremolos with several strokes on unbeamed quarter and
half notes are at least one staff space clear of the note head, and the
stem extends beyond the outermost stroke."
}

\layout {
  ragged-right = ##t
}

two = { f4:16 g:16 a:16 b:16 c':16 d':16 e':16 f':16 g':16 a':16 b':16
       c'':16 d'':16 e'':16 f'':16 g'':16 a'':16 b'':16 c''':16 d''':16
       e''':16 }
three = { f4:32 g:32 a:32 b:32 c':32 d':32 e':32 f':32 g':32 a':32 b':32
         c'':32 d'':32 e'':32 f'':32 g'':32 a'':32 b'':32 c''':32
         d''':32 e''':32 }
four = { f4:64 g:64 a:64 b:64 c':64 d':64 e':64 f':64 g':64 a':64 b':64
        c'':64 d'':64 e'':64 f'':64 g'':64 a'':64 b'':64 c''':64 d''':64
        e''':64 }
halves = { f2:32 g:32 a:32 b:32 c':32 d':32 e':32 f':32 g':32 a':32
          b':32 c'':32 d'':32 e'':32 f'':32 g'':32 a'':32 b'':32 c''':32
          d''':32 e''':32 }

\new Staff {
  \cadenzaOn
  \stemUp \two \break
  \stemDown \two \break
  \stemUp \three \break
  \stemDown \three \break
  \stemUp \four \break
  \stemDown \four \break
  \stemUp \halves \break
  \stemDown \halves
}
