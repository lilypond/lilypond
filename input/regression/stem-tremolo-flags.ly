\version "2.27.7"

\header {
  texidoc = "Stem tremolos on unbeamed notes with flags are at least one
staff space clear of the note head, and the flag is clear of the
nearest tremolo stroke.  A single stroke is as close to the note head
as that allows, with a gap to the flag.  Stems that are extended to the
middle line anyway are not lengthened further where the strokes fit
(single strokes on the lowest notes)."
}

\layout {
  ragged-right = ##t
}

eighthOne = { f8:16 g:16 a:16 b:16 c':16 d':16 e':16 f':16 g':16 a':16
             b':16 c'':16 d'':16 e'':16 f'':16 g'':16 a'':16 b'':16
             c''':16 d''':16 e''':16 }
eighthTwo = { f8:32 g:32 a:32 b:32 c':32 d':32 e':32 f':32 g':32 a':32
             b':32 c'':32 d'':32 e'':32 f'':32 g'':32 a'':32 b'':32
             c''':32 d''':32 e''':32 }
eighthThree = { f8:64 g:64 a:64 b:64 c':64 d':64 e':64 f':64 g':64 a':64
               b':64 c'':64 d'':64 e'':64 f'':64 g'':64 a'':64 b'':64
               c''':64 d''':64 e''':64 }
sixteenthOne = { f16:32 g:32 a:32 b:32 c':32 d':32 e':32 f':32 g':32
                a':32 b':32 c'':32 d'':32 e'':32 f'':32 g'':32 a'':32
                b'':32 c''':32 d''':32 e''':32 }
sixteenthTwo = { f16:64 g:64 a:64 b:64 c':64 d':64 e':64 f':64 g':64
                a':64 b':64 c'':64 d'':64 e'':64 f'':64 g'':64 a'':64
                b'':64 c''':64 d''':64 e''':64 }

\new Staff {
  \cadenzaOn
  \autoBeamOff
  \stemUp \eighthOne \break
  \stemDown \eighthOne \break
  \stemUp \eighthTwo \break
  \stemDown \eighthTwo \break
  \stemUp \eighthThree \break
  \stemDown \eighthThree \break
  \stemUp \sixteenthOne \break
  \stemDown \sixteenthOne \break
  \stemUp \sixteenthTwo \break
  \stemDown \sixteenthTwo
}
