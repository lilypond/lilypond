\version "2.27.7"

\header {
  texidoc = "Stem tremolos on beamed notes are at least one staff space
from the note head, and the innermost beam is clear of the nearest
tremolo stroke."
}

\layout {
  ragged-right = ##t
}

eighthOne = { f8:16[ f:16] g:16[ g:16] a:16[ a:16] b:16[ b:16]
             c':16[ c':16] d':16[ d':16] e':16[ e':16] f':16[ f':16]
             g':16[ g':16] a':16[ a':16] b':16[ b':16] c'':16[ c'':16]
             d'':16[ d'':16] e'':16[ e'':16] f'':16[ f'':16]
             g'':16[ g'':16] a'':16[ a'':16] b'':16[ b'':16]
             c''':16[ c''':16] d''':16[ d''':16] e''':16[ e''':16] }
eighthTwo = { f8:32[ f:32] g:32[ g:32] a:32[ a:32] b:32[ b:32]
             c':32[ c':32] d':32[ d':32] e':32[ e':32] f':32[ f':32]
             g':32[ g':32] a':32[ a':32] b':32[ b':32] c'':32[ c'':32]
             d'':32[ d'':32] e'':32[ e'':32] f'':32[ f'':32]
             g'':32[ g'':32] a'':32[ a'':32] b'':32[ b'':32]
             c''':32[ c''':32] d''':32[ d''':32] e''':32[ e''':32] }
sixteenthOne = { f16:32[ f:32] g:32[ g:32] a:32[ a:32] b:32[ b:32]
                c':32[ c':32] d':32[ d':32] e':32[ e':32] f':32[ f':32]
                g':32[ g':32] a':32[ a':32] b':32[ b':32] c'':32[ c'':32]
                d'':32[ d'':32] e'':32[ e'':32] f'':32[ f'':32]
                g'':32[ g'':32] a'':32[ a'':32] b'':32[ b'':32]
                c''':32[ c''':32] d''':32[ d''':32] e''':32[ e''':32] }
sixteenthTwo = { f16:64[ f:64] g:64[ g:64] a:64[ a:64] b:64[ b:64]
                c':64[ c':64] d':64[ d':64] e':64[ e':64] f':64[ f':64]
                g':64[ g':64] a':64[ a':64] b':64[ b':64] c'':64[ c'':64]
                d'':64[ d'':64] e'':64[ e'':64] f'':64[ f'':64]
                g'':64[ g'':64] a'':64[ a'':64] b'':64[ b'':64]
                c''':64[ c''':64] d''':64[ d''':64] e''':64[ e''':64] }

\new Staff {
  \cadenzaOn
  \stemUp \eighthOne \break
  \stemDown \eighthOne \break
  \stemUp \eighthTwo \break
  \stemDown \eighthTwo \break
  \stemUp \sixteenthOne \break
  \stemDown \sixteenthOne \break
  \stemUp \sixteenthTwo \break
  \stemDown \sixteenthTwo \break
  \stemNeutral
  % Sloped beams.
  c'8:16[ e':16 g':16 c'':16] c'':32[ g':32 e':32 c':32]
  d'16:32[ f':32 a':32 d'':32] a''16:64[ f'':64 d'':64 a':64] \break
  % Example from Elaine Gould, "Behind Bars".
  g''8:32[ b'':32] f'':32[ g':32] e':32[ a':32] d'':32[ d':32]
  f':32[ fis':32] a''4:32 f'8:32
}
