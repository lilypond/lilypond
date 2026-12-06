\version "2.27.7"

\header {
  texidoc = "Stem tremolos with several strokes on notes whose stem is
not printed are placed clear of the note head, like those on whole
notes.  The estimated (pure) position of the strokes, used for spacing,
is the same as the final one; otherwise a warning is printed."
}

\layout {
  ragged-right = ##t
}

#(define (check-pure-y-offset grob)
   (let ((pure (ly:grob-pure-property grob 'Y-offset 0 1000000))
         (real (ly:grob-property grob 'Y-offset)))
     (if (> (abs (- pure real)) 1e-3)
         (ly:warning "StemTremolo: pure Y-offset ~a differs from ~a"
                     pure real))))

{
  \override StemTremolo.after-line-breaking = #check-pure-y-offset
  \omit Stem
  c'4:64 c':32 c''4:32 e'2:32 g''4:64 a'4:16
}
