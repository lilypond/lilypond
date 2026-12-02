\version "2.17.6"

#(ly:expect-warning (G_ "Cannot determine neighbors for floating column."))
#(ly:expect-warning (G_ "Loose column does not have right side to attach to."))
#(ly:expect-warning (G_ "Loose column does not have right side to attach to."))

\header {

texidoc = "Even in case of incorrect contexts (eg. shortlived
  contexts) that break linking of columns through spacing wishes,
  @code{strict-note-spacing} defaults to a robust solution.
  This test passes if it does not seg fault; instead it should
  produce three programming error messages.  Note that, in tight
  music with strict note spacing, grace notes will collide with
  normal notes.  This is expected."

}

%% Needs this faulty old definition of \afterGrace to trigger the problem.
afterGrace =
#(define-music-function (parser location main grace) (ly:music? ly:music?)
   (_i "Create @var{grace} note(s) after a @var{main} music expression.")
   (let ((main-length (ly:music-length main))
         (fraction  (ly:parser-lookup 'afterGraceFraction)))
     (make-simultaneous-music
      (list
       main
       (make-sequential-music
        (list
         (make-music 'SkipMusic
                     'duration (ly:make-duration
                                0 0
                                (* (ly:moment-main-numerator main-length)
                                   (car fraction))
                                (* (ly:moment-main-denominator main-length)
                                   (cdr fraction))))
         (make-music 'GraceMusic
                     'element grace)))))))

%% \new Staff cause shortlived, disconnected Voice contexts
%% breaking spacing-wishes links.
\score {
  \new Staff {
    \override Score.SpacingSpanner.strict-note-spacing = ##t
    \afterGrace c'4 {c'32 c'32 }
    c'4
  }
  \layout {
    ragged-right = ##f
  }
}
