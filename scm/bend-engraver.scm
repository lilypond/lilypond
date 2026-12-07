;;;; This file is part of LilyPond, the GNU music typesetter.
;;;;
;;;; Copyright (C) 2022--2026 Han-Wen Nienhuys <hanwen@xs4all.nl>
;;;;
;;;; LilyPond is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU General Public License as published by
;;;; the Free Software Foundation, either version 3 of the License, or
;;;; (at your option) any later version.
;;;;
;;;; LilyPond is distributed in the hope that it will be useful,
;;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;;; GNU General Public License for more details.
;;;;
;;;; You should have received a copy of the GNU General Public License
;;;; along with LilyPond.  If not, see <http://www.gnu.org/licenses/>.

(define (Bend_engraver context)
  (let ((stop-moment #f)
        (start-in-grace #f)
        (fall-evts '())
        (fall-grobs '())
        (left-bound-falls '())
        (note-heads '())
        (nc-nhds '())
        (note-evts '()))
    (make-engraver
     ((start-translation-timestep engraver)
      ;; Right bound will be (NonMusical)PaperColumn, to be selected carefully.
      (when
        (and (pair? fall-grobs)
             (ly:moment? stop-moment)
             (if start-in-grace
                 ;; For falls starting in grace time, compare actual
                 ;; moments to make sure the band spans the full (grace)
                 ;; length of the main note.
                 ;; For falls starting in non-grace time, compare only
                 ;; moment-main's to make sure the fall gets terminated
                 ;; before any grace notes coming before the next note.
                 (not (ly:moment<? (ly:context-current-moment context)
                                   stop-moment))
                 (>= (ly:moment-main (ly:context-current-moment context))
                     (ly:moment-main stop-moment))))

        ;; Go ahead if conditions are matched.
        (set! stop-moment #f)
        (set! left-bound-falls fall-grobs)
        (set! fall-grobs '())
        (set! start-in-grace #f)
        (set! note-heads '())
        (set! fall-evts '())
        (set! nc-nhds '())))

     (listeners
      ((note-event engraver event)
       ;; Store all note-events, we will need them if \bendAfter is applied
       ;; to an event-chord.
       (set! note-evts (cons event note-evts))
       ;; In-chord \bendAfter needs to be catched here.
       (let* ((event-arts (ly:event-property event 'articulations #f)))
         (when event-arts
          (for-each
           (lambda (art-ev)
            (when
             (and (ly:stream-event? art-ev)
                  (memq 'bend-after-event (ly:event-property art-ev 'class)))
             (set! fall-evts (cons art-ev fall-evts))))
           event-arts))))
      ((bend-after-event engraver event #:once)
       ;; \bendAfter applied to a chord or single note can be catched here
       ;; (in-chord \bendAfter is not seen here).
       ;; Store as many bend-after-events as `note-evts', disregard other
       ;; already stored bend-after-events.
       (set! fall-evts
             (make-list (length note-evts) (ly:event-deep-copy event)))))

     ((process-music engraver)
      ;; Create BendAfter-grobs.
      (when (pair? fall-evts)
       (for-each
        (lambda (fall-evt)
         (let* ((fall-grob
                 (ly:engraver-make-grob engraver 'BendAfter fall-evt)))
          (ly:grob-set-property! fall-grob 'delta-position
                                 (and (ly:stream-event? fall-evt)
                                      (ly:event-property fall-evt 'delta-step)))
          (set! fall-grobs (cons fall-grob fall-grobs))))
        fall-evts)
       (set! fall-evts '())))

     (acknowledgers
      ((note-column-interface this-engraver grob source-engraver)
        ;; We need all note-head grobs of the note-column, in case \bendAfter is
        ;; set for an entire event-chord.
        (when (pair? fall-grobs)
         (let* ((note-heads-array (ly:grob-object grob 'note-heads #f))
                (note-hds
                 (if note-heads-array
                     (ly:grob-array->list note-heads-array)
                     '())))
          (for-each
           (lambda (nhd) (set! nc-nhds (cons nhd nc-nhds)))
           note-hds))))

      ((note-head-interface engraver grob source-engraver)
       (when (pair? fall-grobs)
        ;; Store all note-heads with \bendAfter (single heads and in-chord).
        (let* ((nhd-cause (ly:grob-property grob 'cause #f))
               (music-cause
                 (if nhd-cause
                     (ly:event-property nhd-cause 'music-cause)
                     #f))
               (music-arts
                 (if music-cause
                     (ly:prob-property music-cause 'articulations)
                     '())))
          (for-each
            (lambda (art)
              (when (memq 'bend-after-event (ly:prob-property art 'types))
                (set! note-heads (cons grob note-heads))))
            music-arts))

        ;; Store the moment when the fall should end and whether the fall is
        ;; started in grace music.
        (when (ly:stream-event? (event-cause grob))
          (let ((now (ly:context-current-moment context)))
            (set! start-in-grace (negative? (ly:moment-grace now)))
            (set! stop-moment
                  (+ now (ly:event-length (event-cause grob) now))))))))

     ((stop-translation-timestep engraver)
      (set! note-evts '())
      ;; Set right bound
      (when (pair? left-bound-falls)
       (for-each
        (lambda (lb-fall)
         (ly:spanner-set-bound!
          lb-fall
          RIGHT
          (if (ly:grob? (ly:context-property context 'currentBarLine))
              ;; don't cross a bar line!
              (ly:context-property context 'currentCommandColumn)
              (ly:context-property context 'currentMusicalColumn))))
        left-bound-falls)
       (set! left-bound-falls '()))

      ;; Set left bound and Y-parent
      (when (pair? fall-grobs)
       ;; If \bendAfter is applied to a chord, each note gets a fall, further
       ;; in-chord settings are disregarded.
       (when (eq? (length nc-nhds) (length fall-grobs))
         (set! note-heads nc-nhds)
         (set! nc-nhds '()))

       (when (pair? note-heads)
        (for-each
         (lambda (fall-grob nhd)
          (ly:spanner-set-bound! fall-grob LEFT nhd)
          (ly:grob-set-parent! fall-grob Y nhd))
         fall-grobs
         (reverse note-heads))))))))

(ly:register-translator
 Bend_engraver 'Bend_engraver
 '((events-accepted . (bend-after-event))
   (grobs-created . (BendAfter))
   (properties-read . (currentBarLine currentCommandColumn currentMusicalColumn))
   (properties-written . ())
   (description . "Create fall spanners.")))
