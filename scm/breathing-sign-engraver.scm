;;;; This file is part of LilyPond, the GNU music typesetter.
;;;;
;;;; Copyright (C) 2022--2026 Dan Eble <nine.fierce.ballads@gmail.com>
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

(define-public (Breathing_sign_engraver context)
  (let ((grob #f))
    (make-engraver
     (listeners
      ;; Breath marks are implemented with silent "last mark wins" semantics.
      ((breathing-event engraver event)
       ;; listeners aren't affected by skipTypesetting, process-music would
       ;; have been.  We create the grob in the listener instead of
       ;; process-music in order to have a chance to have properties
       ;; established and grob announcements happen before the action of
       ;; Change_iterator may change both to a different parent context.  But
       ;; since the final word about the state of skipTypesetting may happen
       ;; after our listening call, we must be prepared to remove it again at
       ;; the end of the timestep.
       ;;
       ;; If skipTypesetting is set before the acknowledgment phase, the
       ;; acknowledgment phase does not happen and the grob stays queued until
       ;; we can suicide it at the end of the timestep.  After that, it has no
       ;; interfaces any more that would make it turn up at any listener, so it
       ;; quietly leaves the acknowledgment queues at the first opportunity.
       (if grob
           (ly:grob-suicide! grob))
       (set! grob #f)
       (let ((b-type (ly:context-property context 'breathMarkType)))
         (if (symbol? b-type)
             (begin
               (set! grob (ly:engraver-make-grob
                           engraver 'BreathingSign event))
               (ly:breathing-sign::set-breath-properties
                grob context b-type))))))

     ((stop-translation-timestep engraver)
      (if (and grob (ly:context-property context 'skipTypesetting #f))
          (ly:grob-suicide! grob))
      (set! grob #f)))))

(ly:register-translator
 Breathing_sign_engraver 'Breathing_sign_engraver
 '((grobs-created . (BreathingSign))
   (events-accepted . (breathing-event))
   (properties-read . (breathMarkType))
   (properties-written . ())
   (description . "Notate breath marks.")))
