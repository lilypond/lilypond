;;;; lilypond-what-beat.el --- Emacs support for checking beats and bar checks.  -*- lexical-binding: t -*-
;;;;
;;;; This file is part of LilyPond, the GNU music typesetter.
;;;;
;;;; Copyright (C) 2011--2026 Trevor Daniels <t.daniels@treda.co.uk>
;;;; Copyright (C) 2024 Yiyu Zhou <yiyu@yiyuzhou.io>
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
;
; Features:
;
; -> Counts number of notes between last | and point. Adds durations of
; each note up, and returns result.
;
; -> Works well on notes and chords.
;
; -> Ignores most keywords, like \override
;
; -> Is aware of certain keywords which often contain parameters that
; look like notes, but should not be counted.
;  | a \key b \minor c    % b is not counted, but a and c are.
;
; -> Ignores Scheme expressions, which start with #
;
; -> Doesn't ignore the \times keyword. Intelligently handles triplets.
; 
;
; Caveats:
;
; -> Doesn't work on regions that aren't preceded by a |. This is because such
; notes are only delimited by a {, and what-beat can't distinguish a { that
; opens a set of notes from an internal { (say from a triplet)
;
; -> Doesn't work with << >>  expressions or nested {} expressions (unless
; {} is part of a keyword like \times)
;
; -> Keywords abutted against a note are not visible to what-beat, and 
; can therefore surreptitiosly sneak fake notes into what-beat.
; | c\glissando f       <- BAD:  the f gets counted, but shouldn't
; | c \glissando f      <- GOOD: the f gets ignored
;
; -> Does not look outside notes context. Derivation rules don't work:
; str = \notes { a8 b c d }
; \score { \notes { | e4 %{ gets counted }% \str %{gets ignored}%
;
; -> Does not handle repeats.
;
; -> Ignores \bar commands (and does not get confused by a | inside a \bar)
;

; Recognizes pitch & octave
(defvar lilypond--beat-pitch-regex "\\([a-z]+[,']*\\|<[^>]*>\\)\\(=[,']*\\)?")
; Recognizes duration
(defvar lilypond--beat-duration-regex "[ \t\n]*\\(\\(\\(128\\|6?4\\|3?2\\|16?\\|8\\)\\([.]*\\)\\)\\([ \t]*[*][ \t]*\\([0-9]+\\)\\(/\\([1-9][0-9]*\\)\\)?\\)?\\)")

; These keywords precede notes that should not be counted during beats
(defvar lilypond--beat-parm-keywords '("key" "clef" "appoggiatura" "acciaccatura" "grace"
		      "override" "revert" "glissando"))


(defun lilypond--beat-extract-match (string match-num)
  (if (null (match-beginning match-num))
      nil
    (substring string (match-beginning match-num) (match-end match-num))))


(defun lilypond--beat-add-fractions (f1 f2)
  "Adds two fractions, both are (numerator denominator)"
  (let ((result (list (+ (* (car f1) (cadr f2)) (* (car f2) (cadr f1)))
		      (* (cadr f1) (cadr f2)))))
    (dolist (divisor '(2 3 5 7))
      (setq result (lilypond--beat-reduce-fraction result divisor)))
    result))


(defun lilypond--beat-reduce-fraction (f divisor)
  "Eliminates divisor from fraction F if present"
  (while (and (= 0 (% (car f) divisor))
	      (= 0 (% (cadr f) divisor))
	      (< 1 (cadr f))
	      (< 0 (car f)))
    (setq f (list (/ (car f) divisor) (/ (cadr f) divisor))))
  f)


(defun lilypond--beat-parse-duration (duration)
  "Returns a duration string parsed as (numerator denominator)"
  (string-match lilypond--beat-duration-regex duration)
  (let ((result (list 1 (string-to-number (lilypond--beat-extract-match duration 2))))
	(dots (lilypond--beat-extract-match duration 4))
	(numerator (or (lilypond--beat-extract-match duration 6) "1"))
	(denominator (or (lilypond--beat-extract-match duration 8) "1")))
    (if (and (not (null dots)) (< 0 (string-width dots)))
	(dotimes (_ (string-width dots))
	  (setq result (list (1+ (* 2 (car result))) (* 2 (cadr result))))))
    (list (* (string-to-number numerator) (car result))
	  (* (string-to-number denominator) (cadr result)))
))

(defun lilypond--beat-walk-note-duration ()
  "Returns duration of next note, moving point past note.
If point is not before a note, returns nil
If next note has no duration, returns t"
  (let ((have-pitch (looking-at lilypond--beat-pitch-regex)))
    (if have-pitch (goto-char (match-end 0)))
    (if (not (looking-at lilypond--beat-duration-regex))
	have-pitch
      (goto-char (match-end 0))
      (lilypond--beat-parse-duration (match-string 0)))))

; returns nil if not at a comment
(defun lilypond--beat-skip-comment ()
  (if (not (char-equal ?\% (following-char)))
      nil
    (progn
      (forward-char)
      (if (char-equal ?\{ (following-char))
	  (re-search-forward "}%" nil t)
	(progn
	  (skip-chars-forward "^\n")
	  (forward-char)))
      t
)))

; returns nil if not at a quotation
(defun lilypond--beat-skip-quotation ()
  (if (not (char-equal ?\" (following-char)))
      nil
    (progn
      (forward-char)
      (skip-chars-forward "^\"")
      (forward-char)
      t
)))

; returns nil if not at a sexp
(defun lilypond--beat-skip-sexp ()
  (if (not (char-equal ?\# (following-char)))
      nil
    (progn
      (forward-char)
      (if (char-equal ?\' (following-char))
	  (forward-char))
      (if (not (char-equal ?\( (following-char)))
	  (skip-chars-forward "^ \t\n")
	(progn
	  (let ((paren 1))
	    (while (< 0 paren)
	      (forward-char)
	      (cond ((char-equal ?\( (following-char))
		     (setq paren (1+ paren)))
		    ((char-equal ?\) (following-char))
		     (setq paren (1- paren)))))
	    (forward-char)
	    t
))))))

(defun lilypond--beat-goto-note-begin ()
  ; skip anything that is not ws. And skip any comments or quotations
  (while (or (< 0 (skip-chars-forward "^ \t\n~%#\""))
	     (lilypond--beat-skip-comment)
	     (lilypond--beat-skip-quotation)
	     (lilypond--beat-skip-sexp)))
  ; Now skip anything that isn't alphanum or \. And skip comments or quotations
  (while (or (< 0 (skip-chars-forward "^A-Za-z1-9<%}#=\""))
	     (lilypond--beat-skip-comment)
	     (lilypond--beat-skip-quotation)
	     (lilypond--beat-skip-sexp)))
  ; (skip-chars-forward "^\\") Why doesn't this work?!!
  (if (char-equal ?\\ (preceding-char))
      (backward-char))
)


(defun lilypond--beat-skip-good-keywords ()
  (if (looking-at "\\\\\\([a-z]*\\)")
      (progn
	(goto-char (match-end 0))
	(if (member (match-string 1) lilypond--beat-parm-keywords)
	    (progn
	      (if (looking-at "[ \t\n]*?\\([a-z0-9_]+\\|{[^}]*}\\|\"[^\"]*\"\\)")
		  (goto-char (match-end 0))
		(error "Improper regex match: %s"
		       (buffer-substring (point) (min (point-max) (+ (point) 20))))
))))))

(defun lilypond--beat-find-measure-start ()
  "Move to the previous | outside strings and comments; return its position.
Return -1 (and do not move) if there is none."
  (let ((origin (point)) (start nil))
    (while (and (setq start (re-search-backward "|" nil t))
                (nth 8 (syntax-ppss start))))
    (or start (progn (goto-char origin) -1))))

(defun lilypond--beat-get-beat ()
  (save-excursion
    (save-restriction
      (let* ((end (point))
	     (measure-start (lilypond--beat-find-measure-start))
	     (last-dur (or (re-search-backward lilypond--beat-duration-regex 0 t) -1))
	     (duration (if (= -1 last-dur) 0 (lilypond--beat-parse-duration (match-string 0))))
	     (result '(0 1)))		; 0 in fraction form
	(if (= measure-start -1)
	    nil
	  (goto-char (1+ measure-start))
	  (lilypond--beat-goto-note-begin)
	  (while (< (point) end)
	    (let ((new-duration (lilypond--beat-walk-note-duration)))
	      (if (null new-duration)
		  (if (not (looking-at
			    (concat "\\\\t\\(?:\\(imes\\)\\|uplet\\)[ \t]*\\([0-9]+\\)/\\([0-9]+\\)\\(?:[ \t\n]"
				    lilypond--beat-duration-regex "\\)?[ \t\n]*{")))
		      (lilypond--beat-skip-good-keywords)

					; handle \times/\tuplet specially
		    (let* ((times-p (match-beginning 1))
			   (numerator (string-to-number (match-string (if times-p 2 3))))
			   (denominator (string-to-number (match-string (if times-p 3 2)))))
		      (goto-char (match-end 0))
		      (lilypond--beat-goto-note-begin)
		      (while (and (not (looking-at "}"))
				  (< (point) end))
			(setq new-duration (lilypond--beat-walk-note-duration))
			(if (null new-duration)
			    (if (looking-at "\\\\[a-z]*[ \t]*[a-z]*")
				(goto-char (match-end 0))
			      (error "Unknown text: %S %s" result(buffer-substring (point) end))))
			(if (not (eq new-duration t))
			    (setq duration new-duration))
			(setq result (lilypond--beat-add-fractions result
						    (list (* numerator (car duration))
							  (* denominator (cadr duration)))))
			(lilypond--beat-goto-note-begin))
		      (if (< (point) end)
			  (forward-char 1)))) ; skip }

		(if (not (eq new-duration t))
		    (setq duration new-duration))
		(setq result (lilypond--beat-add-fractions result duration)))
	      (lilypond--beat-goto-note-begin)))

	  result)))))

(defun lilypond-what-beat ()
  "Returns how much of a measure lies between last measaure '|' and point.
Recognizes chords, and triples."
  (interactive)
  (let ((beat (lilypond--beat-get-beat)))
    (if beat
        (message "Beat: %d/%d" (car beat) (cadr beat))
      (message "No | before point"))))

(defun lilypond-electric-bar ()
  "Indicate the number of beats in last measure when a | is inserted.
Does nothing special in strings, comments and Scheme code, and never
signals an error."
  (interactive)
  (self-insert-command 1)
  ;; `syntax-ppss' moves point, hence the `save-excursion'.
  (let ((state (save-excursion (syntax-ppss (1- (point))))))
    (unless (or (nth 8 state)
                (let ((open (nth 1 state)))
                  (and open (eq (char-after open) ?\())))
      (condition-case nil
          (save-excursion
            (save-restriction
              (backward-char)
              (let ((beat (lilypond--beat-get-beat)))
                (when beat
                  (message "Beat: %d/%d" (car beat) (cadr beat))))))
        (error nil)))))

(provide 'lilypond-what-beat)
;;; lilypond-what-beat.el ends here
