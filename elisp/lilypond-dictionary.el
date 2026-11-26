;;; lilypond-dictionary.el --- LilyPond keywords and tag templates  -*- lexical-binding: t -*-
;;;;
;;;; This file is part of LilyPond, the GNU music typesetter.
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

;;; Commentary:

;; Reads lilypond-words.el and derives the word lists used for
;; highlighting, completion and the Insert tag menu.

;;; Code:

(require 'cl-lib)

;;; The dictionary of keywords and tags
;;
;; `lilypond-words.el' is generated from LilyPond itself.  It is a
;; sequence of symbols:
;;
;;     WORD                          a word that can be completed
;;     WORD - TOKEN... -             a word with an insertion template
;;
;; The tokens of a template are inserted by `lilypond-insert-tag'.

(defun lilypond--words-file ()
  "Return the file name of lilypond-words.el, found in `load-path'."
  (or (locate-library "lilypond-words.el" t)
      (progn
        (message "Warning: `lilypond-words.el' not found in `load-path'.  \
See `lilypond-init.el'.")
        nil)))

(defun lilypond--read-words (file)
  "Return the entries of the words file FILE.
Each entry is a list (WORD HAS-TEMPLATE TOKENS)."
  (let (tokens entries)
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (condition-case nil
          (while t
            (let ((x (read (current-buffer))))
              (push (if (symbolp x) (symbol-name x) (format "%s" x)) tokens)))
        (end-of-file nil)))
    (setq tokens (nreverse tokens))
    (while tokens
      (let ((word (pop tokens)) has-template template)
        (when (equal (car tokens) "-")
          (pop tokens)
          (setq has-template t)
          (while (and tokens (not (equal (car tokens) "-")))
            (push (pop tokens) template))
          (pop tokens))
        (push (list word has-template (nreverse template)) entries)))
    (nreverse entries)))

(defconst lilypond--dictionary
  (let ((file (lilypond--words-file)))
    (and file (lilypond--read-words file)))
  "Entries (WORD HAS-TEMPLATE TOKENS) read from lilypond-words.el.")

(defun lilypond--words-matching (predicate &optional default)
  "Return the dictionary words satisfying PREDICATE, without duplicates.
If there are none, return DEFAULT."
  (let (words)
    (dolist (entry lilypond--dictionary)
      (let ((word (car entry)))
        (when (and (> (length word) 0) (funcall predicate word))
          (push word words))))
    (or (delete-dups (nreverse words)) default)))

(defun lilypond--word-matches-p (regexp word &optional start)
  "Non-nil if REGEXP matches WORD entirely, from index START (default 0)."
  (let ((case-fold-search nil)
        (start (or start 0)))
    (and (string-match regexp word start)
         (= (match-beginning 0) start)
         (= (match-end 0) (length word)))))

(defconst lilypond-menu-keywords
  (let (words)
    (dolist (entry lilypond--dictionary)
      (when (nth 1 entry) (push (car entry) words)))
    (nreverse words))
  "Keywords that have an insertion template, for the Insert tag menu.")

(defconst lilypond-keywords
  (lilypond--words-matching
   (lambda (w)
     (and (> (length w) 1)
          (eq (aref w 0) ?\\)
          (lilypond--word-matches-p "[a-z-]+" w 1)
          (not (member w '("\\longa" "\\breve" "\\maxima")))))
   '("\\score"))
  "LilyPond \\keywords (lower case commands).")

(defconst lilypond-identifiers
  (lilypond--words-matching
   (lambda (w)
     (and (> (length w) 1)
          (eq (aref w 0) ?\\)
          (lilypond--word-matches-p "[a-zA-Z-]+" w 1)
          (not (string-equal (downcase w) w))))
   '("\\voiceOne"))
  "LilyPond \\Identifiers (commands with capitals).")

(defconst lilypond-Capitalized-Reserved-Words
  (lilypond--words-matching
   (lambda (w)
     (and (lilypond--word-matches-p "[a-zA-Z_]+" w)
          (not (string-equal (downcase w) w))))
   '("StaffContext"))
  "LilyPond reserved words that start with a capital, such as context names.")

(defconst lilypond-non-capitalized-reserved-words
  (lilypond--words-matching
   (lambda (w)
     (and (lilypond--word-matches-p "[a-z]+" w)
          (string-equal (downcase w) w)))
   '("c" "d" "e" "f" "g" "a" "b"))
  "LilyPond reserved words in lower case, in particular note names.")

(provide 'lilypond-dictionary)
;;; lilypond-dictionary.el ends here
