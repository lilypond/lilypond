;;;; lilypond-font-lock.el --- syntax coloring for LilyPond mode  -*- lexical-binding: t -*-
;;;;
;;;; This file is part of LilyPond, the GNU music typesetter.
;;;;
;;;; Copyright (C) 1997--2026 Han-Wen Nienhuys <hanwen@xs4all.nl>,
;;;; Copyright (C) 2001--2026 Heikki Junes <hjunes@cc.hut.fi>
;;;; Copyright (C) 2024--2026 Yiyu Zhou <yiyu@yiyuzhou.io>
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
;;
;; Author: 2001-2006: Heikki Junes
;;  * Emacs-mode: new keywords, reserved words, identifiers, notenames, 
;;    some dynamics and brackets are font-lock-keywords
;;  * context-dependent syntax-tables
;; Author: 1997: Han-Wen Nienhuys
;; Author: 1995-1996 Barry A. Warsaw
;;         1992-1994 Tim Peters
;; Created:       Feb 1992
;; Version:       2.9.29
;; Last Modified: 11NOV2006
;; Keywords: lilypond languages music notation

;; This started out as a cannabalised version of python-mode.el, by hwn
;; For changes see the LilyPond ChangeLog
;;

;; Fontification is context dependent: music, lyrics, embedded Scheme,
;; strings and comments each get their own treatment.  The context at a
;; position is derived from `syntax-ppss' (see lilypond-syntax.el), and
;; every rule is wrapped in a matcher that only accepts matches in the
;; contexts where the rule is meaningful.  Strings and comments are
;; fontified from the syntax table.  Embedded Scheme is highlighted with
;; the rules of `scheme-mode'.

(require 'scheme)
(require 'lilypond-syntax)

;;; Context detection

(defconst lilypond--lyrics-prefix-re
  (concat "\\\\\\(?:lyricmode\\|lyrics\\|addlyrics"
          "\\|lyricsto[ \t\n]+\\(?:\"[^\"]*\"\\|[^ \t\n{]+\\)\\)"
          "[ \t\n]*")
  "Regexp matching what precedes the opening brace of a lyrics block.")

(defun lilypond--lyrics-brace-p (open)
  "Return non-nil if the brace at OPEN starts a block of lyrics."
  (and (eq (char-after open) ?{)
       (save-excursion
         (goto-char open)
         (looking-back lilypond--lyrics-prefix-re
                       (max (point-min) (- open 300))))))

(defun lilypond--context (pos)
  "Return the lexical context at POS.
One of `string', `comment', `scheme', `lyrics' or `music'.
Point and the match data are left alone."
  (save-excursion
   (save-match-data
    (lilypond--context-1 pos))))

(defun lilypond--context-1 (pos)
  "Do the work of `lilypond--context' for POS."
  (let ((s (syntax-ppss pos)))
    (cond ((nth 3 s) 'string)
          ((nth 4 s) 'comment)
          ;; The opening parenthesis of a Scheme form is itself Scheme.
          ((and (memq (char-after pos) '(?\( ?\)))
                (memq (syntax-class (syntax-after pos)) '(4 5)))
           'scheme)
          (t
           (let ((open (nth 1 s)))
             (cond ((and open (eq (char-after open) ?\()) 'scheme)
                   ((let (found)
                      (dolist (p (nth 9 s))
                        (when (lilypond--lyrics-brace-p p) (setq found t)))
                      found)
                    'lyrics)
                   (t 'music)))))))

(defconst lilypond--identifier-continues-re
  "[[:alpha:][:nonascii:]]\\|[-_][[:alpha:][:nonascii:]]"
  "Text that continues an identifier whose first part was just matched.
LilyPond identifiers consist of letters (including non-ASCII ones) with
single hyphens or underscores allowed between letters.  So `a-list' is
an identifier, while `a--' and `a__' are the note `a' followed by two
characters that are not part of a name.")

(defun lilypond--matcher (regexp accept &optional offset reject-after)
  "Return a font-lock matcher for REGEXP restricted to contexts in ACCEPT.
The context is determined at the beginning of the match plus OFFSET.
A match directly followed by text matching REJECT-AFTER is skipped."
  (lambda (limit)
    (let (found stop)
      (while (and (not found) (not stop)
                  (re-search-forward regexp limit t))
        (cond
         ((and (memq (save-match-data
                       (lilypond--context (+ (match-beginning 0) (or offset 0))))
                     accept)
               (not (and reject-after (looking-at reject-after))))
          (setq found t))
         ((= (match-beginning 0) (match-end 0))
          (if (< (point) limit) (forward-char 1) (setq stop t)))))
      found)))

(defun lilypond--rule (regexp accept &rest highlight)
  "Make a font-lock rule from REGEXP, ACCEPT and the HIGHLIGHT spec."
  (cons (lilypond--matcher regexp accept) highlight))

(defun lilypond--lyrics-text-matcher (limit)
  "Font-lock matcher for the text between the braces of a lyrics block."
  (let (found)
    (while (and (not found)
                (re-search-forward (concat lilypond--lyrics-prefix-re "{")
                                   limit t))
      (let ((open (1- (point))))
        (when (memq (save-match-data (lilypond--context (match-beginning 0)))
                    '(music lyrics))
          (let ((close (save-match-data
                         (ignore-errors (scan-lists open 1 0)))))
            (when (and close (> (- close open) 2))
              (set-match-data (list (1+ open) (1- close)))
              (goto-char (1- close))
              (setq found t))))))
    found))

;;; Rules

(defun lilypond--symbolize-regexp (re)
  "Make RE use symbol, not word, constituents.
`scheme-mode' matches identifiers with `\\sw' and `\\>', which stop at a
hyphen once `-' is a symbol constituent, giving partly highlighted names
like `define-public' or `my-func'."
  (let ((case-fold-search nil))
    (setq re (replace-regexp-in-string (regexp-quote "\\sw") "\\(?:\\sw\\|\\s_\\)" re t t))
    (setq re (replace-regexp-in-string (regexp-quote "\\>") "\\_>" re t t))
    (replace-regexp-in-string (regexp-quote "\\<") "\\_<" re t t)))

(defconst lilypond--scheme-font-lock-keywords
  (mapcar (lambda (entry)
            (if (stringp (car-safe entry))
                (cons (lilypond--matcher
                       (lilypond--symbolize-regexp (car entry)) '(scheme) 1)
                      (cdr entry))
              entry))
          scheme-font-lock-keywords-2)
  "The rules of `scheme-mode', restricted to Scheme regions.")

(defconst lilypond-font-lock-keywords
  (let* ((kwregex (mapconcat (lambda (x) (concat "\\" x))  lilypond-keywords "\\|"))
	 (iregex (mapconcat (lambda (x) (concat "\\" x))  lilypond-identifiers "\\|"))
	 (ncrwregex (mapconcat #'identity
                               ;; Longest first, so that `cis' wins over `c'.
                               (sort (copy-sequence lilypond-non-capitalized-reserved-words)
                                     (lambda (a b) (> (length a) (length b))))
                               "\\|"))
	 (rwregex (mapconcat (lambda (x) (concat "" x))  lilypond-Capitalized-Reserved-Words "\\|"))
	 (duration "\\([ \t]*\\(128\\|6?4\\|3?2\\|16?\\|8\\)[.]*\\([ \t]*[*][ \t]*[0-9]+\\(/[1-9][0-9]*\\)?\\)?\\)")
	 (longduration "\\([ \t]*\\(\\\\\\(longa\\|breve\\|maxima\\)\\)[.]*\\([ \t]*[*][ \t]*[0-9]+\\(/[1-9][0-9]*\\)?\\)?\\)")
         ;; Contexts in which rules apply.
         (music '(music lyrics))        ; music and lyrics
         (notes '(music))               ; music only, not lyrics
         (code '(music lyrics scheme))) ; anywhere but strings and comments
    (append
     (list
;; Fonts in use (from GNU Emacs Lisp Reference Manual, elisp.ps):
;; font-lock- (c)omment / (s)tring / (k)eyword / (b)uiltin / (f)unction-name /
;;            (v)ariable-name / (t)ype / co(n)stant / (w)arning -face

;; ... identifiers (defined above, see iregex)
      (lilypond--rule (concat "\\(\\([_^-]?\\(" iregex "\\)\\)+\\)\\($\\|[] \t(~{}>\\\\_()^*-]\\)")
                      music 1 'font-lock-function-name-face)

;; ... keywords (defined above, see kwregex)
      (lilypond--rule (concat "\\(\\([_^-]?\\(" kwregex "\\)\\)+\\)\\($\\|[] \t(~{}>\\\\_()^*-]\\)")
                      music 1 'font-lock-keyword-face)

;; ... user defined identifiers, roughly  \[a-zA-Z]+ with single - or _ in between.
      (lilypond--rule "\\([_^-]?\\\\\\([a-zA-Z[:nonascii:]]\\(?:[-_]?[a-zA-Z[:nonascii:]]\\)*\\)\\)"
                      music 1 'font-lock-constant-face)

;; ... the left side of '=' -mark
      (lilypond--rule "\\([_a-zA-Z.0-9-]+\\)[ \t]*=[ \t]*" notes 1 'font-lock-variable-name-face)

;; ... the right side of '=' -mark
      (lilypond--rule "[ \t]*=[ \t]*\\([_a-zA-Z.0-9-]+\\)" notes 1 'font-lock-variable-name-face)

;; ... the grob path after \override, \revert, \overrideProperty (and \temporary
;;     ones), e.g. Stem.cross-staff or Voice.Stem.thickness.  Without
;;     this, only \override got it, through the `=' rules above.
      (lilypond--rule (concat "\\\\\\(?:override\\|revert\\|overrideProperty\\)[ \t\n]+"
                              "\\([A-Z][A-Za-z]*"
                              "\\(?:\\.[A-Za-z][-_A-Za-z0-9]*\\)*\\)")
                      notes 1 'font-lock-variable-name-face)

;; ... the path after \tweak: an optional grob name, then the property and
;;     subproperties, e.g. `color', `Stem.thickness', `bound-details.left.text'
      (lilypond--rule (concat "\\\\tweak[ \t\n]+"
                              "\\([A-Za-z][-_A-Za-z0-9]*\\(?:\\.[A-Za-z][-_A-Za-z0-9]*\\)*\\)")
                      notes 1 'font-lock-variable-name-face)

;; ... the context property name after \set, \unset, \pushContextProperty,
;;     \popContextProperty, with optional context: Staff.harmonicDots
      (lilypond--rule (concat "\\\\\\(?:set\\|unset\\|pushContextProperty\\|popContextProperty\\)[ \t\n]+"
                              "\\(\\(?:[A-Z][A-Za-z]*\\.\\)?[A-Za-z][-_A-Za-z0-9]*\\)")
                      notes 1 'font-lock-variable-name-face)

;; ... reserved words (defined above, see rwregex)
      (lilypond--rule (concat "\\(" rwregex "\\)") music 0 'font-lock-variable-name-face)

;; ... note or rest with (an accidental and) a duration, e.g., b,?16.*3/4
      (cons (lilypond--matcher
             (concat "\\(^\\|[ <{[/~(!)\t\\|]\\)\\(\\(\\(" ncrwregex "\\)[,']*[?!]?\\|[srR]\\)" duration "?\\)")
             notes 0 lilypond--identifier-continues-re)
            '(2 font-lock-type-face))

;; "on top", ... notes and rests with a long duration
      (cons (lilypond--matcher
             (concat "\\(^\\|[ <{[/~(!)\t\\|]\\)\\(\\(\\(" ncrwregex "\\)[,']*[?!]?\\|[srR]\\)" longduration "\\)")
             notes 0 lilypond--identifier-continues-re)
            '(2 font-lock-type-face t))

;; "on top", ... lyrics: the text between the braces of \lyricmode {...},
;;               \addlyrics {...}, \lyricsto "x" {...}.  Only where nothing
;;               else has fontified it.
      (cons #'lilypond--lyrics-text-matcher '(0 font-lock-string-face keep))

;; "on top", ... horizontal grouping, also as postfix syntax '-*':
;;               - brackets '{[]}'
;;               - ties '~'
;;               - ligatures \[, \]
      (lilypond--rule "\\(-?[][~}{]\\|\\\\[][]\\)" music 0 'font-lock-constant-face t)

;; "on top", ... vertical grouping:
;;               - '<>'-chord brackets with '\\'-voice sep., not marcato '->'
;;               - '<< a b >>8' -chords
      (lilypond--rule (concat "\\(\\(-.\\)+\\|[^-^_]\\)\\([<>]+\\(" duration "\\|" longduration "\\)?\\|\\\\\\\\\\)")
                      notes 3 'font-lock-function-name-face t)

;; "on top", ... expressional grouping, also as postfix syntax '-*':
;;               - slurs ( ), \( \), [-^_][()]
;;               - hairpins \<, \>, \!
      (lilypond--rule "\\(-?\\\\[(<!>)]\\|[-^_]?[()]\\)" music 0 'font-lock-builtin-face t)

;; Scheme in music: the `#' or `$' that introduces it, and simple data
;; such as `##t', `#3', `#'foo', `#red'.  Scheme forms `#(...)' are
;; highlighted with the rules of scheme-mode, below.
      (lilypond--rule "\\([#$]['`,@]*\\)(" code 1 'font-lock-preprocessor-face)
      (lilypond--rule "\\([#$]\\)\\(#[tf]\\)" code
                      '(1 font-lock-preprocessor-face) '(2 font-lock-constant-face))
      (lilypond--rule "\\([#$]\\)\\(['`]?[-+]?\\(?:[0-9]+\\|\\.[0-9]\\)[0-9./]*\\)" code
                      '(1 font-lock-preprocessor-face) '(2 font-lock-constant-face))
      (lilypond--rule "\\([#$]\\)\\('[A-Za-z_][^ \t\n(){}\"]*\\)" code
                      '(1 font-lock-preprocessor-face) '(2 font-lock-constant-face))
      (lilypond--rule "\\([#$]\\)\\([A-Za-z_][^ \t\n(){}\"']*\\)" code
                      '(1 font-lock-preprocessor-face) '(2 font-lock-variable-name-face))
;; ... the delimiters of music in Scheme
      (lilypond--rule "#[{}]" code 0 'font-lock-preprocessor-face t))

;; Scheme forms: scheme-mode's rules, plus a few for LilyPond.
     lilypond--scheme-font-lock-keywords
     (list
      (lilypond--rule "\\<ly:[-a-zA-Z0-9!?<>=*+/.]+" '(scheme) 0 'font-lock-builtin-face)
      (lilypond--rule (concat "(\\(define-\\(?:music-function\\|event-function\\|scheme-function"
                              "\\|void-function\\|markup-command\\|markup-list-command"
                              "\\|syntax-function\\|post-event-function\\|simple-music-function"
                              "\\|public-music-function\\)\\)\\>")
                      '(scheme) 1 'font-lock-keyword-face t)
      (lilypond--rule "#[tf]\\>" '(scheme) 0 'font-lock-constant-face))))
  "Additional expressions to fontify in LilyPond mode.")

;; define a mode-specific abbrev table for those who use such things
(defvar lilypond-mode-abbrev-table nil
  "Abbrev table in use in `lilypond-mode' buffers.")

(define-abbrev-table 'lilypond-mode-abbrev-table nil)

;; The syntax table and the context dependent syntax handling live in
;; lilypond-syntax.el.

(provide 'lilypond-font-lock)
