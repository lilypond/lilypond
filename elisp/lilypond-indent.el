;;; lilypond-indent.el --- Auto-indentation for lilypond code  -*- lexical-binding: t -*-
;;;;
;;;; This file is part of LilyPond, the GNU music typesetter.
;;;;
;;;; Copyright (C) 2002--2026 Han-Wen Nienhuys <hanwen@xs4all.nl>,
;;;; Copyright (C) 2003--2026 Heikki Junes <hjunes@cc.hut.fi>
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

;;; Commentary:

;; Indentation is computed from `syntax-ppss' (see lilypond-syntax.el):
;;
;;  - A line inside braces or angle brackets is indented relative to
;;    the line containing the innermost opening bracket, NOT relative to
;;    some sibling line.  A single misindented line thus cannot throw off
;;    the lines after it.
;;  - A line inside an embedded Scheme form is indented by
;;    `calculate-lisp-indent' using `scheme-indent-function', i.e. as
;;    `scheme-mode' would.
;;  - Lines starting inside a string or block comment are left alone.
;;    (Multi-line strings with left-aligned continuation lines are
;;    therefore fine; a bracket on such a continuation line counts as
;;    being on the line where the string started.)

;;; Code:

(require 'scheme)
(require 'lilypond-syntax)

(defcustom lilypond-indent-level 2
  "*Indentation of lilypond statements with respect to containing block."
  :group 'LilyPond
  :type 'integer)

(defcustom lilypond-brace-offset 0
  "*Extra indentation for lines starting with an open brace."
  :group 'LilyPond
  :type 'integer)

(defcustom lilypond-angle-offset 0
  "*Extra indentation for lines starting with an open angle bracket."
  :group 'LilyPond
  :type 'integer)

(defcustom lilypond-square-offset 0
  "*Extra indentation for lines starting with an open square bracket."
  :group 'LilyPond
  :type 'integer)

(defcustom lilypond-close-brace-offset 0
  "*Extra indentation for closing braces."
  :group 'LilyPond
  :type 'integer)

(defcustom lilypond-close-angle-offset 0
  "*Extra indentation for closing angle brackets."
  :group 'LilyPond
  :type 'integer)

(defcustom lilypond-close-square-offset 0
  "*Extra indentation for closing square brackets."
  :group 'LilyPond
  :type 'integer)

;; Scheme indentation now follows `scheme-indent-function'.
(defvar lilypond-scheme-paren-offset 0
  "Obsolete; Scheme code is indented like in `scheme-mode'.")
(defvar lilypond-close-scheme-paren-offset 0
  "Obsolete; Scheme code is indented like in `scheme-mode'.")
(make-obsolete-variable 'lilypond-scheme-paren-offset nil "2.27")
(make-obsolete-variable 'lilypond-close-scheme-paren-offset nil "2.27")

(defcustom lilypond-fancy-comments t
  "*Non-nil means distiguish between %, %%, and %%% for indentation."
  :group 'LilyPond
  :type 'boolean)

(defcustom lilypond-comment-region "%%%"
  "*String inserted by \\[lilypond-comment-region]\
 at start of each line in region."
  :group 'LilyPond
  :type 'string)

(defun lilypond-comment-region (beg-region end-region)
  "Comment/uncomment every line in the region.
Insert lilypond-comment-region at the beginning of every line in the region
or, if already present, remove it."
  (interactive "*r")
  (let ((end (make-marker)))
    (set-marker end end-region)
    (goto-char beg-region)
    (beginning-of-line)
    (if (looking-at (regexp-quote lilypond-comment-region))
	(delete-region (point) (match-end 0))
      (insert lilypond-comment-region))
    (while (and  (zerop (forward-line 1))
		 (< (point) (marker-position end)))
      (if (looking-at (regexp-quote lilypond-comment-region))
	  (delete-region (point) (match-end 0))
	(insert lilypond-comment-region)))
    (set-marker end nil)))

;;; Context predicates (thin wrappers around `syntax-ppss')

(defun lilypond-inside-string-or-comment-p ()
  "Return non-nil if point is inside a string or a comment."
  (and (nth 8 (syntax-ppss)) t))

(defun lilypond-inside-comment-p ()
  "Return non-nil if point is inside a line or block comment."
  (and (nth 4 (syntax-ppss)) t))

(defun lilypond-inside-scheme-p ()
  "Return non-nil if point is inside an embedded Scheme form."
  (let ((open (nth 1 (syntax-ppss))))
    (and open (eq (char-after open) ?\() t)))

;;; Indentation

(defun lilypond--logical-indentation (pos)
  "Return the indentation of the line containing POS.
If that line starts inside a string, use the line where that string
starts instead (and so on, for strings that continue over several lines)."
  (save-excursion
    (goto-char pos)
    (beginning-of-line)
    (let (start)
      (while (and (nth 3 (syntax-ppss))
                  (setq start (nth 8 (syntax-ppss))))
        (goto-char start)
        (beginning-of-line)))
    (current-indentation)))

(defun lilypond--scheme-indent (state)
  "Return the indentation of the current line, which is inside Scheme.
STATE is the `syntax-ppss' state at the beginning of the line."
  (let* ((opens (reverse (nth 9 state)))  ; innermost first
         (start (car opens)))
    ;; Find the outermost Scheme paren of the contiguous chain.
    (catch 'done
      (dolist (p (cdr opens))
        (if (eq (char-after p) ?\()
            (setq start p)
          (throw 'done nil))))
    (let* ((lisp-indent-function #'scheme-indent-function)
           (parse-sexp-ignore-comments t)
           (indent (calculate-lisp-indent start)))
      (if (consp indent) (car indent) indent))))

(defun lilypond-calculate-indent ()
  "Return appropriate indentation for current line as lilypond code.
In the usual case returns an integer: the column to indent to.
Returns nil if the line starts inside a string or a block comment,
meaning that its indentation should be left alone."
  (save-excursion
    (beginning-of-line)
    (let* ((state (syntax-ppss))
           (open (nth 1 state)))
      (cond
       ((nth 3 state) nil)              ; inside a string
       ((nth 4 state) nil)              ; inside a block comment
       ((null open) 0)                  ; top level
       ((eq (char-after open) ?\()      ; embedded Scheme
        (lilypond--scheme-indent state))
       (t
        (skip-chars-forward " \t")
        (let* ((base (lilypond--logical-indentation open))
               (c (char-after))
               (closer (or (and (eq c ?#) (eq (char-after (1+ (point))) ?}))
                           (and c (eq (syntax-class (syntax-after (point))) 5)))))
          (if closer
              (+ base (cond ((or (eq c ?}) (eq c ?#)) lilypond-close-brace-offset)
                            ((eq c ?>) lilypond-close-angle-offset)
                            ((eq c ?\]) lilypond-close-square-offset)
                            (t 0)))
            (+ base lilypond-indent-level
               (cond ((eq c ?{) lilypond-brace-offset)
                     ((eq c ?<) lilypond-angle-offset)
                     ((eq c ?\[) lilypond-square-offset)
                     (t 0))))))))))

(defun lilypond--adjust-for-comment (indent)
  "Return INDENT, adjusted if the current line starts with a comment.
This implements `lilypond-fancy-comments'."
  (save-excursion
    (back-to-indentation)
    (cond ((not lilypond-fancy-comments) indent)
          ((or (eobp) (not (eq (char-after) ?%))
               ;; `%' is a symbol constituent in Scheme.
               (eq (syntax-class (syntax-after (point))) 3))
           indent)
          ((looking-at "%%%\\|%{\\|%}") 0)
          ((looking-at "%%") indent)
          (t comment-column))))

(defun lilypond-indent-line ()
  "Indent current line as lilypond code."
  (let ((indent (lilypond-calculate-indent))
        (pos (- (point-max) (point))))
    (when indent
      (setq indent (lilypond--adjust-for-comment indent))
      (indent-line-to indent)
      ;; If point was in the text (not the indentation), keep it there.
      (when (> (- (point-max) pos) (point))
        (goto-char (- (point-max) pos))))))

(defun lilypond-electric-close-paren ()
  "Insert a closing bracket; reindent if it starts the line, and blink."
  (interactive)
  (self-insert-command 1)
  (when (save-excursion
          (skip-chars-backward ">}]")
          (skip-chars-backward "#")
          (skip-chars-backward " \t")
          (bolp))
    (indent-according-to-mode))
  (when blink-matching-paren
    (ignore-errors (blink-matching-open))))

;;; Filling

(defun lilypond--fill-comment (justify start)
  "Fill the line comment at point.
START is the position of its comment starter, `%' or `;'."
  (let* ((scheme (eq (char-after start) ?\;))
         (comment-start (if scheme ";" "%"))
         (comment-start-skip (if scheme ";+\\s-*" "%+\\s-*"))
         (comment-end "")
         (fill-paragraph-function nil)
         (fill-paragraph-handle-comment t))
    (fill-paragraph justify)
    t))

(defun lilypond--fill-enclosed (justify start closer)
  "Fill the text of the string or block comment that begins at START.
CLOSER is the string that ends it.  The delimiters are left alone, and
so is the first line when point is on a later one, so that a
continuation can be filled without touching what precedes it.  Filling
is adaptive: the prefix of the lines is taken from the text itself."
  (let* ((point-pos (point))
         (open-len (if (eq (char-after start) ?\") 1 2))
         (start-eol (save-excursion (goto-char start) (line-end-position)))
         (end (save-excursion
                (goto-char start)
                (condition-case nil
                    (progn (if (eq (char-after start) ?\")
                               (forward-sexp 1)
                             (forward-comment 1))
                           (point))
                  (scan-error (point-max)))))
         (beg (+ start open-len)))
    ;; Leave out the closing delimiter, if the construct has one.
    (when (and (>= (- end (length closer)) beg)
               (string-equal (buffer-substring-no-properties
                              (- end (length closer)) end)
                             closer))
      (setq end (- end (length closer))))
    ;; Preserve the first line when filling a continuation.
    (when (> point-pos start-eol)
      (setq beg (min end (1+ start-eol))))
    (when (< beg end)
      (let ((trailing-space (memq (char-before end) '(?\s ?\t ?\n)))
            (end-marker (copy-marker end t)))
        (save-restriction
          (narrow-to-region beg end)
          (let ((fill-paragraph-function nil)
                (fill-paragraph-handle-comment nil))
            (fill-paragraph justify)))
        ;; Filling strips trailing space, which would change the
        ;; contents of a string or glue the closing delimiter on.
        (when (and trailing-space
                   (not (memq (char-before end-marker) '(?\s ?\t ?\n))))
          (save-excursion
            (goto-char end-marker)
            (insert " ")))
        (set-marker end-marker nil)))
    t))

(defun lilypond-fill-paragraph (&optional justify)
  "Fill comments and strings, but never LilyPond or Scheme code."
  (let* ((state (syntax-ppss))
         (start (nth 8 state)))
    (cond
     ;; Block comments: `%{ ... %}' and Scheme's `#| ... |#'.
     ((and (nth 4 state) (nth 7 state))
      (lilypond--fill-enclosed justify start
                               (if (eq (char-after start) ?%) "%}" "|#")))
     ;; Line comments, whether LilyPond or Scheme.
     ((nth 4 state) (lilypond--fill-comment justify start))
     ;; Strings, whether LilyPond or Scheme.
     ((nth 3 state) (lilypond--fill-enclosed justify start "\""))
     ;; Code: do nothing.
     (t t))))

(defun lilypond--no-break-in-scheme-p ()
  "Non-nil if point is in Scheme code, outside strings and comments.
For `fill-nobreak-predicate': auto-fill wraps music and text, but does
not break Scheme code."
  (let ((state (syntax-ppss)))
    (and (not (nth 8 state))
         (let ((open (nth 1 state)))
           (and open (eq (char-after open) ?\()))
         t)))

(provide 'lilypond-indent)
;;; lilypond-indent.el ends here
