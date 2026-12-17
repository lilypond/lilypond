;;; lilypond-syntax.el --- Syntax table and syntax propertization for LilyPond  -*- lexical-binding: t -*-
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

;; LilyPond mixes several lexical contexts: music, strings, comments,
;; embedded Scheme (`#(...)', `$(...)'), and music inside Scheme
;; (`#{ ... #}').  The same characters mean different things in
;; different contexts: `(' is a slur in music but a list in Scheme,
;; `;' is a comment in Scheme only, `<' and `>' are chord/simultaneous
;; brackets in music (but also articulations like `->' and hairpins
;; `\>'), and so on.
;;
;; Instead of switching syntax tables according to the cursor position,
;; this file uses ONE static syntax table (`lilypond-mode-syntax-table')
;; in which only `{' `}' are parentheses, and a `syntax-propertize-function'
;; that is a small context-tracking lexer.  It puts `syntax-table' text
;; properties on exactly those characters whose meaning differs from the
;; static table:
;;
;;  - In music: `<' and `>' that act as brackets become parentheses.
;;    The `(' after `#' or `$' (possibly with quote characters between)
;;    starts a Scheme form.
;;  - In Scheme forms: parentheses become parentheses, `;' and `#| |#'
;;    become comments, characters like `-' `_' `*' `<' become symbol
;;    constituents, `'' and `,' become quote prefixes.
;;  - `#{ ... #}' inside Scheme switches back to music.
;;
;; The result is that `syntax-ppss', `forward-sexp', `show-paren-mode',
;; `calculate-lisp-indent' etc. all see a consistent view, and the
;; indentation code in lilypond-indent.el can be written in terms of
;; `syntax-ppss'.
;;
;; The lexer is restartable: its state at the start of a chunk is
;; reconstructed from the parenthesis stack that `syntax-ppss' reports,
;; so editing does not require re-lexing from the start of the buffer.

;;; Code:

(defvar lilypond-mode-syntax-table
  (let ((st (make-syntax-table)))
    ;; Block comments `%{ ... %}' are handled natively, using comment
    ;; style `c' so that a newline (style a) does not end them.  A
    ;; character cannot be both a one-character comment starter and the
    ;; first character of a two-character one, so `%' is punctuation
    ;; here, and the propertizer turns the `%' of a line comment into a
    ;; comment starter.
    (modify-syntax-entry ?%  ". 13" st)
    (modify-syntax-entry ?\n ">" st)
    (modify-syntax-entry ?\r ">" st)
    (modify-syntax-entry ?{  "(} 2c" st)
    (modify-syntax-entry ?}  "){ 4c" st)
    (modify-syntax-entry ?\\ "\\" st)
    (modify-syntax-entry ?\" "\"" st)
    ;; Octave marks belong to the note.
    (modify-syntax-entry ?\' "w" st)
    (modify-syntax-entry ?,  "w" st)
    ;; Everything else that is a bracket or operator is punctuation;
    ;; the propertizer turns the ones that matter into parentheses.
    (dolist (c '(?$ ?& ?* ?+ ?/ ?= ?| ?- ?^ ?_ ?< ?> ?\[ ?\] ?\( ?\)))
      (modify-syntax-entry c "." st))
    st)
  "Syntax table used in `lilypond-mode' buffers.
Only braces are parentheses here; see `lilypond-syntax-propertize' for
the context dependent rest.")

(defconst lilypond--identifier-continues-re
  "[[:alpha:][:nonascii:]]\\|[-_][[:alpha:][:nonascii:]]"
  "Text that continues an identifier whose first part was just matched.
LilyPond identifiers consist of letters (including non-ASCII ones) with
single hyphens or underscores allowed between letters.  So `a-list' is
an identifier, while `a--' and `a__' are the note `a' followed by two
characters that are not part of a name.")

(defconst lilypond--syn-open-scheme  (string-to-syntax "()"))
(defconst lilypond--syn-close-scheme (string-to-syntax ")("))
(defconst lilypond--syn-open-angle   (string-to-syntax "(>"))
(defconst lilypond--syn-close-angle  (string-to-syntax ")<"))
(defconst lilypond--syn-comment      (string-to-syntax "<"))
(defconst lilypond--syn-symbol       (string-to-syntax "_"))
(defconst lilypond--syn-prefix       (string-to-syntax "'"))
(defconst lilypond--syn-fence        (string-to-syntax "!"))

(defconst lilypond--music-token-re
  (concat "\"\\|%{\\|%"
          "\\|\\\\\\(?:.\\|\n\\)"           ; backslash and the char it quotes
          "\\|[#$]['`,@]*("                 ; start of a Scheme form
          "\\|[<>{}]")
  "Tokens of interest while lexing music.")

(defconst lilypond--scheme-token-re
  (concat "\"\\|;\\|#|\\|#\\\\\\(?:.\\|\n\\)\\|#{"
          "\\|[()]\\|[{}]\\|['`,]"
          "\\|[-_*+/=<>!?:~@$&^.|%]")
  "Tokens of interest while lexing Scheme.")

(defmacro lilypond--mark (pos syntax)
  "Give the character at POS the syntax descriptor SYNTAX."
  `(put-text-property ,pos (1+ ,pos) 'syntax-table ,syntax))

(defun lilypond--skip-string (end)
  "Move point after the end of the string whose opening quote was just passed.
Stop at END if the string does not end before."
  (let (done)
    (while (not done)
      (skip-chars-forward "^\"\\\\" end)
      (cond ((>= (point) end) (setq done t))
            ((eq (char-after) ?\") (forward-char 1) (setq done t))
            (t (forward-char 2))))
    (when (> (point) end) (goto-char end))))

(defun lilypond--initial-stack (pos)
  "Reconstruct the lexer's context stack at POS from `syntax-ppss'.
The innermost context is first.  Entries are `b' (brace), `a' (angle
bracket) and `s' (Scheme parenthesis)."
  (let (stack)
    (dolist (open (nth 9 (syntax-ppss pos)))
      (push (pcase (char-after open) (?\( 's) (?< 'a) (_ 'b)) stack))
    stack))

(defun lilypond-syntax-propertize (start end)
  "Put `syntax-table' properties on the region from START to END."
  (goto-char start)
  (let ((stack (lilypond--initial-stack start))
        (case-fold-search nil))
    (while (and (< (point) end)
                (re-search-forward (if (eq (car stack) 's)
                                       lilypond--scheme-token-re
                                     lilypond--music-token-re)
                                   end t))
      (let* ((mb (match-beginning 0))
             (c (char-after mb)))
        (if (eq (car stack) 's)
            ;; ---- Scheme ----
            (cond
             ((eq c ?\") (lilypond--skip-string end))
             ((eq c ?\;)
              (lilypond--mark mb lilypond--syn-comment)
              (end-of-line))
             ((eq c ?#)
              (let ((c2 (char-after (1+ mb))))
                (cond
                 ((eq c2 ?|)
                  ;; Nestable block comment.  Use generic comment fences.
                  (lilypond--mark mb lilypond--syn-fence)
                  (let ((depth 1))
                    (while (and (> depth 0)
                                (re-search-forward "#|\\||#" end t))
                      (if (eq (char-after (match-beginning 0)) ?#)
                          (setq depth (1+ depth))
                        (setq depth (1- depth))))
                    (if (= depth 0)
                        (lilypond--mark (1- (point)) lilypond--syn-fence)
                      (goto-char end))))
                 ((eq c2 ?{) (push 'b stack))
                 (t nil))))     ; `#\x': already skipped
             ((eq c ?\()
              (lilypond--mark mb lilypond--syn-open-scheme)
              (push 's stack))
             ((eq c ?\))
              (lilypond--mark mb lilypond--syn-close-scheme)
              (pop stack))
             ((memq c '(?{ ?})) (lilypond--mark mb lilypond--syn-symbol))
             ((memq c '(?' ?` ?,)) (lilypond--mark mb lilypond--syn-prefix))
             (t (lilypond--mark mb lilypond--syn-symbol)))
          ;; ---- Music ----
          (cond
           ((eq c ?\") (lilypond--skip-string end))
           ((eq c ?%)
            (if (eq (char-after (1+ mb)) ?{)
                (unless (search-forward "%}" end t) (goto-char end))
              (lilypond--mark mb lilypond--syn-comment)
              (end-of-line)))
           ((eq c ?\\) nil)
           ((or (eq c ?#) (eq c ?$))
            (lilypond--mark (1- (point)) lilypond--syn-open-scheme)
            (push 's stack))
           ((eq c ?<)
            (lilypond--mark mb lilypond--syn-open-angle)
            (push 'a stack))
           ((eq c ?>)
            ;; `->', `^>', `_>' are articulations, not closing brackets.
            (when (and (eq (car stack) 'a)
                       (not (memq (char-before mb) '(?- ?^ ?_))))
              (lilypond--mark mb lilypond--syn-close-angle)
              (pop stack)))
           ((eq c ?{) (push 'b stack))
           ((eq c ?}) (pop stack))))))))

(defun lilypond--propertize-extend-region (start end)
  "Move START back to the beginning of the string or comment it is in.
Used in `syntax-propertize-extend-region-functions'."
  (let ((open (nth 8 (syntax-ppss start))))
    (when (and open (< open start))
      (cons open end))))

(defun lilypond-syntax-setup ()
  "Set up syntax handling in the current `lilypond-mode' buffer."
  (setq-local syntax-propertize-function #'lilypond-syntax-propertize)
  (setq-local parse-sexp-lookup-properties t)
  (add-hook 'syntax-propertize-extend-region-functions
            #'lilypond--propertize-extend-region nil t))

(provide 'lilypond-syntax)
;;; lilypond-syntax.el ends here
