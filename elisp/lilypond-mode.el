;;; lilypond-mode.el --- Major mode for editing GNU LilyPond music scores  -*- lexical-binding: t -*-
;;;;
;;;; This file is part of LilyPond, the GNU music typesetter.
;;;;
;;;; Copyright (C) 1999--2026 Jan Nieuwenhuizen <janneke@gnu.org>
;;;; Changed 2001--2003 Heikki Junes <heikki.junes@hut.fi>
;;;;    * Add PS-compilation, PS-viewing and MIDI-play (29th Aug 2001)
;;;;    * Keyboard shortcuts (12th Sep 2001)
;;;;    * Inserting tags, inspired on sgml-mode (11th Oct 2001)
;;;;    * Autocompletion & Info (23rd Nov 2002)
;;;; Changed 2024 Yiyu Zhou <yiyu@yiyuzhou.io>
;;;;    * Change all prefixes to lowercase to follow the Elisp convention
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

;; Major mode for LilyPond input files.  The pieces:
;;
;;  lilypond-syntax.el     syntax table and context tracking (music, Scheme,
;;                         strings, comments, `#{ ... #}')
;;  lilypond-indent.el     indentation
;;  lilypond-font-lock.el  highlighting
;;  lilypond-compile.el    compiling, viewing the PDF, playing MIDI
;;  lilypond-what-beat.el  beat counting within a bar
;;  lilypond-dictionary.el keywords and tags, read from lilypond-words.el
;;  lilypond-words.el      generated list of keywords and tags
;;
;; See lilypond-init.el for how to set up Emacs to use this mode.

;;; Code:

(require 'easymenu)
(require 'imenu)
(require 'cl-lib)
(require 'lilypond-syntax)
(require 'lilypond-compile)
(require 'lilypond-dictionary)

(require 'lilypond-font-lock)
(require 'lilypond-indent)
(require 'lilypond-what-beat)

;;; Completion

(defun lilypond-completion-at-point ()
  "Complete the LilyPond keyword or identifier at point.
For use in `completion-at-point-functions'."
  (let* ((end (point))
         (beg (save-excursion (skip-chars-backward "A-Za-z\\\\") (point))))
    (when (< beg end)
      (list beg
            (save-excursion (skip-chars-forward "A-Za-z") (point))
            (mapcar #'car lilypond--dictionary)))))

;;; Insert tag

(defvar lilypond-insert-tag-current ""
  "The last command selected from the LilyPond Insert tag menu.")

(defun lilypond-insert-tag-current (&optional word)
  "Insert the current tag, first making WORD the current tag if given."
  (interactive)
  (when word
    (setq lilypond-insert-tag-current word))
  (if (member lilypond-insert-tag-current lilypond-menu-keywords)
      (lilypond-insert-tag)
    (message "No tag was selected from the LilyPond > Insert tag menu.")))

(defun lilypond-insert-tag ()
  "Insert the template of the current tag.
The templates are defined in lilypond-words.el.  If the region is active
the tag is put around it.  Template tokens: `%' asks for arguments, `_'
marks where the text after the region goes, `\\?' and `\\!' start and end
a part that is asked about before inserting, `\\n' is a newline."
  (interactive)
  (let* ((word lilypond-insert-tag-current)
         (entry (assoc word lilypond--dictionary))
         (distance (if (use-region-p)
                       (- (region-end) (region-beginning))
                     0))
         (query nil)
         (mark-pos nil))
    (when entry
      (when (use-region-p)
        (goto-char (region-beginning)))
      (insert word)
      (dolist (token (nth 2 entry))
        (cond
         ((string-equal token "%")
          (insert " " (read-string "Give Arguments: ")))
         ((string-equal token "_")
          (setq mark-pos (point))
          (goto-char (+ mark-pos distance)))
         ((string-equal token "\\?") (setq query t))
         ((string-equal token "\\!") (setq query nil))
         ((string-equal token "\\n")
          (unless query
            (lilypond-indent-line)
            (insert "\n")
            (lilypond-indent-line)))
         ((string-equal token "{")
          (unless query (insert " { ")))
         ((string-equal token "}")
          (unless query (insert " } ")))
         ((not query) (insert token))
         ((y-or-n-p (concat "Proceed with `" token "'? "))
          (insert token)
          (setq query nil))))
      (when mark-pos
        (goto-char mark-pos)))))

;;; Info

(defun lilypond-info ()
  "Launch Info for the LilyPond notation reference."
  (interactive)
  (info "lilypond-notation"))

(defun lilypond-music-glossary-info ()
  "Launch Info for the music glossary."
  (interactive)
  (info "music-glossary"))

(defun lilypond-internals-info ()
  "Launch Info for the LilyPond internals reference."
  (interactive)
  (info "lilypond-internals"))

(defun lilypond-info-index-search ()
  "Look up the word at point in the index of the LilyPond notation reference."
  (interactive)
  (let ((str (save-excursion
               (let ((beg (progn (skip-chars-backward "A-Za-z\\\\") (point))))
                 (skip-chars-forward "\\\\")
                 (skip-chars-forward "A-Za-z")
                 (buffer-substring-no-properties
                  (min (point) (max beg (point-min))) (point))))))
    (when (string-prefix-p "\\" str)
      (setq str (substring str 1)))
    (lilypond-info)
    (Info-index str)))

;;; Keymap and menu

(defvar lilypond-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "\C-c\C-l" #'lilypond-compile)
    (define-key map "\C-c\C-v" #'lilypond-compile-and-view)
    (define-key map "\C-c\C-s" #'lilypond-view)
    (define-key map "\C-c\C-k" #'lilypond-kill-compile)
    (define-key map "\C-cx"    #'lilypond-set-executable)
    (define-key map [(control c) return] #'lilypond-midi-play)
    (define-key map [(control c) (control return)] #'lilypond-midi-play-all)
    (define-key map "\C-cb" #'lilypond-what-beat)
    (define-key map "\C-cf" #'font-lock-fontify-buffer)
    (define-key map "\C-ci" #'lilypond-insert-tag-current)
    (define-key map "\C-c;" #'lilypond-comment-region)
    (define-key map "\C-c\t" #'lilypond-info-index-search)
    (define-key map ")" #'lilypond-electric-close-paren)
    (define-key map ">" #'lilypond-electric-close-paren)
    (define-key map "}" #'lilypond-electric-close-paren)
    (define-key map "]" #'lilypond-electric-close-paren)
    (define-key map "|" #'lilypond-electric-bar)
    (define-key map [backtab] #'completion-at-point)
    map)
  "Keymap used in `lilypond-mode' buffers.")

(defun lilypond--insert-tag-menu ()
  "Return the items of the Insert tag menu.
A long list of tags is split into parts."
  (let* ((words lilypond-menu-keywords)
         (n (length words))
         (items (mapcar (lambda (w)
                          (vector w `(lilypond-insert-tag-current ,w)
                                  :style 'radio
                                  :selected `(equal lilypond-insert-tag-current ,w)))
                        words)))
    (if (<= n 12)
        items
      (let ((size (round (sqrt n))) parts)
        (while items
          (let* ((part (cl-subseq items 0 (min size (length items))))
                 (first (aref (car part) 0))
                 (last (aref (car (last part)) 0)))
            (setq items (nthcdr size items))
            (push (cons (concat (substring first 0 (min 7 (length first)))
                                " ... "
                                (substring last 0 (min 7 (length last))))
                        part)
                  parts)))
        (nreverse parts)))))

(easy-menu-define lilypond-mode-menu lilypond-mode-map
  "Menu used in LilyPond mode."
  `("LilyPond"
    ["Compile" lilypond-compile]
    ["Compile and View" lilypond-compile-and-view]
    ["View" lilypond-view]
    ["Kill Compile" lilypond-kill-compile]
    ["Set lilypond Program..." lilypond-set-executable]
    "-----"
    ["Play MIDI (toggle)" lilypond-midi-play]
    ["Play All MIDI" lilypond-midi-play-all]
    "-----"
    ,(cons "Insert tag"
           (append (list ["Previously selected" lilypond-insert-tag-current t]
                         "-----")
                   (lilypond--insert-tag-menu)))
    ("Miscellaneous"
     ["Complete" completion-at-point]
     ["(Un)comment Region" lilypond-comment-region]
     ["Refontify buffer" font-lock-fontify-buffer]
     ["What beat" lilypond-what-beat]
     ["Index menu" imenu-add-menubar-index])
    ("Info"
     ["LilyPond" lilypond-info]
     ["LilyPond index-search" lilypond-info-index-search]
     ["Music Glossary" lilypond-music-glossary-info]
     ["LilyPond internals" lilypond-internals-info])))

;;; The mode

(defconst lilypond-imenu-generic-re
  (concat "^\\([[:alpha:][:nonascii:]]+"
          "\\(?:[-_][[:alpha:][:nonascii:]]+\\)*\\)[ \t]*=")
  "Regexp matching definitions of identifiers.")

(defvar lilypond-imenu-generic-expression
  (list (list nil lilypond-imenu-generic-re 1))
  "Expression for imenu.")

(define-derived-mode lilypond-mode prog-mode "LilyPond"
  "Major mode for editing LilyPond music files.

Fontification, indentation and bracket matching understand music, lyrics,
embedded Scheme (`#(...)', `$(...)') and music in Scheme (`#{ ... #}').
Compiling, viewing the PDF and playing MIDI are separate commands, so
recompiling does not disturb the viewer.

\\{lilypond-mode-map}"
  (setq-local font-lock-defaults '(lilypond-font-lock-keywords))
  (setq-local font-lock-keywords-only nil)
  (setq-local font-lock-multiline t)
  (setq-local paragraph-separate "^[ \t]*$")
  (setq-local paragraph-start "^[ \t]*$")
  (setq-local comment-start "%")
  (setq-local comment-start-skip "%{? *")
  (setq-local comment-end "")
  (setq-local indent-line-function #'lilypond-indent-line)
  (setq-local fill-paragraph-function #'lilypond-fill-paragraph)
  (add-hook 'fill-nobreak-predicate #'lilypond--no-break-in-scheme-p nil t)
  (setq-local imenu-generic-expression lilypond-imenu-generic-expression)
  (add-hook 'completion-at-point-functions #'lilypond-completion-at-point nil t)
  ;; Static syntax table plus context dependent `syntax-table' properties.
  (lilypond-syntax-setup))

(provide 'lilypond-mode)
;;; lilypond-mode.el ends here
