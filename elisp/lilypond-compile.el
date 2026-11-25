;;; lilypond-compile.el --- Compilation and PDF viewing for LilyPond  -*- lexical-binding: t -*-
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

;; Compiling and viewing are two independent jobs:
;;
;;  - `lilypond-compile' runs lilypond through `compilation-start' in the
;;    buffer "*LilyPond*".  Recompiling replaces only the previous compile
;;    (silently); it never touches the viewer.
;;  - `lilypond-view' starts the PDF viewer for the output file, unless a
;;    viewer for that file is already running.  Most viewers (evince,
;;    okular, zathura, mupdf --with -r...) reload a changed PDF by
;;    themselves; for those that need a nudge, set
;;    `lilypond-viewer-reload-signal'.
;;  - `lilypond-compile-and-view' compiles and, once the compile has
;;    succeeded, opens the viewer if it is not already open.
;;
;; The lilypond program can be chosen per buffer with
;; `lilypond-set-executable' (or a file/directory local value of
;; `lilypond-compile-executable'), or the whole command line edited
;; with a prefix argument to `lilypond-compile'.

;;; Code:

(require 'compile)

(defvar lilypond-lilypond-command)       ; lilypond-mode.el
(defvar lilypond-pdf-command)            ; lilypond-mode.el
(declare-function lilypond-get-master-file "lilypond-mode")

(defvar-local lilypond-compile-executable nil
  "Program (and options) used by `lilypond-compile' in this buffer.
Nil means use `lilypond-lilypond-command'.")
(put 'lilypond-compile-executable 'safe-local-variable #'stringp)

(defvar-local lilypond-compile-command-override nil
  "Full command line last entered with a prefix argument, or nil.")

(defcustom lilypond-viewer-reload-signal nil
  "Signal sent to a running viewer after a successful compile, or nil.
Use `SIGHUP' or `SIGUSR1' for viewers that reload on that signal."
  :group 'LilyPond
  :type '(choice (const :tag "None" nil) symbol))

(defcustom lilypond-compile-buffer-name "*LilyPond*"
  "Name of the buffer receiving compiler output."
  :group 'LilyPond
  :type 'string)

(defvar-local lilypond--compile-source nil
  "In a compilation buffer: the file that was compiled.")
(defvar-local lilypond--compile-view nil
  "In a compilation buffer: non-nil to open the viewer on success.")

(defun lilypond--output-file (source)
  "Return the PDF file name produced from SOURCE."
  (concat (file-name-sans-extension source) ".pdf"))

(defun lilypond--executable ()
  (or lilypond-compile-executable
      (and (boundp 'lilypond-lilypond-command) lilypond-lilypond-command)
      "lilypond"))

(defun lilypond--compile (&optional view edit)
  (let ((source (or (lilypond-get-master-file)
                    (user-error "Buffer is not visiting a file")))
        (buf (current-buffer)))
    (when (and (buffer-file-name) (buffer-modified-p))
      (save-buffer))
    (let* ((default-directory (file-name-directory (expand-file-name source)))
           (command
            (cond
             (edit (setq lilypond-compile-command-override
                         (read-shell-command
                          "LilyPond command: "
                          (or lilypond-compile-command-override
                              (concat (lilypond--executable) " "
                                      (shell-quote-argument
                                       (file-name-nondirectory source)))))))
             (t (or lilypond-compile-command-override
                    (concat (lilypond--executable) " "
                            (shell-quote-argument
                             (file-name-nondirectory source)))))))
           ;; Replace a still running compile without asking.
           (compilation-always-kill t)
           (compilation-ask-about-save nil)
           (cbuf (compilation-start command nil
                                    (lambda (_mode) lilypond-compile-buffer-name))))
      (with-current-buffer cbuf
        (setq lilypond--compile-source (expand-file-name source)
              lilypond--compile-view view))
      (ignore buf)
      cbuf)))

;;;###autoload
(defun lilypond-compile (&optional arg)
  "Compile the current LilyPond file (or its master file).
With a prefix argument, edit the whole command line first; the edited
command is remembered for this buffer."
  (interactive "P")
  (lilypond--compile nil arg))

;;;###autoload
(defun lilypond-compile-and-view (&optional arg)
  "Compile, then open the PDF viewer if it is not already running."
  (interactive "P")
  (lilypond--compile t arg))

(defun lilypond-set-executable (command)
  "Set the lilypond program used by `lilypond-compile' in this buffer to COMMAND.
An empty string restores the default, `lilypond-lilypond-command'."
  (interactive
   (list (read-string (format "lilypond program (default %s): "
                              (if (boundp 'lilypond-lilypond-command)
                                  lilypond-lilypond-command "lilypond"))
                      lilypond-compile-executable)))
  (setq lilypond-compile-executable (if (string= command "") nil command))
  (setq lilypond-compile-command-override nil)
  (message "LilyPond program: %s" (lilypond--executable)))

(defun lilypond-kill-compile ()
  "Stop the running LilyPond compile, if any.  The viewer is left alone."
  (interactive)
  (let ((buf (get-buffer lilypond-compile-buffer-name)))
    (if (and buf (get-buffer-process buf))
        (interrupt-process (get-buffer-process buf))
      (message "No LilyPond compile running"))))

;;; Viewer

(defun lilypond--viewer-process (pdf)
  "Return the live viewer process for PDF, or nil."
  (seq-find (lambda (p)
              (and (equal (process-get p 'lilypond-pdf) pdf)
                   (process-live-p p)))
            (process-list)))

(defun lilypond--start-viewer (pdf)
  (let* ((cmd (concat (if (boundp 'lilypond-pdf-command) lilypond-pdf-command "xdg-open")
                      " " (shell-quote-argument pdf)))
         (proc (start-process-shell-command
                "lilypond-viewer" " *LilyPond viewer*" cmd)))
    (process-put proc 'lilypond-pdf pdf)
    (set-process-query-on-exit-flag proc nil)
    proc))

;;;###autoload
(defun lilypond-view ()
  "Open the PDF for the current file, unless it is already open in a viewer."
  (interactive)
  (let* ((source (or (lilypond-get-master-file)
                     (user-error "Buffer is not visiting a file")))
         (pdf (expand-file-name (lilypond--output-file source))))
    (unless (file-exists-p pdf)
      (user-error "%s does not exist yet; compile first" pdf))
    (let ((proc (lilypond--viewer-process pdf)))
      (if proc
          (message "Viewer already open")
        (lilypond--start-viewer pdf)))))

(defun lilypond--after-compile (buf status)
  "`compilation-finish-functions' member: refresh or start the viewer."
  (when (and (buffer-live-p buf)
             (buffer-local-value 'lilypond--compile-source buf)
             (string-prefix-p "finished" status)
             (not (string-match-p "exited abnormally" status)))
    (let* ((pdf (lilypond--output-file
                 (buffer-local-value 'lilypond--compile-source buf)))
           (proc (lilypond--viewer-process pdf)))
      (cond
       (proc
        (when lilypond-viewer-reload-signal
          (signal-process proc lilypond-viewer-reload-signal)))
       ((and (buffer-local-value 'lilypond--compile-view buf)
             (file-exists-p pdf))
        (lilypond--start-viewer pdf))))))

(add-hook 'compilation-finish-functions #'lilypond--after-compile)

(provide 'lilypond-compile)
;;; lilypond-compile.el ends here
