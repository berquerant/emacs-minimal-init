;;; minimal-init.el --- My minimal configuration of Emacs -*- lexical-binding: t -*-

;; Author: berquerant
;; Maintainer: berquerant
;; Created: 14 Jan 2023
;; Version: 0.2.7
;; Keywords: init
;; URL: https://github.com/berquerant/emacs-minimal-init

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 3, or (at
;; your option) any later version.

;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 59 Temple Place - Suite 330,
;; Boston, MA 02111-1307, USA.

;;; Commentary:

;; - Change settings of built-in packages
;; - Does not change key bindings explicitly
;; - Does not install 3rd party packages
;; - Protect function calls introduced in versions beyond Emacs version 24.4

;;; Code:

(defgroup minimal-init nil
  "Minimal configuration of Emacs."
  :prefix "minimal-init-"
  :group 'minimal-init)

(defcustom minimal-init-language-name "Japanese"
  "Language name to be set."
  :type 'string)

(defcustom minimal-init-coding-system 'utf-8
  "Coding system to be set."
  :type 'symbol)

(defcustom minimal-init-default-major-mode 'text-mode
  "Default major mode."
  :type 'symbol)

(defcustom minimal-init-gc-threshold (* 100 (expt 2 20)) ; 100 MiB
  "Number of bytes to start gc."
  :type 'integer)

(defcustom minimal-init-display-time t
  "If t then `display-time'."
  :type 'boolean)

(defcustom minimal-init-default-directory "~/"
  "Name of default directory of current buffer."
  :type 'string)

(defcustom minimal-init-quiet nil
  "If t, suppress warnings."
  :type 'boolean)

(defcustom minimal-init-font-size 120
  "Font size."
  :type 'integer)

(defun minimal-init--default-directory ()
  (expand-file-name minimal-init-default-directory))

(defun minimal-init--warning (msg)
  (unless minimal-init-quiet
    (display-warning 'minimal-init msg)))

(defmacro minimal-init--protect-function-call (f &rest do-list)
  "Run DO-LIST when (`functionp' f) and display warning if an error occurs."
  `(if (functionp ',f) (condition-case err
                           (progn ,@do-list)
                         (error (minimal-init--warning (format "Function: %s %s" (symbol-name ',f) err))))
     (minimal-init--warning (format "Function: %s not found" (symbol-name ',f)))))

(defun minimal-init--setup-display-time ()
  (when minimal-init-display-time
    (setq display-time-interval 1 ; display time every second
          display-time-string-forms '((format-time-string "%Y-%m-%d %H:%M:%S" now)))
    (display-time) ; display time on modeline
    (run-with-idle-timer 60 t #'display-time)))

(defun minimal-init--setup-interprogram-darwin-paste ()
  (shell-command-to-string "pbpaste"))

(defun minimal-init--setup-interprogram-darwin-cut (text &optional push)
  (let ((process-connection-type nil))
    (let ((proc (start-process "pbcopy" "*Messages*" "pbcopy")))
      (process-send-string proc text)
      (process-send-eof proc))))

(defun minimal-init--setup-interprogram-cut-and-paste-darwin ()
  (setq interprogram-cut-function 'minimal-init--setup-interprogram-darwin-cut
        interprogram-paste-function 'minimal-init--setup-interprogram-darwin-paste))

(defun minimal-init--setup-interprogram-cut-and-paste ()
  (setq save-interprogram-paste-before-kill t)
  (cond ((string= system-type "darwin") (minimal-init--setup-interprogram-cut-and-paste-darwin))
        ((string= system-type "gnu/linux") nil)
        (t (minimal-init--warning (format "Failed to setup interprogam cut-and-paste because OS %s not supported" system-type)))))

(defun minimal-init--calc-mode-line-position ()
    "Calculate a string for `mode-line-position'.

A: cursor position percentage
B: line number
C: max line number
D: column number
E: max column number
F: current chars
G: max chars

Format is: (A%,B/C,D/E,F/G)"
    (let* ((pp (point))
           (pmin (point-min))
           (pmax (point-max))
           (phead (progn (move-beginning-of-line 1)
                         (point)))
           (ptail (progn (move-end-of-line 1)
                         (point)))
           ;; pp: current cursor
           ;; pmin: beginning of buffer
           ;; pmax: end of buffer
           ;; phead: beginning of line
           ;; ptail: end of line
           (max-lines (count-lines pmax pmin))
           (current-lines (count-lines pp pmin))
           (max-chars pmax)
           (current-chars pp)
           (max-line-chars (- ptail phead))
           (current-line-chars (- pp phead))
           (pos-pct (* 100 (/ (float current-chars) max-chars))))

      (goto-char pp) ; return cursor to the original pos
      (format "(%d%%%%,%d/%d,%d/%d,%d/%d)"
              (round pos-pct)
              current-lines max-lines
              current-line-chars max-line-chars
              current-chars max-chars)))

(defun minimal-init--setup()
  ;;; language
  (set-language-environment minimal-init-language-name)
  (when (string= minimal-init-language-name "Japanese") ; ignore spell check for Japanese
    (with-eval-after-load 'ispell
      (add-to-list 'ispell-skip-region-alist '("[^\000-\377]+"))))
  (setq-default bidi-display-reordering nil) ; ignore the writing direction: right to left

  ;;; confing system
  (dolist (f '(set-buffer-file-coding-system
               prefer-coding-system
               set-terminal-coding-system
               set-default-coding-systems))
    (funcall f minimal-init-coding-system))
  (setq file-name-coding-system minimal-init-coding-system
        locale-coding-system minimal-init-coding-system)

  ;;; font
  (set-face-attribute 'default nil :height minimal-init-font-size) ; initial font size

  ;;; modeline
  (minimal-init--protect-function-call count-lines
                                       (setcar mode-line-position
                                               '(:eval (minimal-init--calc-mode-line-position))))

  ;;; frame
  (setq frame-title-format (format "%%f - Emacs@%s" (system-name)))

  ;;; default mode
  (setq-default major-mode minimal-init-default-major-mode) ; instead of fundamental-mode
  (setq initial-major-mode minimal-init-default-major-mode)
  (with-current-buffer (get-buffer-create "*scratch*")
    (funcall initial-major-mode))

  ;;; bars
  (menu-bar-mode -1) ; hide menu bar
  (minimal-init--protect-function-call tool-bar-mode ; hide tool bar
                                       (tool-bar-mode -1))
  (minimal-init--protect-function-call toggle-scroll-bar ; hide scroll bars
                                       (toggle-scroll-bar -1))
  (minimal-init--protect-function-call toggle-horizontal-scroll-bar ; hide horizontal scroll bars
                                       (toggle-horizontal-scroll-bar -1))

  ;;; linum
  (minimal-init--protect-function-call global-display-line-numbers-mode ; show line nunbers
                                       (global-display-line-numbers-mode 1))
  (line-number-mode 1)
  (column-number-mode 1) ; show column number
  ;; no realistic limits to display linum
  (setq line-number-display-limit 100000
        line-number-display-limit-width 50)

  ;;; eval
  (setq eval-expression-print-length nil ; no limit for printing evaluated value
        eval-expression-print-level nil
        eval-expression-print-maximum-character nil
        max-lisp-eval-depth 1600 ; recursion limit
        read-process-output-max (* 1024 1024))

  ;;; garbage collection
  (setq gc-cons-threshold minimal-init-gc-threshold ; reduce gc frequency
        gc-cons-percentage 1
        garbage-collection-messages nil) ; hide gc message

  ;;; history
  (setq history-delete-duplicates t
        history-length 1000 ; minibuffer history
        message-log-max 10000
        completion-ignore-case t
        kill-ring-max 200) ; copy history
  (savehist-mode 1) ; save minibuffer history
  (winner-mode 1) ; save window configurations

  ;;; yes or no query
  (fset 'yes-or-no-p 'y-or-n-p) ; convert yes/no query into y/n
  (setq confirm-kill-emacs 'y-or-n-p)

  ;;; compile
  (setq compilation-scroll-output t ; tail when compile
        package-native-compile t) ; version:28.1

  ;;; tab
  (setq-default tab-width 2
                indent-tabs-mode nil) ; disable tab

  ;;; newline
  (setq require-final-newline nil
        next-line-add-newlines nil)

  ;;; directory, links
  (setq vc-follow-symlinks t
        default-directory (minimal-init--default-directory))

  ;;; disable files
  (setq make-backup-files nil ; no *.~ files
        auto-save-default nil ; no .#* files
        create-lockfiles nil) ; no lock files

  ;;; initial screen
  (setq inhibit-splash-screen t ; no splash screen
        inhibit-startup-message t ; no startup
        initial-scratch-message nil) ; empty scratch

  ;;; revert
  (setq revert-without-query '(".*")
        auto-revert-check-vc-info t)
  (minimal-init--protect-function-call global-auto-revert-mode ; revert buffer when the file changes
                                       (global-auto-revert-mode 1))
  (auto-revert-mode 1)

  ;;; etc
  (minimal-init--protect-function-call repeat-mode
                                       (repeat-mode t))
  (show-paren-mode 1) ; highlight matching parens
  (minimal-init--protect-function-call electric-pair-mode
                                       (electric-pair-mode 1)) ; auto pair brackets
  (delete-selection-mode 1) ; overwrite text if region is slelected
  (setq ring-bell-function 'ignore  ; no beep
        inhibit-default-init t        ; ignore default.el
        yank-excluded-properties t    ; ignore text properties when paste
        set-mark-command-repeat-pop t ; pop-global-mark like smartrep
        x-alt-keysym 'meta            ; for X Windows c.f. https://www.emacswiki.org/emacs/MetaKeyProblems#h5o-9
        split-height-threshold 120
        isearch-lazy-count t)         ; display isearch hit count
  (minimal-init--setup-interprogram-cut-and-paste)
  (minimal-init--setup-display-time))

(defvar minimal-init-setup-done nil
  "If non-nil, `minimal-init-setup' succeeeded.")

;;;###autoload
(defun minimal-init-setup ()
  "Setup minimal emacs settings."
  (minimal-init--setup)
  (setq minimal-init-setup-done t))

(provide 'minimal-init)
;;; minimal-init.el ends here.
