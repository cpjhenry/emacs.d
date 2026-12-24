;;; filesandbuffers.el --- General editing, buffer, and utility helpers -*- lexical-binding: t; -*-
;;; Commentary:

;; Naming convention:
;;
;; - `cpj/' functions are my own utilities, helpers, commands, and
;;   glue. They are not pretending to be part of another package.
;;
;; - `my/' functions are local replacements or wrappers around
;;   existing package functions, usually preserving the original
;;   intent while changing behaviour, interactivity, or presentation.

;;; Code:
(defun my/backward-paragraph ()
  "Backward paragraph."
  (interactive "^")
  (backward-paragraph)
  (recenter-top-bottom 0))

(defun my/forward-paragraph ()
  "Forward paragraph."
  (interactive "^")
  (forward-paragraph)
  (recenter-top-bottom 0))

(defun my/backward-page ()
  "Backward page."
  (interactive "^")
  (backward-page)
  (recenter-top-bottom 0)
  (beginning-of-line))

(defun my/forward-page ()
  "Forward page."
  (interactive "^")
  (forward-line)
  (forward-page)
  (recenter-top-bottom 0)
  (beginning-of-line))

(put 'my/backward-page 'CUA 'move)
(put 'my/forward-page  'CUA 'move)

(declare-function outline-previous-heading "outline")
(defun my/outline-previous-heading ()
  "Go to previous heading."
  (interactive "^")
  (outline-previous-heading)
  (recenter-top-bottom 0))

(declare-function outline-next-heading "outline")
(defun my/outline-next-heading ()
  "Go to next heading."
  (interactive "^")
  (outline-next-heading)
  (recenter-top-bottom 0))

(defun my/end-of-buffer ()
  "End of buffer."
  (interactive "^")
  (goto-char (point-max))
  (recenter -1))

(defun my/recenter-top-bottom ()
  "Scroll the window so that current line is at the top."
  (interactive)
  (recenter-top-bottom 0))

;; scrolling
(defun cpj/window-half-height ()
  "Return half the usable height of the selected window, at least one line."
  (max 1 (/ (1- (window-height (selected-window))) 2)))

(defun cpj/scroll-up-half (&optional arg)
  "Scroll forward half a window, or ARG lines if supplied."
  (interactive "P")
  (scroll-up-command
   (if arg
       (prefix-numeric-value arg)
     (cpj/window-half-height))))

(defun cpj/scroll-down-half (&optional arg)
  "Scroll backward half a window, or ARG lines if supplied."
  (interactive "P")
  (scroll-down-command
   (if arg
       (prefix-numeric-value arg)
     (cpj/window-half-height))))

(declare-function View-scroll-line-backward "view")
(defun my/View-scroll-line-backward ()
  "Scroll backward one line and move point to the window top."
  (interactive)
  (View-scroll-line-backward)
  (move-to-window-line 0))


;; conveniences
(defun my/init ()
  "Load init-file."
  (interactive)
  (find-file user-init-file))

(defun cpj/iterm ()
  "Activate iTerm, creating a window if necessary."
  (interactive)
  (start-process
   "iterm" nil "osascript"
   "-e" "tell application \"iTerm\""
   "-e" "activate"
   "-e" "if (count of windows) = 0 then create window with default profile"
   "-e" "end tell"))

(declare-function mistty "mistty")
(defun my/mistty ()
  "Open shell at ~/ always."
  (interactive)
  (let ((default-directory "~"))
    (mistty)))

(defun my/ispell-buffer ()
  (interactive)
  (with-silent-modifications
    (let ((inhibit-read-only t))
      (ispell-buffer))))


;; buffers
(defun scratch ()
  "Make a new temporary scratch file.

Useful if your *scratch* is already holding something important."
  (interactive)
  (switch-to-buffer (make-temp-name "*scratch*-")))

(defun copy-current-to-temp-buffer ()
  "Copy the current buffer or region, create temp buffer, paste it there."
  (interactive)
  (let ((beg (point-min)) (end (point-max)))
    (when (region-active-p)
      (setq beg (region-beginning))
      (setq end (region-end)))

    (kill-ring-save beg end)
    (switch-to-buffer (make-temp-name ""))
    (yank))

  ;; clean up section markers, so text folds correctly.
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search nil))
      (while (search-forward "" nil t) ; group separator
	(replace-match "")))))

(defun my/quit-window ()
  "Quit the current window, killing its buffer."
  (interactive)
  (quit-window t))

(defun my/delete-other-windows (&rest _)
  "Advice wrapper to discard unnecessary arguments to function."
  (delete-other-windows))

(defun kill-other-buffers ()
  "Kill all other buffers."
  (interactive)
  (mapc 'kill-buffer (delq (current-buffer) (buffer-list)))
  (kill-dired-buffers))

(defun kill-unmodified-file-buffer (file)
  "Kill FILE's buffer if it exists and is unmodified."
  (when-let* ((buf (get-file-buffer file)))
    (unless (buffer-modified-p buf)
      (kill-buffer buf))))

(defun delete-empty-file-buffer (file)
  "Kill FILE's buffer and delete FILE if it is empty and unmodified."
  (when-let* ((buf (get-file-buffer file)))
    (with-current-buffer buf
      (when (and (not (buffer-modified-p))
                 (zerop (buffer-size)))
        (kill-buffer buf)
        (when (file-exists-p file)
          (delete-file file))))))

(defun shell-command-on-buffer ()
  "Asks for a command and execute it with current buffer as input."
  (interactive)
  (shell-command-on-region (point-min) (point-max)
			   (read-shell-command "Shell command on buffer: ")))

;; http://xahlee.info/emacs/emacs/emacs_auto_save.html
(defun save-all-unsaved ()
  "Save all unsaved files. No ask."
  (interactive)
  (save-some-buffers t))

(defun shell-other-frame ()
  "Open a `shell' in a new frame."
  (interactive)
  (let ((default-directory "~")
	(buf (shell)))
    (switch-to-buffer-other-frame buf)))

(defun buf-to-LF()
  "Set UTF coding system for current buffer."
  (interactive)
  (set-buffer-file-coding-system 'utf-8-unix)
  (set-buffer-modified-p nil))

;; See: https://emacs.stackexchange.com/questions/81361/how-to-switch-to-a-buffer-from-terminal-with-a-unique-partial-name
(declare-function -find "-find")
(declare-function -compose "-compose")
(declare-function -partial "-partial")

(defun switch-to-buffer-matching (regular-expression)
  "Switch to the first buffer that matches REGULAR-EXPRESSION."
  (switch-to-buffer (-find (-compose (-partial #'string-match-p regular-expression) #'buffer-name)
			   (buffer-list))))


;; help functions
(defun cpj/find-symbol-source (symbol)
  "Visit the source definition of function or variable SYMBOL.

When SYMBOL names both a function and a variable, prompt for which
definition to visit.  With a symbol at point, offer it as the default."
  (interactive
   (list
    (intern
     (completing-read
      "Find source for symbol: "
      obarray
      (lambda (symbol)
        (or (fboundp symbol)
            (boundp symbol)))
      t
      (when-let* ((symbol (symbol-at-point)))
        (symbol-name symbol))))))

  (let ((function-p (fboundp symbol))
        (variable-p (boundp symbol)))
    (cond
     ((and function-p variable-p)
      (pcase
          (read-char-choice
           (format "%s is both a function and variable: [f]unction or [v]ariable? "
                   symbol)
           '(?f ?v))
        (?f (find-function symbol))
        (?v (find-variable symbol))))

     (function-p
      (find-function symbol))

     (variable-p
      (find-variable symbol))

     (t
      (user-error "%s is neither a defined function nor variable"
                  symbol)))))


;; modeline functions
;; https://jiewawa.me/2024/10/useful-emacs-commands-for-reading/
(defun kill-modeline ()
  (setq-local mode-line-format nil))

(defun restore-modeline ()
  (kill-local-variable 'mode-line-format))

(defun toggle-modeline () "Toggle modeline."
       (interactive)
       (if (null mode-line-format) (restore-modeline)
	 (kill-modeline)))


;; Elisp
(defun indent-whole-buffer ()
  "Indent the entire buffer without affecting point or mark."
  (interactive)
  (save-excursion
    (save-restriction
      (widen)
      (indent-region (point-min) (point-max)))))

;;; Emacs Lisp comment indentation

;; Preserve local editorial conventions:
;; - LocalWords declarations remain flush left.
;; - Standalone single-semicolon comments indent as code.
;; - Trailing comments retain standard alignment.
;; - Multiple-semicolon comments retain standard Lisp indentation.

(defun cpj/elisp-comment-indent ()
  "Determine comment indentation according to local conventions."
  (cond
   ;; Standalone LocalWords declarations belong at column zero.
   ((and (looking-at-p ";[ \t]*LocalWords:")
         (save-excursion
           (skip-chars-backward " \t")
           (bolp)))
    0)

   ;; Indent standalone single-semicolon comments as code.
   ((and (looking-at-p ";")
         (not (looking-at-p ";;"))
         (save-excursion
           (skip-chars-backward " \t")
           (bolp)))
    (let ((indent (save-excursion
                    (beginning-of-line)
                    (calculate-lisp-indent))))
      (cond
       ((integerp indent) indent)
       ((consp indent) (car indent))
       (t (lisp-comment-indent)))))

   ;; Otherwise, retain standard Lisp comment indentation.
   (t (lisp-comment-indent))))

(add-hook 'emacs-lisp-mode-hook
          (lambda ()
            (setq-local comment-indent-function
                        #'cpj/elisp-comment-indent)))


;; misc. functions
(defun set-window-width (n)
  "Set the selected window's width as `N'."
  (adjust-window-trailing-edge (selected-window) (- n (window-width)) t))

(defun set-80-columns ()
  "Set the selected window to 80 columns."
  (interactive)
  (set-window-width 80))

(defun toggle-fill-column ()
  "Toggle `fill-column' values between 32 and 70."
  (interactive)
  (setq fill-column (if (= fill-column 70) 32 70))
  ;; three values: (setq fill-column (if (= fill-column 8) 4 (if (= fill-column 4) 2 8)))
  (message "'fill-column' set to: %s" fill-column))

(defun fill-max-column ()
  "Set `fill-column' to maximum width."
  (interactive)
  (setq fill-column 0)
  (message "Maximum width."))

(defvar visual-fill-column-mode)
(defvar visual-fill-column-center-text)
(declare-function visual-fill-column-mode "visual-fill-column")
(declare-function visual-fill-column-adjust "visual-fill-column")
(defun toggle-fill-column-center ()
  "Toggle `visual-fill-column-center-text'.

If `visual-fill-column-mode' isn't activated, activates it. Disables this
mode when toggled off."
  (interactive)
  (if (bound-and-true-p visual-fill-column-mode)
    (progn
      (if (bound-and-true-p visual-fill-column-center-text)
	  (progn (setq visual-fill-column-center-text nil)
		 (visual-fill-column-mode -1))
	  (progn (setq visual-fill-column-center-text t)))
      (visual-fill-column-adjust))
    (progn (visual-fill-column-mode)
	   (toggle-fill-column-center))))

(defun preview-html ()
  "Render buffer as HTML."
  (interactive)
  (require 'shr)
  (shr-render-buffer (current-buffer)))

(defun my/eval-region (b e)
  "Execute the region as Lisp code. Deactivate mark when done."
  (interactive "r")
  (eval-region b e)
  (deactivate-mark)
  (message "Region evaluated."))

(defun cpj/insert-gpl-notice ()
  "Insert a GPLv3-or-later notice using the current buffer's comment syntax."
  (interactive)
  (let ((prefix
         (cond
          ((derived-mode-p 'emacs-lisp-mode) ";;")
          ((derived-mode-p 'python-mode 'python-ts-mode) "#")
          (t (user-error "Unsupported major mode")))))
    (dolist (line
             '("SPDX-License-Identifier: GPL-3.0-or-later"
               ""
               "This program is free software: you can redistribute it and/or modify"
               "it under the terms of the GNU General Public License as published by"
               "the Free Software Foundation, either version 3 of the License, or"
               "(at your option) any later version."
               ""
               "This program is distributed in the hope that it will be useful,"
               "but WITHOUT ANY WARRANTY; without even the implied warranty of"
               "MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the"
               "GNU General Public License for more details."
               ""
               "You should have received a copy of the GNU General Public License"
               "along with this program.  If not, see <https://www.gnu.org/licenses/>."))
      (insert prefix
              (if (string= line "") "" (concat " " line))
              "\n"))))


(defun turn-off-cursor ()
  "Hides cursor locally."
  (interactive)
  (setq-local cursor-type nil))

(defun toggle-cursor-off/on ()
  "Toggle cursor visibility."
  (interactive)
  (if (bound-and-true-p cursor-type)
      (setq-local cursor-type nil)
    (setq-local cursor-type t)))

;; https://emacs.stackexchange.com/questions/3022/reset-custom-variable-to-default-value-programmatically
;; usage: (reset-variable 'somevar)
(defun reset-variable (symbl)
  "Reset SYMBL to its standard value."
  (set symbl (eval (car (get symbl 'standard-value)))))


;; Formatting helpers
(defconst ordinal-suffix-display
  '((raise 0.3) (height 0.7))
  "Display specification for ordinal suffixes.")

(defun commify-number (n)
  "Return N with thousands separators."
  (let ((s (number-to-string n)))
    (while (string-match "\\([0-9]+\\)\\([0-9][0-9][0-9]\\)" s)
      (setq s (replace-match "\\1,\\2" nil nil s)))
    s))

(defun ordinal-number (n &optional plain)
  "Return N as an ordinal string.

Unless PLAIN is non-nil, display the suffix raised and smaller."
  (let* ((n100 (% n 100))
         (suffix
          (cond
           ((member n100 '(11 12 13)) "th")
           ((= (% n 10) 1) "st")
           ((= (% n 10) 2) "nd")
           ((= (% n 10) 3) "rd")
           (t "th"))))
    (concat
     (commify-number n)
     (if plain
         suffix
       (propertize suffix 'display ordinal-suffix-display)))))


;; DIRED functions
(require 'dired)
(defun dired-home ()
  "Go to first line in Dired buffer."
  (interactive)
  (goto-char (point-min))
  (dired-next-line 1))

(defun dired-end ()
  "Go to last line in Dired buffer."
  (interactive)
  (goto-char (point-max))
  (dired-previous-line 1))

(defun kill-dired-buffers ()
  "Kill all Dired buffers."
  (interactive)
  (mapc (lambda (buffer)
	  (when (eq 'dired-mode (buffer-local-value 'major-mode buffer))
	    (kill-buffer buffer)))
	(buffer-list)))

(defun rename-file-and-buffer (new-name)
  "Renames both current buffer and file it's visiting to NEW-NAME."
  (interactive "sNew name: ")
  (let ((name (buffer-name))
	(filename (buffer-file-name)))
    (if (not filename)
	(message "Buffer '%s' is not visiting a file!" name)
      (if (get-buffer new-name)
	  (message "A buffer named '%s' already exists!" new-name)
	(progn
	  (rename-file filename new-name 1)
	  (rename-buffer new-name)
	  (set-visited-file-name new-name)
	  (set-buffer-modified-p nil))))))

(defun move-buffer-file (dir)
  "Move both current buffer and file it's visiting to DIR."
  (interactive "DNew directory: ")
  (let* ((name (buffer-name))
	 (filename (buffer-file-name))
	 (dir
	  (if (string-match dir "\\(?:/\\|\\\\)$")
	      (substring dir 0 -1) dir))
	 (newname (concat dir "/" name)))
    (if (not filename)
	(message "Buffer '%s' is not visiting a file!" name)
      (progn
	(copy-file filename newname 1)
	(delete-file filename)
	(set-visited-file-name newname)
	(set-buffer-modified-p nil) t))))

;; dired extension "% s"
;; https://social.tchncs.de/@stackeffect/113431684014013180
(require 'dired-aux)
(defun my-substspaces (str)
  "Replace spaces in filename with underscores."
  (subst-char-in-string ?\s ?_ str))

(defun my-dired-substspaces (&optional arg)
  "Rename all marked (or next ARG) files replacing spaces with underscores."
  (interactive "P")
  (dired-rename-non-directory #'my-substspaces "Rename by substituting spaces" arg))

;; https://old.reddit.com/r/emacs/comments/91xnv9/noob_delete_buffer_automatically_after_removing/
(defun dired-kill-before-delete (file &rest _)
  "Automatically delete the buffer of the FILE that's being deleted."
  (if-let* ((buf (get-file-buffer file)))
      (kill-buffer buf)
    (dolist (dired-buf (dired-buffers-for-dir file))
      (kill-buffer dired-buf))))
(advice-add 'dired-delete-file :before 'dired-kill-before-delete)

(defun cpj/dired-copy-file ()
  "Copy file at point in Dired to the macOS clipboard.

Uses the `copy-file' executable, compiled from copy-file.swift
and available through `exec-path'."
  (interactive)
  (let ((file (dired-get-file-for-visit))
        (program (or (executable-find "copy-file")
                     (user-error "copy-file executable not found"))))
    (unless (file-regular-p file)
      (user-error "Not a regular file: %s" file))
    (let ((status (call-process program nil nil nil file)))
      (unless (and (integerp status) (zerop status))
        (user-error "Failed to copy file to clipboard"))
      (message "Copied file to clipboard: %s"
               (file-name-nondirectory file)))))


;; iBuffer functions
(require 'ibuffer)
(defun my/ibuffer-visit-buffer ()
  "Visit the buffer on this line."
  (interactive)
  (ibuffer-visit-buffer)
  (let ((buffer "*Ibuffer*"))
    (and (get-buffer buffer)
         (kill-buffer buffer))))

(defun ibuffer-advance-motion (direction)
  (forward-line direction)
  (beginning-of-line)
  (if (not (get-text-property (point) 'ibuffer-filter-group-name)) t
    (ibuffer-skip-properties '(ibuffer-filter-group-name) direction)
    nil))

(defun ibuffer-previous-line (&optional arg)
  "Move backwards ARG lines, wrapping around the list if necessary."
  (interactive "P")
  (or arg (setq arg 1))
  (let (err1 err2)
    (while (> arg 0)
      (cl-decf arg)
      (setq   err1 (ibuffer-advance-motion -1)
	      err2 (if (not (get-text-property (point) 'ibuffer-title)) t
		     (goto-char (point-max))
		     (beginning-of-line)
		     (ibuffer-skip-properties '(ibuffer-summary ibuffer-filter-group-name) -1)
		     nil)))
    (and err1 err2)))

(defun ibuffer-next-line (&optional arg)
  "Move forward ARG lines, wrapping around the list if necessary."
  (interactive "P")
  (or arg (setq arg 1))
  (let (err1 err2)
    (while (> arg 0)
      (cl-decf arg)
      (setq   err1 (ibuffer-advance-motion 1)
	      err2 (if (not (get-text-property (point) 'ibuffer-summary)) t
		     (goto-char (point-min))
		     (beginning-of-line)
		     (ibuffer-skip-properties '(ibuffer-summary ibuffer-filter-group-name
								ibuffer-title) 1)
		     nil)))
    (and err1 err2)))

(defun ibuffer-next-header ()
  "Go to next header."
  (interactive)
  (while (ibuffer-next-line)))

(defun ibuffer-previous-header ()
  "Go to previous header."
  (interactive)
  (while (ibuffer-previous-line)))

(defun ibuffer-ido-find-file (file &optional wildcards)
  "Like `ido-find-file', but default to the directory of the buffer at point."
  (interactive
   (let ((default-directory
	  (let ((buf (ibuffer-current-buffer)))
	    (if (buffer-live-p buf)
		(with-current-buffer buf default-directory)
	      default-directory))))
     (list (ido-read-file-name "Find file: " default-directory) t)))
  (find-file file wildcards))


;; web browsing
(defun cpj/use-system-browser ()
  "Use the macOS default browser for URL handling."
  (interactive)
  (setopt browse-url-browser-function
          #'browse-url-default-macosx-browser))

(defun cpj/use-eww-browser ()
  "Use EWW for URL handling."
  (interactive)
  (setopt browse-url-browser-function #'eww-browse-url))


;; Lookup words in browser
(defvar search-engine-query-url "https://duckduckgo.com/?q="
  "Base query URL for browser searches.")

(defun browser-search (&optional term)
  "Search TERM in a web browser.

When called interactively:
- use the active region, if any;
- otherwise use symbol at point;
- otherwise use word at point;
- otherwise do nothing.

Prefers `browse-url-secondary-browser-function' if available,
falling back to `browse-url-browser-function'."
  (interactive)
  (let* ((term (or term
                   (when (use-region-p)
                     (buffer-substring-no-properties
                      (region-beginning)
                      (region-end)))
                   (thing-at-point 'symbol t)
                   (thing-at-point 'word t)))
         (term (and term (string-trim term))))
    (if (string-blank-p (or term ""))
        (message "No searchable term at point.")
      (let ((browse-url-browser-function
             (or browse-url-secondary-browser-function
                 browse-url-browser-function)))
        (message "Searching for %s..." term)
        (browse-url
         (concat search-engine-query-url
                 (url-hexify-string term)))))))

(defun cpj/eww-search-words ()
  "Search the web for the region, agenda item, or word at point.

In `org-agenda-mode', temporarily treat the current line as the
active region.  Otherwise call `eww-search-words' normally."
  (interactive)
  (if (and (derived-mode-p 'org-agenda-mode)
           (not (use-region-p)))
      (save-mark-and-excursion
        (goto-char (line-beginning-position))
        (push-mark (line-end-position) t t)
        (call-interactively #'eww-search-words))
    (call-interactively #'eww-search-words)))

;;; filesandbuffers.el ends here

; LocalWords:  sNew DNew Ibuffer reddit filesandbuffers usr osascript
; LocalWords:  mistty FILE's somevar ariable iterm
