;;; early-init.el --- Early startup configuration  -*- lexical-binding: t; -*-

;;; Commentary:

;; This file runs before init.el.  Keep it small and limited to settings
;; that need to take effect before package loading, frame creation, or
;; expensive startup work.
;;
;; Do not disable site-start.el under Emacs Plus.  It initializes
;; build-specific variables such as `ns-emacs-plus-version' and
;; establishes the executable search path.

;;; Code:

;;;; Startup policy

;; Package initialization is handled explicitly in init.el.
(setq package-enable-at-startup nil)

;; Defer garbage collection during startup.
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.6)

(defun cpj/restore-gc-cons-threshold ()
  "Restore normal garbage collection settings after startup.
Leave threshold management to GCMH when enabled."
  (setq gc-cons-percentage 0.1)
  (unless (bound-and-true-p gcmh-mode)
    (setq gc-cons-threshold (* 16 1024 1024))))

(add-hook 'emacs-startup-hook #'cpj/restore-gc-cons-threshold 90)

;;;; Native compilation

(defvar native-comp-async-report-warnings-errors)
(defvar native-comp-async-query-on-exit)
(defvar native-comp-jit-compilation-deny-list nil)

(declare-function startup-redirect-eln-cache "startup" (cache-directory))

;; Keep native compilation output under ~/.emacs.d/var/.
(defconst cpj/eln-cache-directory
  (expand-file-name "var/cache/eln-cache/" user-emacs-directory)
  "Directory for native compilation cache files.")

(when (fboundp 'startup-redirect-eln-cache)
  (startup-redirect-eln-cache cpj/eln-cache-directory))

;; Log compiler diagnostics without interrupting the session.
;; Confirm before quitting with native compilation still in progress.
(setq native-comp-async-report-warnings-errors 'silent
      native-comp-async-query-on-exit t)

;; Exclude directory-local configuration from JIT compilation.
(add-to-list 'native-comp-jit-compilation-deny-list
             "[/\\\\]\\.dir-locals\\.el\\'")

;; PDF Tools has historically exhibited compilation problems
;; during bulk package upgrades.  Retain byte compilation and
;; avoid asynchronous native compilation of its Lisp libraries.
(add-to-list 'native-comp-jit-compilation-deny-list
             "[/\\\\]pdf-tools-[^/\\\\]+[/\\\\]")

;; Emacs Plus supplies LIBRARY_PATH through the application bundle.
;; The installed build already provides the required library search
;; paths through `native-comp-driver-options'.  Avoid exporting these
;; additional paths to unrelated subprocesses.
(when (bound-and-true-p ns-emacs-plus-version)
  (setenv "LIBRARY_PATH" nil))

;;;; Warnings

(require 'warnings)

;; Log missing lexical-binding cookies without displaying warnings.
(add-to-list 'warning-suppress-types '(files missing-lexbind-cookie))

;;;; Frame appearance

;; Inhibit implicit frame resizing when changing fonts.
(setq frame-inhibit-implied-resize t)

;; Avoid expensive font-cache compaction during garbage collection.
(setq inhibit-compacting-font-caches t)

;; Use undecorated frames.
(add-to-list 'default-frame-alist '(undecorated . t))

;; Establish fonts before frame creation so that the minibuffer
;; inherits the correct character height.
;;
;; On macOS, leave `ns-use-native-fullscreen' in init.el.  Setting
;; it here can prevent initial frame maximization even when the
;; frame reports itself as maximized.
(pcase system-type
  ('darwin
   (add-to-list 'default-frame-alist '(font . "Inconsolata 23"))
   (add-to-list 'default-frame-alist '(fullscreen . maximized)))

  ('gnu/linux
   (add-to-list 'default-frame-alist '(font . "Monospace 17")))

  ('windows-nt
   (add-to-list 'default-frame-alist '(font . "Consolas 12"))
   (add-to-list 'default-frame-alist '(fullscreen . maximized))))

;; Suppress unwanted UI elements before frame creation.
(when (fboundp 'menu-bar-mode)
  (menu-bar-mode (if (eq system-type 'windows-nt) 1 -1)))

(when (fboundp 'tool-bar-mode)
  (tool-bar-mode -1))

(when (fboundp 'scroll-bar-mode)
  (scroll-bar-mode -1))

(when (fboundp 'horizontal-scroll-bar-mode)
  (horizontal-scroll-bar-mode -1))

;;; early-init.el ends here
