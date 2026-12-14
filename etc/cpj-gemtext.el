;;; cpj-gemtext.el --- Lightweight Gemtext editing -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1") (markdown-mode "2.5"))

;;; Commentary:

;; A small Markdown-derived mode for writing Gemtext.  Typographical
;; substitutions are made when a space is typed after an eligible sequence.
;; Tabs and newlines also work when inserted via `self-insert-command'.
;; Standalone -- and --- become en and em dashes, respectively.  ...,
;; (c), (r), and (tm) become their corresponding Unicode characters.
;; Gemtext preformatted blocks, link targets and inline backtick spans
;; are left alone.  Common literal URL/path tokens are also protected.
;; No additional keybindings or save-time transformations are installed.
;; Use `undo' to reverse an unwanted substitution.

;;; Code:

(require 'markdown-mode)

(defconst cpj/gemtext-typography-alist
  '(("---" . "—")
    ("--"  . "–")
    ("..." . "…")
    ("(c)" . "©")
    ("(r)" . "®")
    ("(tm)" . "™"))
  "Typographical substitutions used when composing Gemtext.")

(defun cpj/gemtext--preformatted-p (pos)
  "Return non-nil if POS is on a fence or inside a Gemtext preformatted block."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char pos)
      (beginning-of-line)
      (let ((limit (point))
            (inside nil))
        (or (looking-at-p "```")
            (progn
              (goto-char (point-min))
              (while (re-search-forward "^```" limit t)
                (setq inside (not inside)))
              inside))))))

(defun cpj/gemtext--literal-p (pos)
  "Return non-nil if POS is in a link target, backtick span or URL/path token."
  (save-excursion
    (goto-char pos)
    (let ((bol (line-beginning-position))
          (eol (line-end-position)))
      (or
       ;; A Gemtext link label is prose, but its destination is not.
       (progn
         (goto-char bol)
         (and (looking-at "=>[ \t]*[^ \t\n]+")
              (< pos (match-end 0))))
       ;; Protect Markdown-style inline code, even before its closing fence.
       (progn
         (goto-char bol)
         (let ((open nil))
           (while (re-search-forward "`+" pos t)
             (let ((n (- (match-end 0) (match-beginning 0))))
               (cond ((null open) (setq open n))
                     ((= open n) (setq open nil)))))
           open))
       ;; Protect common bare URLs and path-like tokens in prose.
       (progn
         (goto-char pos)
         (skip-chars-backward "^ \t\n" bol)
         (let ((start (point)))
           (skip-chars-forward "^ \t\n" eol)
           (let ((token (buffer-substring-no-properties start (point))))
             (or (string-match-p
                  "[[:alpha:]][[:alnum:]+.-]*://\\|mailto:\\|www\\." token)
                 (string-match-p "\\`\\(?:/\\|~/\\|\\.\\.?/\\)" token)))))))))

(defun cpj/gemtext-typography ()
  "Convert a completed typographical sequence immediately before whitespace."
  (when (and (memq last-command-event '(32 9 10))
             (eq (char-before) last-command-event))
    (save-match-data
      (save-excursion
        (backward-char)
        (let* ((end (point))
               (bol (line-beginning-position))
               (prefix (buffer-substring-no-properties bol end))
               (case-fold-search nil))
          (when (string-match
                 (concat (regexp-opt (mapcar #'car cpj/gemtext-typography-alist))
                         "\\'")
                 prefix)
            (let* ((from (+ bol (match-beginning 0)))
                   (typed (match-string 0 prefix))
                   (previous (char-before from)))
              (when (and
                     ;; Dashes must be standalone; never touch --options
                     ;; or longer runs of hyphens used as separators.
                     (or (not (string-prefix-p "-" typed))
                         (= from bol)
                         (memq previous '(32 9)))
                     ;; Leave runs of four or more dots alone.
                     (or (not (string= typed "..."))
                         (not (eq previous ?.)))
                     (not (cpj/gemtext--preformatted-p from))
                     (not (cpj/gemtext--literal-p from)))
                (goto-char from)
                (delete-region from end)
                (insert (cdr (assoc typed cpj/gemtext-typography-alist)))))))))))

;;;###autoload
(define-derived-mode cpj/gemtext-mode markdown-mode "Gemtext"
  "A lightweight Markdown-derived mode for composing Gemtext."
  (visual-line-mode 1)
  (auto-fill-mode -1)
  (setq-local tab-width 4)
  (setq-local indent-tabs-mode nil)
  (add-hook 'post-self-insert-hook #'cpj/gemtext-typography nil t))

(with-eval-after-load 'smart-tab
  (add-to-list 'smart-tab-disabled-major-modes
               'cpj/gemtext-mode))

(provide 'cpj-gemtext)

;;; cpj-gemtext.el ends here

; LocalWords:  alnum mailto www
