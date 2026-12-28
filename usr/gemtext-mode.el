;;; gemtext-mode.el --- Gemtext editing and typography -*- lexical-binding: t; -*-

;; Author: cpj
;; Version: 1.2.0
;; Package-Requires: ((emacs "29.1") (markdown-mode "2.5"))
;; Keywords: text, hypermedia

;;; Commentary:

;; A lightweight Markdown-derived major mode for composing and editing
;; Gemtext documents, with support for automatic typographical
;; substitutions and the migration of existing plain-text documents.
;;
;; Typography
;;
;; The following ASCII sequences are translated into their Unicode
;; equivalents, as defined in `gemtext-typography-alist':
;;
;;   --- — Em dash
;;   -- – En dash
;;   ... … Horizontal ellipsis
;;   (c) © Copyright sign
;;   (r) ® Registered sign
;;   (tm) ™ Trade mark sign
;;
;; The Gemtext menu replaces the current line's prefix and positions
;; point before its body. Plain text clears the prefix. Use the fence
;; item on a blank line to open or close a preformatted block.
;;
;; `gemtext-lint' checks the whole document and links warnings to their
;; lines. These are editing suggestions, not syntax errors. The command
;; `gemtext-typography-dwim' normalizes links, applies typography,
;; then runs the check. Use `gemtext-normalize-links' separately for
;; standalone [label](destination) and [label][scheme://address] lines.
;; A leading bullet is removed. Inline and reference links are left alone.
;;
;; Composition
;;
;; Typographical substitutions are performed automatically when a
;; space is typed following an eligible sequence. Tabs and newlines
;; also trigger substitutions when inserted via `self-insert-command'.
;;
;; Migration
;;
;; The interactive command `gemtext-typography-buffer' applies
;; the same substitutions to an existing document, making it useful
;; when migrating material from plain text, Markdown, or other sources.
;;
;; The command respects narrowing, preserves point, and reports the
;; number of substitutions made. Sequences occurring at the end of
;; the buffer are also eligible for substitution.
;;
;; All substitutions made during a single invocation may be reversed
;; with a single `undo'.
;;
;; Literal text
;;
;; Both composition and migration observe the same safeguards.
;; Substitutions are suppressed within:
;;
;;   - Gemtext preformatted blocks and their enclosing fences.
;;   - Gemtext link destinations (but not their descriptive labels).
;;   - Inline backtick-delimited spans.
;;   - Recognizable URLs and filesystem paths.
;;
;; Hyphens must form standalone sequences, preserving command-line
;; options and longer runs of hyphens used as visual separators.
;; Similarly, runs of four or more periods are preserved.
;;
;; Configuration
;;
;; Both mechanisms share a common substitution table, so additional
;; typographical conventions need only be defined in one place.
;;
;; No additional keybindings or save-time transformations are
;; installed. Existing documents remain unchanged until explicitly
;; processed or edited.

;;; Code:

(require 'markdown-mode)
(require 'easymenu)
(require 'button)

(defconst gemtext-typography-alist
  '(("---" . "—")
    ("--"  . "–")
    ("..." . "…")
    ("(c)" . "©")
    ("(r)" . "®")
    ("(tm)" . "™"))
    "Typographical substitutions used when composing or migrating Gemtext.")

(defun gemtext--preformatted-p (pos)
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

(defun gemtext--literal-p (pos)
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

(defun gemtext-typography (&optional batch)
  "Convert a completed typographical sequence immediately before whitespace.
When BATCH is non-nil, perform the conversion at point."
  (when (or batch
            (and (memq last-command-event '(32 9 10))
                 (eq (char-before) last-command-event)))
    (save-match-data
      (save-excursion
        (unless batch (backward-char))
        (let* ((end (point))
               (bol (line-beginning-position))
               (prefix (buffer-substring-no-properties bol end))
               (case-fold-search nil))
          (when (string-match
                 (concat (regexp-opt (mapcar #'car gemtext-typography-alist))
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
                     (not (gemtext--preformatted-p from))
                     (not (gemtext--literal-p from)))
                (goto-char from)
                (delete-region from end)
                (insert (cdr (assoc typed gemtext-typography-alist)))))))))))

;;;###autoload
(defun gemtext-typography-buffer ()
  "Apply Gemtext typographical substitutions throughout the buffer."
  (interactive)
  (let ((case-fold-search nil)
        (re (regexp-opt (mapcar #'car gemtext-typography-alist)))
        (count 0))
    (save-excursion
      (save-match-data
        (atomic-change-group
          (goto-char (point-min))
          (while (re-search-forward re nil t)
            (when (or (eobp) (memq (char-after) '(32 9 10)))
              (let ((size (buffer-size)))
                (gemtext-typography t)
                (when (< (buffer-size) size)
                  (setq count (1+ count)))))))))
    (message "Gemtext substitutions: %d" count)))

;;;###autoload
(define-derived-mode gemtext-mode markdown-mode "Gemtext"
  "A lightweight Markdown-derived mode for composing Gemtext."
  (visual-line-mode 1)
  (auto-fill-mode -1)
  (setq-local tab-width 4)
  (setq-local indent-tabs-mode nil)

  (add-hook 'post-self-insert-hook #'gemtext-typography nil t))

(defconst gemtext--prefix
  "[ \t]*\\(?:#+\\|=>\\|>+\\|[-+*]\\(?:[ \t]+\\|$\\)\\)[ \t]*"
  "One leading marker, including common Markdown alternatives.")

(defconst gemtext--foreign-link
  (rx (* (any " \t")) (optional (any "*+-") (+ (any " \t")))
      "[" (group (+ (not (any "[]\n")))) "]"
      (or (seq "(" (group (+ (not (any " \t\n")))) ")")
          (seq "[" (group alpha (* (any alnum "+.-")) "://"
                      (+ (not (any "[] \t\n")))) "]"))
      (* (any " \t")) eol)
  "Standalone Markdown link or bracketed URL, optionally bulleted.")

(defun gemtext--link-body ()
  "Return destination and label for a simple link at point, or nil."
  (save-match-data
    (when (looking-at gemtext--foreign-link)
      (let ((url (or (match-string-no-properties 2)
                     (match-string-no-properties 3)))
            (label (match-string-no-properties 1))
            (depth 0))
        ;; Reject unmatched delimiters and adjacent Markdown links.
        (catch 'invalid
          (dolist (c (string-to-list url))
            (cond ((eq c ?\() (setq depth (1+ depth)))
                  ((eq c ?\)) (setq depth (1- depth))))
            (when (< depth 0) (throw 'invalid nil)))
          (when (and (zerop depth) (string-match-p "[^ \t]" label))
            (concat url " " label)))))))

;;;###autoload
(defun gemtext-normalize-links ()
  "Convert standalone links on complete accessible lines to Gemtext.
Skip preformatted blocks and ordinary reference links. Return the count."
  (interactive)
  (let ((count 0))
    (save-match-data
      (save-excursion
        (atomic-change-group
          (goto-char (point-min))
          (unless (save-restriction (widen) (bolp)) (forward-line))
          (while (not (eobp))
            (when-let* ((body (gemtext--link-body))
                        (end (line-end-position))
                        ((save-restriction (widen) (= end (line-end-position))))
                        ((not (gemtext--preformatted-p (point)))))
              (delete-region (point) end)
              (insert "=> " body)
              (setq count (1+ count)))
            (forward-line)))))
    (when (called-interactively-p 'interactive)
      (message "Links normalized: %d" count))
    count))

(defun gemtext-mark-line (marker)
  "Replace the current line's marker with MARKER and one space.
An empty marker removes markup. Leave point before the body."
  (interactive (list (completing-read "Marker: " '("#" "##" "###" "*" ">" "=>" "```" "") nil t)))
  (barf-if-buffer-read-only)
  (atomic-change-group
    (beginning-of-line)
    (when (or (save-restriction (widen) (not (bolp)))
              (and (gemtext--preformatted-p (point))
                   (not (equal marker "```"))))
      (user-error "Cannot change markup here"))
    (cond ((looking-at "```[ \t]*") (replace-match ""))
          ((gemtext--preformatted-p (point)) (delete-horizontal-space))
          ((looking-at gemtext--prefix) (replace-match ""))
          ((not (equal marker "")) (delete-horizontal-space)))
    (when-let* (((equal marker "=>"))
                (body (gemtext--link-body)))
      (delete-region (point) (line-end-position))
      (insert body)
      (beginning-of-line))
    (unless (equal marker "") (insert marker " "))))

(defun gemtext--issue ()
  "Return a migration warning for the current line, if applicable."
  (cond
   ((looking-at "=>[ \t]*$") "Missing link destination")
   ((looking-at "####") "Gemtext has only three heading levels")
   ((looking-at "[ \t]*[-+][ \t]+[^ \t]") "Possible Markdown bullet")
   ((looking-at "[ \t]*\\[[^]\n]+\\](") "Possible Markdown link")
   ((looking-at "[ \t]+\\(?:#\\|=>\\|>\\|\\* \\)") "Indented markup")
   ((looking-at "\\*\t") "List marker needs a space")
   ((looking-at "\\(?:#+\\|>\\|\\*\\)[ \t]*$") "Empty marker")))

(defun gemtext--warnings ()
  "Collect (line position message) entries for the whole document."
  (save-excursion
    (save-match-data
      (save-restriction
        (widen)
        (goto-char (point-min))
        (let ((line 1) fence warnings)
          (while (not (eobp))
            (cond ((looking-at "```")
                   (setq fence (unless fence (list line (point) "Unclosed preformatted block"))))
                  ((not fence)
                   (when-let* ((issue (gemtext--issue)))
                     (push (list line (point) issue) warnings))))
            (forward-line)
            (setq line (1+ line)))
          (when fence (push fence warnings))
          (nreverse warnings))))))

;;;###autoload
(defun gemtext-lint ()
  "Report likely markup problems in the whole document without editing it."
  (interactive)
  (let ((warnings (gemtext--warnings))
        (source (current-buffer)))
    (with-help-window "*Gemtext lint*"
      (princ (format "%s — %d warnings\n\n" (buffer-name source) (length warnings)))
      (dolist (entry warnings)
        (let ((target (with-current-buffer source (copy-marker (nth 1 entry)))))
          (with-current-buffer standard-output
            (insert-text-button
             (format "Line %d" (car entry))
             'follow-link t
             'action (lambda (_button)
                       (unless (marker-buffer target) (user-error "Source buffer closed"))
                       (pop-to-buffer (marker-buffer target))
                       (unless (<= (point-min) target (point-max)) (widen))
                       (goto-char target)))
            (insert "  " (nth 2 entry) "\n")))))
    warnings))

;;;###autoload
(defun gemtext-typography-dwim ()
  "Normalize links and typography together, then lint the whole document."
  (interactive)
  (atomic-change-group
    (gemtext-normalize-links)
    (gemtext-typography-buffer))
  (gemtext-lint))

;; Suppress the inherited Markdown menu.
(define-key gemtext-mode-map [menu-bar markdown] nil)

(easy-menu-define gemtext-menu gemtext-mode-map
  "Gemtext editing commands."
  '("Gemtext"
    ["Heading 1" (gemtext-mark-line "#") t]
    ["Heading 2" (gemtext-mark-line "##") t]
    ["Heading 3" (gemtext-mark-line "###") t]
    ["List item" (gemtext-mark-line "*") t]
    ["Quotation" (gemtext-mark-line ">") t]
    ["Link" (gemtext-mark-line "=>") t]
    ["Preformatted fence" (gemtext-mark-line "```") t]
    ["Plain text" (gemtext-mark-line "") t]
    "---"
    ["Check markup" gemtext-lint t]
    ["Normalize links" gemtext-normalize-links t]
    ["Apply typography" gemtext-typography-buffer t]
    ["Normalize links, apply typography, and check markup" gemtext-typography-dwim t]))

(defvar smart-tab-disabled-major-modes)
(with-eval-after-load 'smart-tab
  (add-to-list 'smart-tab-disabled-major-modes
               'gemtext-mode))

(provide 'gemtext-mode)

;;; gemtext-mode.el ends here

; LocalWords:  alnum mailto www
