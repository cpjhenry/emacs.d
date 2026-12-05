;;; org-functions.el --- Org functions -*- lexical-binding: t; -*-
;;; Commentary:

;;; Code:
(require 'org)
(require 'org-element)
(require 'ox)

(defvar cpj/org-agenda-file)
(defun my/agenda ()
  "Load `org-agenda' file."
  (interactive)
  (find-file cpj/org-agenda-file))

(defun my/org-backward-paragraph ()
  "Move backward by Org paragraph and recenter at the top."
  (interactive "^")
  (org-backward-paragraph)
  (recenter-top-bottom 0))

(defun my/org-forward-paragraph ()
"Move forward by Org paragraph and recenter at the top."
  (interactive "^")
  (org-forward-paragraph)
  (recenter-top-bottom 0))

(defun my/org-up-heading ()
  "Move to the parent Org heading."
  (interactive)
  (org-speed-move-safe 'outline-up-heading))

(defun my/org-end-of-subtree ()
  "Move point to the end of the current Org subtree, including invisible text."
  (interactive)
  (org-end-of-subtree t))

(defun cpj/org-emphasize-bold ()
  "Bold current word or active region."
  (interactive)
  (unless (region-active-p)
    (mark-whole-word))
  (org-emphasize ?*))

(defun cpj/org-emphasize-italic ()
  "Italicize current word or active region."
  (interactive)
  (unless (region-active-p)
    (mark-whole-word))
  (org-emphasize ?/))

(defun cpj/org-edit-special-disable-visual-fill-column (&rest _)
  "Disable `visual-fill-column-mode' in Org special edit buffers."
  (when (bound-and-true-p visual-fill-column-mode)
    (visual-fill-column-mode -1)))

(defun cpj/org-entities-help-outline-cleanup (&rest _)
  "Make `org-entities-help' easier to browse with Outline folding."
  (let ((inhibit-read-only t))
    (flush-blank-lines (point-min) (point-max)))
  (outline-mode)
  (setq-local truncate-lines t)
  (outline-cycle-buffer)
  (view-mode 1))

(defun cpj/org-latex-export-as-latex-cleanup-windows (&rest _)
  "Clean up window layout after `org-latex-export-as-latex'."
  (when (called-interactively-p 'any)
    (delete-other-windows)))

;; org-latex horizontal lines
(defun cpj/org-latex-cardtable-row (orig-fun table-row contents info)
  "Add a horizontal rule after each body row of a cardtable."
  (let* ((table (org-element-parent table-row))
         (attrs (org-export-read-attribute :attr_latex table))
         (environment (plist-get attrs :environment))
         (latex (funcall orig-fun table-row contents info)))
    (if (and (equal environment "cardtable")
             (eq (org-element-type table-row) 'table-row)
             (not (eq (org-element-property :type table-row) 'rule)))
        (concat latex "\\hline\n")
      latex)))

(defun cpj/odt-strip-thanks (backend)
  "Remove LaTeX \\thanks commands from ODT metadata."
  (when (org-export-derived-backend-p backend 'odt)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward
              "^#\\+\\(?:AUTHOR\\|DATE\\):.*?\\(\\\\thanks{\\)"
              nil t)
        (let* ((start (match-beginning 1))
               (open (1- (match-end 1)))
               (end (scan-sexps open 1)))
          (when end
            (delete-region start end)
            (goto-char start)))))))

(defun cpj/org-at-table-p-any-advice (oldfun &rest _args)
  "Call OLDFUN as though `org-at-table-p' had been given ANY."
  (funcall oldfun t))

(require 'browse-url)
(defun cpj/org-open-link-at-point-external ()
  "Open the Org link at point in the secondary browser."
  (interactive)
  (let* ((context (org-element-context))
         (url (and (eq (org-element-type context) 'link)
                   (org-element-property :raw-link context))))
    (unless url
      (user-error "No Org link at point"))
    (unless (functionp browse-url-secondary-browser-function)
      (user-error "`browse-url-secondary-browser-function' is not set"))
    (message "Opening externally: %s" url)
    (funcall browse-url-secondary-browser-function url)))

(defun cpj/org-count-books-in-year ()
  "Report the number of books under the enclosing year heading."
  (interactive)
  (save-excursion
    (org-back-to-heading t)
    (while (> (org-current-level) 1)
      (org-up-heading-safe))
    (let ((book-level (1+ (org-current-level)))
          (count 0))
      (org-map-entries
       (lambda ()
         (when (= (org-current-level) book-level)
           (cl-incf count)))
       nil 'tree)
      (message "%d books" count))))

(defun cpj/org-normalize-top-level-heading-separation ()
  "Ensure exactly one blank line before each top-level Org heading."
  (interactive)
  (org-with-wide-buffer
    (let (headings)
      (goto-char (point-min))
      (while (re-search-forward "^\\* " nil t)
        (push (line-beginning-position) headings))

      ;; Process from the bottom upward so edits do not disturb
      ;; the positions still to be visited.
      (dolist (heading headings)
        (goto-char heading)
        (unless (= (point) (point-min))
          (let ((end (point)))
            (forward-line -1)
            (while (and (not (bobp))
                        (looking-at-p "[[:blank:]]*$"))
              (forward-line -1))
            (forward-line 1)
            (delete-region (point) end)
            (insert "\n")))))))

(defun org-hide-comment-blocks ()
  "Fold all comment blocks in the current Org buffer.

Intended for `org-mode-hook', where it runs late so Org has
finished its normal buffer setup:

  (add-hook \\='org-mode-hook #\\='org-hide-comment-blocks 90)"
  (interactive)
  (org-with-wide-buffer
    (let ((positions
           (org-element-map (org-element-parse-buffer) 'comment-block
             (lambda (block)
               (org-element-property :begin block)))))
      (dolist (position positions)
        (goto-char position)
        (org-fold-hide-block-toggle t)))))

(defun cpj/org-toggle-checkbox-dwim ()
  "Toggle or create an Org checkbox at point.

On an existing checkbox, toggle its state.  Otherwise, ensure
the current element is a list item and add an unchecked checkbox."
  (interactive)
  (cond
   ((org-at-item-checkbox-p)
    (org-toggle-checkbox))
   ((org-at-item-p)
    (org-toggle-checkbox '(4)))
   (t
    (org-ctrl-c-minus)
    (org-toggle-checkbox '(4)))))

;; Add volume and number to Org export
(add-to-list 'org-export-options-alist
             '(:aimw-volume "VOLUME" nil nil t))
(add-to-list 'org-export-options-alist
             '(:aimw-number "NUMBER" nil nil t))

(defun cpj/aimw-latex-volume-line (text backend info)
  "Replace AIMW volume placeholder during LaTeX export.
Read VOLUME and NUMBER from the Org export environment INFO."
  (if (org-export-derived-backend-p backend 'latex)
      (let* ((keywords (plist-get info :keyword-alist))
	     (volume (plist-get info :aimw-volume))
	     (number (plist-get info :aimw-number)))
        (if (and volume number)
            (replace-regexp-in-string
             "AIMW_VOLUME_LINE"
             (format
              "\\begin{center}\\small Volume %s \\textperiodcentered\\ Number %s\\end{center}"
              volume number)
             text t t)
          text))
    text))

(add-to-list 'org-export-filter-final-output-functions
             #'cpj/aimw-latex-volume-line)


;;; auto-sort after capture (when variable set)

(defun my/org-sort ()
  "Sort all top-level Org entries alphabetically."
  (interactive)
  (save-mark-and-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (push-mark (point-max) nil t)
      (org-sort-entries nil ?a))))

(defvar-local cpj/org-sort-after-capture nil
  "Non-nil means sort this Org buffer after capture finalization.")

(defun cpj/org-sort-capture-target ()
  "Sort and save an opted-in Org capture target."
  (unless org-note-abort
    (when-let* ((marker org-capture-last-stored-marker)
                (buffer (marker-buffer marker)))
      (with-current-buffer buffer
        (when cpj/org-sort-after-capture
          (save-restriction
            (widen)
            (save-excursion
              (my/org-sort)))
          (save-buffer))))))


;;; org-agenda commands

(defcustom cpj/org-agenda-holiday-action 'dictionary
  "Action performed when `RET' is pressed on an Agenda holiday.

`message' identifies the line as a holiday.
`dictionary' looks up the holiday name using `dictionary-search'.
nil preserves normal Org Agenda behaviour."
  :type '(choice
          (const :tag "Display a message" message)
          (const :tag "Search the dictionary" dictionary)
          (const :tag "Use normal Org behaviour" nil))
  :group 'org-agenda)

(defvar cpj/org-agenda-lookup-marker nil
  "Marker for the Agenda position from which a lookup was started.")

(defun cpj/dictionary-do-matching-around
    (orig-fun word dictionary strategy function)
  "Fall back to browser when Dictionary finds no match for WORD."
  (condition-case err
      (funcall orig-fun word dictionary strategy function)
    (user-error
     (if (string-match-p
          "\\`No match for"
          (error-message-string err))
         (let ((buffer (current-buffer))
               (window cpj/org-agenda-lookup-window)
               (marker cpj/org-agenda-lookup-marker))
           (delete-windows-on buffer)

           ;; Wait until Dictionary has completely unwound before
           ;; cleaning up and restoring the Agenda position.
           (run-at-time
            0 nil
            (lambda ()
              (when (buffer-live-p buffer)
                (kill-buffer buffer))
              (when (and (window-live-p window)
                         (marker-buffer marker))
                (select-window window)
                (set-window-point window marker)
                (with-current-buffer (marker-buffer marker)
                  (when hl-line-mode
                    (hl-line-highlight))))))

           (browser-search word)
           (message nil))
       (signal (car err) (cdr err))))))

(advice-add 'dictionary-do-matching
            :around #'cpj/dictionary-do-matching-around)

(defun cpj/org-agenda-lookup-term (name)
  "Return a normalized lookup term from Agenda entry NAME."
  (let ((term (string-trim name)))

    ;; Remove Agenda time and separator.
    (setq term
          (string-trim
           (replace-regexp-in-string
            "\\`[0-9]+:[0-9]+[[:space:]┄]*"
            "" term)))

    ;; Remove trailing parenthetical information.
    (setq term
          (string-trim
           (replace-regexp-in-string
            "(.*)\\'"
            "" term)))

    ;; Remove trailing `Day'.
    (setq term
          (string-trim
           (replace-regexp-in-string
            "\\bDay\\'"
            "" term)))

    term))

(defun cpj/org-agenda-holiday-lookup (name)
  "Look up holiday NAME according to `cpj/org-agenda-holiday-action'."
  (pcase cpj/org-agenda-holiday-action
    ('message
     (message "%s is a holiday" name))

    ('dictionary
     (setq cpj/org-agenda-lookup-window (selected-window)
	   cpj/org-agenda-lookup-marker (point-marker))
     (dictionary-search
      (cpj/org-agenda-lookup-term name)))

    (_
     (org-agenda-switch-to))))

(defun cpj/org-agenda-return ()
  "Act appropriately on the current Org Agenda line.

Display configured Buddhist observances, look up Diary
observances, and visit ordinary Org Agenda entries."
  (interactive)
  (let* ((name
          (string-trim
           (buffer-substring-no-properties
            (line-beginning-position)
            (line-end-position))))
         (key
          (buddhist-observation-key-for-calendar-name name))
         (category
          (get-text-property (point) 'org-category)))
    (cond
     (key
      (buddhist-observation-display key))

     ((equal category "Diary")
      (cpj/org-agenda-holiday-lookup name))

     (t
      (org-agenda-switch-to)))))

(defun list-org-events-this-month (&optional month)
  "Display Org events for MONTH.

When called interactively with a prefix argument, prompt for MONTH.
Otherwise use the currently displayed calendar month, or the
current month if no calendar month is displayed."
  (interactive
   (list
    (when current-prefix-arg
      (read-number "Month: "))))
  (require 'org-agenda)
  (let* ((today (calendar-current-date))
         (month (or month
                    (and (boundp 'displayed-month)
                         displayed-month)
                    (nth 0 today)))
         (year (or (and (boundp 'displayed-year)
                        displayed-year)
                   (nth 2 today)))
         (org-agenda-span 'month)
         (org-agenda-start-on-weekday nil)
         (org-agenda-start-day
          (format "%04d-%02d-01" year month))
         (org-agenda-include-diary nil)
         (org-agenda-show-all-dates nil)
         (org-agenda-use-time-grid nil)
         (org-agenda-entry-types
	  '(:timestamp :sexp :scheduled :deadline))
	 (org-agenda-files (list cpj/org-agenda-file)))
    (org-agenda-list)))


;;;###autoload
(defun my/org-agenda-list ()
  "Refresh calendar data, then display the Org agenda."
  (interactive)
  (calendar-data-refresh-if-stale)
  (org-agenda-list))

(defun cpj/org-agenda-set-header ()
  "Remove redundant standard agenda headers."
  (when (derived-mode-p 'org-agenda-mode)
    (save-excursion
      (goto-char (point-min))
      (when (looking-at
	     (rx bol
		 (or "Week" "Fortnight" "Month")
		 "-agenda (W"
		 (+ digit)
		 (optional "-W" (+ digit))
		 "):"
		 "\n"))
        (replace-match "")))))

(defun cpj/org-agenda-register-diary-buffer ()
  "Register the diary buffer for cleanup when Org Agenda exits."
  (when-let* ((buf (get-buffer "diary")))
    (add-to-list 'org-agenda-new-buffers buf)))


;;; Org ad hoc code, quick hacks and workarounds
;; https://orgmode.org/worg/org-hacks.html

(defun org-back-to-top-level-heading ()
  "Go back to the current top level heading."
  (interactive)
  (or (re-search-backward "^\* " nil t)
      (goto-char (point-min))))

(defun ded/org-show-next-heading-tidily ()
  "Show next entry, keeping other entries closed."
  (if (save-excursion (end-of-line) (outline-invisible-p))
      (progn (org-show-entry) (show-children))
    (outline-next-heading)
    (unless (and (bolp) (org-on-heading-p))
      (org-up-heading-safe)
      (hide-subtree)
      (error "Boundary reached"))
    (org-overview)
    (org-reveal t)
    (org-show-entry)
    (show-children)))

(defun ded/org-show-previous-heading-tidily ()
  "Show previous entry, keeping other entries closed."
  (let ((pos (point)))
    (outline-previous-heading)
    (unless (and (< (point) pos) (bolp) (org-on-heading-p))
      (goto-char pos)
      (hide-subtree)
      (error "Boundary reached"))
    (org-overview)
    (org-reveal t)
    (org-show-entry)
    (show-children)))

(require 'cl-lib)
(require 'lunar)
(with-no-warnings (defvar date))
(defun org-lunar-phases ()
  "Show lunar phase in Agenda buffer."
  (require 'lunar)
  (let* ((phase-list (lunar-phase-list (nth 0 date) (nth 2 date)))
         (phase (cl-find-if (lambda (phase) (equal (car phase) date))
                            phase-list)))
    (when phase
      (concat (lunar-phase-name (nth 2 phase)) " "
              (substring (nth 1 phase) 0 5)))))

(defun org-check-misformatted-subtree ()
  "Check misformatted entries in the current buffer."
  (interactive)
  (outline-show-all)
  (org-map-entries
   (lambda ()
     (when (and (move-beginning-of-line 2)
                (not (looking-at org-heading-regexp)))
       (if (or (and (org-get-scheduled-time (point))
                    (not (looking-at (concat "^.*" org-scheduled-regexp))))
               (and (org-get-deadline-time (point))
                    (not (looking-at (concat "^.*" org-deadline-regexp)))))
           (when (y-or-n-p "Fix this subtree? ")
             (message "Call the function again when you're done fixing this subtree.")
             (recursive-edit))
         (message "All subtrees checked."))))))

(defun org-align-all-tables ()
  "Align all tables in a buffer."
  (interactive)
  (org-table-map-tables 'org-table-align 'quietly))

(defun org-transpose-paragraphs (arg)
  "Transpose the Org paragraph at point by ARG paragraphs.

This is intended for use from `org-metaup-hook' and `org-metadown-hook',
so that M-up and M-down move ordinary Org paragraphs instead of
transposing lines. After transposition, leave point at the first
non-whitespace character of the moved paragraph.

Do nothing in tables, headings, or list items, leaving Org's usual
behaviour unchanged.

Example:

  (add-to-list \\='org-metaup-hook
               (lambda () (interactive) (org-transpose-paragraphs -1)))
  (add-to-list \\='org-metadown-hook
               (lambda () (interactive) (org-transpose-paragraphs 1)))"
  (interactive "p")
  (when (and (not (or (org-at-table-p) (org-at-heading-p) (org-at-item-p)))
             (thing-at-point 'sentence))
    (transpose-paragraphs arg)
    (backward-paragraph)
    (re-search-forward "[[:graph:]]")
    (goto-char (match-beginning 0))
    t))

;;; org check-boxes
;; see https://orgmode.org/list/87r5718ytv.fsf@sputnik.localhost
(defun ndk/checkbox-list-complete ()
  (save-excursion
    (org-back-to-heading t)
    (let ((beg (point)) end)
      (end-of-line)
      (setq end (point))
      (goto-char beg)
      (if (re-search-forward "\\[\\([0-9]*%\\)\\]\\|\\[\\([0-9]*\\)/\\([0-9]*\\)\\]" end t)
	  (if (match-end 1)
	      (if (equal (match-string 1) "100%")
		  ;; all done - do the state change
		  (org-todo 'done)
		(org-todo 'todo))
	    (if (and (> (match-end 2) (match-beginning 2))
		     (equal (match-string 2) (match-string 3)))
		(org-todo 'done)
	      (org-todo 'todo)))))))
(eval-after-load 'org-list
  '(add-hook 'org-checkbox-statistics-hook (function ndk/checkbox-list-complete)))

;; org-chef tools
(defun cpj/refile-woksoflife ()
  "Move Woks of Life recipes into woksoflife.org."
  (interactive)
  (unless (buffer-file-name)
    (user-error "Current buffer is not visiting a file"))
  (let* ((source (current-buffer))
         (target-file
          (expand-file-name
           "woksoflife.org"
           (file-name-directory (buffer-file-name))))
         (target (find-file-noselect target-file))
         (recipes nil))
    ;; Collect matching level-one subtrees.
    (org-map-entries
     (lambda ()
       (when-let* ((url (org-entry-get nil "source-url")))
         (when (and (= (org-outline-level) 1)
                    (string-match-p "thewoksoflife\\.com" url))
           (push (cons (point-marker)
                       (save-excursion
                         (org-end-of-subtree t t)
                         (copy-marker (point))))
                 recipes))))
     nil 'file)

    (unless recipes
      (user-error "No matching recipes found"))

    (unless (yes-or-no-p
             (format "Move %d recipes to %s? "
                     (length recipes) target-file))
      (user-error "Cancelled"))

    ;; Copy recipes into destination, preserving their order.
    (with-current-buffer target
      (when (= (buffer-size) 0)
        (insert "#+TITLE: The Woks of Life\n"
                "#+STARTUP: fold\n\n"))
      (goto-char (point-max))
      (unless (bolp)
        (insert "\n"))
      (dolist (recipe (reverse recipes))
        (insert
         (with-current-buffer source
           (buffer-substring-no-properties
            (car recipe) (cdr recipe))))))

    ;; Delete original subtrees, working backwards.
    (with-current-buffer source
      (dolist (recipe recipes)
        (delete-region (car recipe) (cdr recipe))
        (set-marker (car recipe) nil)
        (set-marker (cdr recipe) nil)))

    (with-current-buffer target
      (save-buffer))
    (with-current-buffer source
      (save-buffer))

    (message "Moved %d recipes to %s"
             (length recipes) target-file)))

;; add longdash
(defun cpj/org-latex-longdash (text backend _info)
  "Render exactly four consecutive hyphens as four joined em dashes."
  (if (org-export-derived-backend-p backend 'latex)
      (replace-regexp-in-string
       "-+"
       (lambda (s)
         (if (string= s "----")
             (mapconcat #'identity
                        (make-list 4 "\\textemdash")
                        "\\kern-.11em")
           s))
       text t t)
    text))

(add-hook 'org-export-filter-plain-text-functions
          #'cpj/org-latex-longdash)


;;; Convert to org-mode from other formats
;; https://jao.io/blog/eww-to-org.html
(require 'eww)
(defun eww-to-org (&optional dest)
  "Render the current eww buffer using org markup.
If DEST, a buffer, is provided, insert the markup there."
  (interactive)
  (unless (org-region-active-p)
    (let ((shr-width 80)) (eww-readable)))
  (let* ((start (if (org-region-active-p) (region-beginning) (point-min)))
         (end (if (org-region-active-p) (region-end) (point-max)))
         (buff (or dest (generate-new-buffer "*eww-to-org*")))
         (link (eww-current-url))
         (title (or (plist-get eww-data :title) "")))
    (with-current-buffer buff
      (insert "#+title: " title "\n#+link: " link "\n\n")
      (org-mode))
    (save-excursion
      (goto-char start)
      (while (< (point) end)
        (let* ((p (point))
               (props (text-properties-at p))
               (k (seq-find (lambda (x) (plist-get props x))
                            '(shr-url image-url outline-level face)))
               (prop (and k (list k (plist-get props k))))
               (next (if prop
                         (next-single-property-change p (car prop) nil end)
                       (next-property-change p nil end)))
               (txt (buffer-substring (point) next))
               (txt (replace-regexp-in-string "\\*" "·" txt)))
          (with-current-buffer buff
            (insert
             (pcase prop
               ((and (or `(shr-url ,url) `(image-url ,url))
                     (guard (string-match-p "^http" url)))
                (let ((tt (replace-regexp-in-string "\n\\([^$]\\)" " \\1" txt)))
                  (org-link-make-string url tt)))
               (`(outline-level ,n)
                (concat (make-string (- (* 2 n) 1) ?*) " " txt "\n"))
               ('(face italic) (format "/%s/ " (string-trim txt)))
               ('(face bold) (format "*%s* " (string-trim txt)))
               (_ txt))))
          (goto-char next))))
    (pop-to-buffer buff)
    (goto-char (point-min))))

(defun markdown-convert-buffer-to-org ()
  "Convert the current Markdown buffer to a new Org buffer using Pandoc."
  (interactive)
  (let ((output (generate-new-buffer "*Markdown to Org*")))
    (if (zerop
         (call-process-region
          (point-min) (point-max)
          "pandoc" nil output nil
          "-f" "markdown_mmd-auto_identifiers"
          "-t" "org"
          "--wrap=none"))
        (progn
          (with-current-buffer output
            (org-mode)
            (goto-char (point-min)))
          (switch-to-buffer output))
      (display-buffer output)
      (user-error "Pandoc conversion failed"))))


;;; Teach org-mode to follow new protocols
(require 'ol)

(org-link-set-parameters "gemini" ; gemini://host/index.gmi
	:follow (lambda (path) (elpher-go (concat "gemini:" path)))
	:face '(:foreground "turquoise" :weight bold)
	:display 'full)

(org-link-set-parameters "gopher"
	:follow (lambda (path) (elpher-go (concat "gopher:" path)))
	:face '(:foreground "blue" :weight bold)
	:display 'full)

;; Support for links to man pages in Org mode
;; https://orgmode.org/manual/Adding-Hyperlink-Types.html
(org-link-set-parameters "man" ; [[man:printf][The printf manual]]
	:follow #'org-man-open
	:export #'org-man-export
	:store #'org-man-store-link)

(defcustom org-man-command 'man
	"The Emacs command to be used to display a man page."
	:group 'org-link
	:type '(choice (const man) (const woman)))

(defun org-man-open (path _)
"Visit the man page on PATH.
PATH should be a topic that can be thrown at the man command."
  (funcall org-man-command path))

(defun org-man-store-link ()
  "Store a link to a man page."
  (when (memq major-mode '(Man-mode woman-mode))
    ;; This is a man page, we do make this link.
    (let* ((page (org-man-get-page-name))
	   (link (concat "man:" page))
	   (description (format "Man page for %s" page)))
      (org-link-store-props
       :type "man"
       :link link
       :description description))))

(defun org-man-get-page-name ()
  "Extract the page name from the buffer name."
  ;; This works for both `Man-mode' and `woman-mode'.
  (if (string-match " \\(\\S-+\\)\\*" (buffer-name))
      (match-string 1 (buffer-name))
    (error "Cannot create link to this man page")))

(defun org-man-export (link description format _)
  "Export a man page link from Org files."
  (let ((path (format "http://man.he.net/?topic=%s&section=all" link))
	(desc (or description link)))
    (pcase format
      (`html (format "<a target=\"_blank\" href=\"%s\">%s</a>" path desc))
      (`latex (format "\\href{%s}{%s}" path desc))
      (`texinfo (format "@uref{%s,%s}" path desc))
      (`ascii (format "%s (%s)" desc path))
	;y(t path)
      )))

(provide 'org-functions)
;;; org-functions.el ends here

; LocalWords:  http pandoc mmd metadown metaup Org's printf href uref
; LocalWords:  bDay cardtable hline textperiodcentered woksoflife
; LocalWords:  thewoksoflife
