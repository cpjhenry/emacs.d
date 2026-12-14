;;; kaun.el --- Publishing tools for Gemini and Gopher -*- lexical-binding: t; -*-

;; 2026-11-30; revised 2026-12-11
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; The local publication trees are authoritative. Release material into
;; them deliberately; rsync distributes their contents over SSH.
;; Only dated flight logs are converted automatically. The root gophermap
;; is editorial; phlog/gophermap is generated and should not be edited.
;; `kaun-publish' publishes Gemini and, optionally, its Gopher mirror.
;; A prefix argument previews BOTH local generation and remote transfers
;; without changing either publication tree. Historical phlogs before
;; `kaun-mirror-start-date' are preserved, even if Gemini counterparts exist.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-expand)

(defgroup kaun nil
  "Tools for publishing Gemini capsules and Gopher sites."
  :group 'applications
  :prefix "kaun-")

(defcustom kaun-gemini-directory "~/Documents/gemini/"
  "Local directory containing the Gemini capsule."
  :type 'directory :group 'kaun)

(defcustom kaun-gemini-destination "overcat:/srv/gemini/"
  "Remote rsync destination for the Gemini capsule."
  :type 'string :group 'kaun)

(defcustom kaun-gopher-directory "~/Documents/gopher/"
  "Local directory containing the Gopher publication tree."
  :type 'directory :group 'kaun)

(defcustom kaun-gopher-destination "circumlunar:/home/cpj/gopher/"
  "Remote rsync destination for the Gopher publication tree."
  :type 'string :group 'kaun)

(defcustom kaun-gemlog-directory "users/cpj/"
  "Flight log directory relative to `kaun-gemini-directory'."
  :type 'string :group 'kaun)

(defcustom kaun-phlog-directory "phlog/"
  "Phlog directory relative to `kaun-gopher-directory'."
  :type 'string :group 'kaun)

(defcustom kaun-gemini-url "gemini://kaun.ca/"
  "Public base URL of the Gemini capsule, including trailing slash."
  :type 'string :group 'kaun)

(defcustom kaun-gopher-host "zaibatsu.circumlunar.space"
  "Public Gopher hostname (not the SSH alias)."
  :type 'string :group 'kaun)

(defcustom kaun-gopher-port 70
  "Public Gopher port."
  :type 'integer :group 'kaun)

(defcustom kaun-gopher-selector "/~cpj/"
  "Public selector prefix of the Gopher publication root."
  :type 'string :group 'kaun)

(defcustom kaun-auto-mirror t
  "Whether `kaun-publish' generates and publishes the Gopher mirror."
  :type 'boolean :group 'kaun)

(defcustom kaun-mirror-start-date "20261130"
  "Earliest YYYYMMDD flight log eligible for automatic mirroring.
Earlier posts are historical and their Gopher versions are not changed.
Nil allows every dated Gemini post to be mirrored, including overwriting
an existing same-date phlog. At or after the cutoff, Gemini is authoritative."
  :type '(choice (const :tag "All dates" nil) string) :group 'kaun)

(defcustom kaun-rsync-excludes '(".DS_Store" ".~/***" "*~")
  "Patterns excluded when publishing either tree."
  :type '(repeat string) :group 'kaun)

(defcustom kaun-gopher-excludes nil
  "Additional rsync exclusion patterns for Gopher.
By default the curated Gopher tree is published in full, apart from
`kaun-rsync-excludes'."
  :type '(repeat string) :group 'kaun)

(defcustom kaun-auto-index t
  "Whether `kaun-publish' generates a Gemini log index."
  :type 'boolean
  :group 'kaun)

(defcustom kaun-gemlog-title "Gemlog"
  "Heading for the automatically generated Gemini log index."
  :type 'string
  :group 'kaun)

(defcustom kaun-gemini-delete t
  "Whether Gemini synchronization removes remote-only files.
This retains the behaviour of the original `kaun-publish'."
  :type 'boolean :group 'kaun)

(defcustom kaun-gopher-delete nil
  "Whether Gopher synchronization removes remote-only files.
Enable only after reconciling the local and remote collections."
  :type 'boolean :group 'kaun)

(defcustom kaun-gopher-fill-column 70
  "Column at which to wrap prose in generated phlog entries.
Nil preserves the original line lengths."
  :type '(choice (integer :tag "Column")
                 (const :tag "No wrapping" nil))
  :group 'kaun)

(defcustom kaun-rsync-program "rsync"
  "Executable used for synchronization."
  :type 'string :group 'kaun)

(defcustom kaun-author "cpj"
  "Author identifier used when creating a flight log."
  :type 'string :group 'kaun)

(defvar kaun--process nil "Current rsync process.")
(defvar kaun--busy nil "Non-nil during a publishing operation.")
(defvar kaun--output-buffer "*kaun*")

(defun kaun--directory (directory)
  "Return DIRECTORY as an absolute directory name; require it to exist."
  (let ((dir (file-name-as-directory (expand-file-name directory))))
    (unless (file-directory-p dir)
      (user-error "Publication directory does not exist: %s" dir))
    dir))

(defun kaun--subdirectory (relative root)
  "Resolve RELATIVE beneath ROOT, rejecting escapes and symlink escapes."
  (let ((dir (file-name-as-directory (expand-file-name relative root))))
    (unless (and (not (file-name-absolute-p relative))
                 (file-in-directory-p dir root)
                 (not (file-symlink-p (directory-file-name dir))))
      (user-error "Directory must be within publication tree: %s" relative))
    dir))

(defun kaun--read (file)
  "Read FILE as UTF-8 text, normalizing line endings."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents file))
    (buffer-string)))

(defun kaun--write-if-changed (file content)
  "Write CONTENT to FILE only when different; return non-nil if written.
Never follow a symbolic link when writing generated material."
  (when (file-symlink-p file)
    (user-error "Refusing to overwrite symbolic link: %s" file))
  (unless (and (file-exists-p file) (string= (kaun--read file) content))
    (let* ((existing (file-exists-p file))
           (mode (if existing (file-modes file) #o644))
           (tmp (make-temp-file (expand-file-name ".kaun-" (file-name-directory file)))))
      (unwind-protect
          (progn
            (let ((coding-system-for-write 'utf-8-unix))
              (write-region content nil tmp nil 'silent))
            (set-file-modes tmp mode)
            (rename-file tmp file t)
            t)
        (when (file-exists-p tmp) (delete-file tmp))))))

(defun kaun--log (format-string &rest args)
  "Append formatted message to the publishing buffer."
  (with-current-buffer (get-buffer-create kaun--output-buffer)
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert (apply #'format format-string args) "\n"))))

(defun kaun--dated-files (directory extension)
  "Return regular, non-symlink YYYYMMDD.EXTENSION files in DIRECTORY."
  (cl-remove-if-not
   (lambda (file) (and (file-regular-p file) (not (file-symlink-p file))))
   (directory-files directory t
                    (concat "\\`[0-9]\\{8\\}\\." (regexp-quote extension) "\\'"))))

(defun kaun--public-url (file)
  "Return the public Gemini URL of local FILE."
  (concat (string-remove-suffix "/" kaun-gemini-url) "/"
          (file-relative-name file (expand-file-name kaun-gemini-directory))))

(defun kaun--link-url (target base)
  "Resolve TARGET relative to BASE; preserve absolute protocol URLs."
  (if (string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*:" target)
      target
    ;; Emacs does not ship a Gemini URL scheme handler.  HTTPS has the
    ;; same hierarchical path semantics; restore Gemini after expansion.
    (let ((expanded (url-expand-file-name
                     target (concat "https:" (string-remove-prefix "gemini:" base)))))
      (concat "gemini:" (string-remove-prefix "https:" expanded)))))

(defun kaun--wrap-prose (line)
  "Hard-wrap a line of Gemtext prose for Gopher."
  (if (or (null kaun-gopher-fill-column)
          (<= (string-width line) kaun-gopher-fill-column))
      line
    (with-temp-buffer
      (let ((fill-column kaun-gopher-fill-column)
            (fill-prefix nil)
            (adaptive-fill-mode nil)
            (sentence-end-double-space nil))
        (insert line)
        (when (string-prefix-p "* " line)
          (setq fill-prefix "  "))
        (fill-region-as-paragraph (point-min) (point-max))
        (buffer-string)))))

(defun kaun--gemtext-to-text (content base)
  "Convert Gemtext CONTENT into readable plain text for Gopher.
Resolve relative links against BASE. Preserve preformatted lines and
ordinary prose, remove fence delimiters and heading markup."
  (let ((preformatted nil) lines)
    (dolist (line (split-string content "\n"))
      (cond
       ((string-prefix-p "```" line)
        (setq preformatted (not preformatted)))
       (preformatted (push line lines))
       ((string-match "\\`=>[ \t]*\\([^ \t\r\n]+\\)\\(?:[ \t]+\\(.*\\)\\)?\\'" line)
        (let* ((target (match-string 1 line))
               (label (string-trim (or (match-string 2 line) "")))
               (url (kaun--link-url target base)))
          (push (if (or (string-empty-p label) (string= label url))
                    url
                  (format "%s\n  %s" label url))
                lines)))
       ((string-match "\\`#\\{1,3\\}[ \t]+\\(.*\\)\\'" line)
        (push (match-string 1 line) lines))
       (t (push (kaun--wrap-prose line) lines))))
    (let ((result (mapconcat #'identity (nreverse lines) "\n")))
      (if (string-suffix-p "\n" result) result (concat result "\n")))))

(defun kaun--title (file)
  "Use the first nonblank line of FILE as its phlog title."
  (let ((line (cl-find-if (lambda (s) (not (string-blank-p s)))
                          (split-string (kaun--read file) "\n"))))
    (if line
        (string-trim (replace-regexp-in-string "\\`#\\{1,3\\}[ \t]+" "" line))
      (file-name-base file))))

(defun kaun--gopher-field (value)
  "Remove characters that would corrupt a Gopher menu field."
  (replace-regexp-in-string "[\t\r\n]" " " value))

(defun kaun--gophermap (directory)
  "Generate the phlog menu for DIRECTORY, newest dated entry first."
  (let ((prefix (concat (string-remove-suffix "/" kaun-gopher-selector)
                        "/" (string-remove-suffix "/" kaun-phlog-directory) "/")))
    (concat
     (mapconcat
      (lambda (line)
	(format "i%s\t/\t%s\t%d\n"
		line kaun-gopher-host kaun-gopher-port))
      '("== Phlog =="
	""
	"Automatically generated by kaun.el."
	"")
      "")
     (mapconcat
      (lambda (file)
        (let* ((date (file-name-base file))
               (display-date (format "%s-%s-%s" (substring date 0 4)
                                     (substring date 4 6) (substring date 6 8))))
          (format "0%s  %s\t%s%s\t%s\t%d"
                  display-date (kaun--gopher-field (kaun--title file))
                  prefix (file-name-nondirectory file)
                  kaun-gopher-host kaun-gopher-port)))
      (sort (kaun--dated-files directory "txt")
            (lambda (a b) (string< b a))) "\n")
     "\n")))

(defun kaun--mirror (gemini gopher)
  "Generate eligible flight logs from GEMINI in GOPHER and rebuild menu.
Return number of changed generated files. Log each actual change."
  (let ((source (kaun--subdirectory kaun-gemlog-directory gemini))
        (dest (kaun--subdirectory kaun-phlog-directory gopher))
        (count 0))
    (unless (file-directory-p source)
      (user-error "Flight log directory does not exist: %s" source))
    (when (and kaun-mirror-start-date
               (not (string-match-p "\\`[0-9]\\{8\\}\\'" kaun-mirror-start-date)))
      (user-error "Invalid `kaun-mirror-start-date' (expected YYYYMMDD)"))
    (make-directory dest t)
    (dolist (file (kaun--dated-files source "gmi"))
      (let ((date (file-name-base file)))
        (when (or (null kaun-mirror-start-date)
                  (not (string< date kaun-mirror-start-date)))
          (let ((target (expand-file-name (concat date ".txt") dest)))
            (when (kaun--write-if-changed
                   target (kaun--gemtext-to-text (kaun--read file)
                                                  (kaun--public-url file)))
              (cl-incf count)
              (kaun--log "Generated: %s" (file-relative-name target gopher)))))))
    (when (kaun--write-if-changed (expand-file-name "gophermap" dest)
                                 (kaun--gophermap dest))
      (cl-incf count)
      (kaun--log "Generated: %sgophermap" (file-name-as-directory kaun-phlog-directory)))
    (kaun--log "Mirror: %d generated file(s) changed." count)
    count))

(defun kaun--rsync-args (protocol source dry-run)
  "Build rsync arguments for PROTOCOL and SOURCE, optionally DRY-RUN."
  (let ((gopher (eq protocol 'gopher)))
    (append
     (list "-ai")
     (when dry-run '("--dry-run"))
     (when gopher '("--checksum" "--no-perms" "--no-owner" "--no-group" "--safe-links"))
     (when (if gopher kaun-gopher-delete kaun-gemini-delete) '("--delete"))
     (mapcar (lambda (pattern) (concat "--exclude=" pattern))
             (append kaun-rsync-excludes (when gopher kaun-gopher-excludes)))
     (list "--" (file-name-as-directory source)
           (if gopher kaun-gopher-destination kaun-gemini-destination)))))

(defun kaun--stage-tree (source stage)
  "Copy SOURCE into a private child of STAGE for a read-only preview.
Preserve symbolic links rather than following them."
  (let ((tree (expand-file-name "tree/" stage)))
    (make-directory tree)
    (unless (eq 0 (call-process kaun-rsync-program nil
                               (get-buffer-create kaun--output-buffer) nil
                               "-a" "--" source tree))
      (user-error "Could not stage Gopher tree for preview"))
    tree))

(defun kaun--finish (stage message)
  "Clean up temporary STAGE and release the publishing lock."
  (setq kaun--busy nil kaun--process nil)
  (when stage
    (condition-case err
        (delete-directory stage t)
      (error (kaun--log "Temporary directory cleanup failed: %s" err))))
  (kaun--log "%s" message))

(defun kaun--run-jobs (jobs stage dry-run)
  "Run rsync JOBS sequentially, cleaning up STAGE on completion.
Stop on the first failed transfer. DRY-RUN controls the final message."
  (if (null jobs)
      (kaun--finish stage (if dry-run "Preview complete; nothing published."
                           "Publication complete."))
    (let* ((job (car jobs))
           (protocol (car job))
           (args (cdr job))
           (buffer (get-buffer-create kaun--output-buffer)))
      (kaun--log "\n%s: %s" (capitalize (symbol-name protocol))
                 (mapconcat #'shell-quote-argument (cons kaun-rsync-program args) " "))
      (condition-case err
          (setq kaun--process
                (make-process
                 :name "kaun-rsync" :buffer buffer
                 :command (cons kaun-rsync-program args)
                 :connection-type 'pipe :noquery t
                 :sentinel
                 (lambda (process event)
                   (when (memq (process-status process) '(exit signal failed))
                     (if (and (eq (process-status process) 'exit)
                              (zerop (process-exit-status process)))
                         (kaun--run-jobs (cdr jobs) stage dry-run)
                       (kaun--finish stage
                                     (format "%s failed: %sRemaining transfers skipped."
                                             protocol event)))))))
        (error (kaun--finish stage (format "Cannot start rsync: %s" err)))))))

(defun kaun--publish (gemini-p gopher-p mirror-p dry-run)
  "Prepare publication; sync GEMINI-P and GOPHER-P, generate if MIRROR-P.
DRY-RUN uses a temporary Gopher tree so no local files are rewritten."
  (when kaun--busy (user-error "Kaun publishing process already running"))
  (unless (executable-find kaun-rsync-program)
    (user-error "Cannot find rsync executable: %s" kaun-rsync-program))
  (let ((gemini (when (or gemini-p mirror-p) (kaun--directory kaun-gemini-directory)))
        (gopher (when gopher-p (kaun--directory kaun-gopher-directory)))
        stage jobs)
    (with-current-buffer (get-buffer-create kaun--output-buffer)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (fundamental-mode)
        (local-set-key (kbd "q") #'quit-window)))
    (display-buffer kaun--output-buffer)
    (setq kaun--busy t)
    (condition-case err
        (progn
          (kaun--log "%s" (if dry-run "Kaun publication preview" "Kaun publication"))
          (when mirror-p
            (when dry-run
              (setq stage (make-temp-file "kaun-preview-" t))
              (setq gopher (kaun--stage-tree gopher stage)))
            (kaun--mirror gemini gopher))
          (when gemini-p
            (push (cons 'gemini (kaun--rsync-args 'gemini gemini dry-run)) jobs))
          (when gopher-p
            (push (cons 'gopher (kaun--rsync-args 'gopher gopher dry-run)) jobs))
          (kaun--run-jobs (nreverse jobs) stage dry-run))
      ((error quit)
       (kaun--finish stage (format "Publication aborted: %s" err))
       (signal (car err) (cdr err))))))

;;;###autoload
(defun kaun-publish (&optional dry-run)
  "Publish the Gemini capsule and, if enabled, its Gopher mirror.
With prefix argument DRY-RUN, preview generation and synchronization
without modifying the local or remote publication trees."
  (interactive "P")
  (kaun--publish t kaun-auto-mirror kaun-auto-mirror dry-run))

;;;###autoload
(defun kaun-sync-gemini (&optional dry-run)
  "Synchronize the Gemini tree only. With prefix argument, preview."
  (interactive "P")
  (kaun--publish t nil nil dry-run))

;;;###autoload
(defun kaun-sync-gopher (&optional dry-run)
  "Synchronize the existing Gopher tree only, without regenerating files.
With prefix argument DRY-RUN, preview the transfer."
  (interactive "P")
  (kaun--publish nil t nil dry-run))

;;;###autoload
(defun kaun-mirror (&optional dry-run)
  "Generate the local Gopher phlog and menu without publishing.
With prefix argument DRY-RUN, preview generation in a temporary tree."
  (interactive "P")
  (when kaun--busy (user-error "Kaun publishing process already running"))
  (let ((gemini (kaun--directory kaun-gemini-directory))
        (gopher (kaun--directory kaun-gopher-directory))
        stage)
    (unwind-protect
        (progn
          (with-current-buffer (get-buffer-create kaun--output-buffer)
            (let ((inhibit-read-only t)) (erase-buffer) (fundamental-mode)
                 (local-set-key (kbd "q") #'quit-window)))
          (display-buffer kaun--output-buffer)
          (when dry-run
            (setq stage (make-temp-file "kaun-preview-" t))
            (setq gopher (kaun--stage-tree gopher stage)))
          (kaun--mirror gemini gopher)
          (kaun--log "%s" (if dry-run "Preview complete; no local changes."
                             "Local mirror complete; nothing published.")))
      (when stage (delete-directory stage t)))))

;;;###autoload
(defun kaun-new-entry (title)
  "Create today's flight log entry with TITLE."
  (interactive "sFlight log title: ")
  (require 'calendar)
  (let* ((now (current-time))
         (date (calendar-current-date))
         (directory (kaun--subdirectory kaun-gemlog-directory
                                       (kaun--directory kaun-gemini-directory)))
         (file (expand-file-name (format-time-string "%Y%m%d.gmi" now) directory)))
    (make-directory directory t)
    (find-file file)
    (when (zerop (buffer-size))
      (insert (format "# %s\n%s/%s\n" title (format-time-string "%F" now) kaun-author))
      ;; The personal calendar extension is optional for other users.
      (when (and (require 'ind nil t) (fboundp 'ind--roman-calendar-line))
        (insert (ind--roman-calendar-line date t) "\n"))
      (insert "\nSi vales, bene est; ego valeo.\n\n"))
    (goto-char (point-max))))

(provide 'kaun)

;;; kaun.el ends here
