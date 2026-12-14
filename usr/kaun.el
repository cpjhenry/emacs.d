;;; kaun.el --- Publishing tools for Gemini and Gopher -*- lexical-binding: t; -*-

;; Author: cpj
;; Created: 2026-11-29
;; Revised: 2026-12-11
;; Version: 1.0.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: hypermedia, comm, tools
;; URL: gemini://kaun.ca/

;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; OVERVIEW
;;
;; Kaun provides an integrated publishing environment for Gemini and
;; Gopher within Emacs.  It supports the creation of dated log entries,
;; automatic index generation, conversion of Gemtext into Gopher text,
;; and synchronization of publication trees using rsync.
;;
;; Gemini is the primary authoring format.  A Gopher edition of the
;; gemlog may be generated and published automatically.
;;
;; Kaun is independent of any particular Gemini or Gopher server
;; implementation.  It generates conventional Gemtext indexes and
;; Gopher menus without requiring server-side generation facilities.
;;
;; The local publication trees are authoritative.  Material is placed
;; into them deliberately; rsync distributes their contents.  No local
;; publication database, timestamp cache or manifest is required.
;;
;; REQUIREMENTS
;;
;; - GNU Emacs 29.1 or later.
;; - rsync, available locally and at each remote rsync destination.
;; - SSH access to the remote hosts when publishing over SSH.
;; - A configured Gemini server and, optionally, a Gopher server.
;;
;; SSH authentication should be configured so that rsync can operate
;; without interactive intervention.
;;
;; No additional Emacs packages are required.
;;
;; INSTALLATION
;;
;; Place kaun.el in a directory on your Emacs `load-path' and add:
;;
;;   (require 'kaun)
;;
;; Alternatively, use `use-package', as illustrated below.
;;
;; CONFIGURATION
;;
;; All user-configurable variables are available through:
;;
;;   M-x customize-group RET kaun RET
;;
;; The following example illustrates a configuration supporting both
;; Gemini and Gopher.  Substitute your own paths, hostnames and URLs.
;;
;;   (use-package kaun
;;     :ensure nil
;;     :custom
;;     (kaun-gemini-directory "~/Documents/gemini/")
;;     (kaun-gemini-destination "gemhost:/srv/gemini/")
;;     (kaun-gemini-url "gemini://example.org/")
;;     (kaun-gemlog-directory "gemlog/")
;;     (kaun-gemlog-title "Gemlog")
;;     (kaun-auto-index t)
;;     (kaun-auto-mirror t)
;;     (kaun-gopher-directory "~/Documents/gopher/")
;;     (kaun-gopher-destination "gopherhost:/srv/gopher/")
;;     (kaun-gopher-host "example.org")
;;     (kaun-gopher-port 70)
;;     (kaun-gopher-selector "/")
;;     (kaun-phlog-directory "phlog/")
;;     (kaun-gopher-fill-column 70)
;;     (kaun-gemini-delete nil)
;;     (kaun-gopher-delete nil))
;;
;; The remote destinations use rsync syntax and may reference aliases
;; defined in ~/.ssh/config.
;;
;; Public URLs and hostnames describe how readers access the published
;; material, rather than how the publisher connects to the server.
;;
;; For Gemini-only publication, set `kaun-auto-mirror' to nil.
;; No Gopher publication tree or destination is then required for
;; ordinary use of `kaun-publish'.
;;
;; PUBLICATION TREES
;;
;; A typical local directory structure is:
;;
;;   gemini/
;;     index.gmi
;;     gemlog/
;;       index.gmi
;;       YYYYMMDD.gmi
;;
;;   gopher/
;;     gophermap
;;     phlog/
;;       gophermap
;;       YYYYMMDD.txt
;;
;; Both publication trees may contain additional files and directories.
;; Their contents are synchronized in full, subject to the configured
;; rsync exclusions.
;;
;; Only dated YYYYMMDD.gmi files in the configured gemlog directory
;; are automatically converted to Gopher text.  Other capsule material
;; is not mirrored automatically.
;;
;; COMMANDS
;;
;; `kaun-new-entry'
;;     Create today's dated Gemtext log entry.  If the file already
;;     exists, visit it without replacing its contents.
;;
;; `kaun-index'
;;     Generate the local Gemini log index without publishing.
;;
;; `kaun-mirror'
;;     Generate the local Gopher equivalents of eligible Gemini
;;     entries and rebuild the phlog gophermap without publishing.
;;
;; `kaun-sync-gemini'
;;     Synchronize the Gemini publication tree without generating
;;     or converting any material.
;;
;; `kaun-sync-gopher'
;;     Synchronize the Gopher publication tree without generating
;;     or converting any material.
;;
;; `kaun-publish'
;;     Generate the Gemini log index and Gopher mirror as configured,
;;     then synchronize the appropriate publication trees.
;;
;; All commands except `kaun-new-entry' accept a prefix argument
;; for a non-destructive preview.
;;
;; For example:
;;
;;   C-u M-x kaun-publish
;;
;; previews both local generation and remote synchronization without
;; modifying either publication tree.
;;
;; Publication results are displayed in the *kaun* buffer.  Remote
;; transfers run asynchronously and sequentially.  If a transfer fails,
;; subsequent transfers are not attempted.
;;
;; GEMINI INDEX GENERATION
;;
;; When `kaun-auto-index' is non-nil, `kaun-publish' generates an
;; index.gmi in the configured gemlog directory.
;;
;; Entries are presented in reverse chronological order.  Dates are
;; derived from filenames and titles from the first nonempty Gemtext
;; heading outside preformatted blocks.  Relative links are used.
;;
;; The resulting index follows the Gemini subscription convention,
;; allowing compatible feed readers to subscribe directly to the log
;; without requiring a separate Atom feed.
;;
;; An existing index without Kaun's attribution is never overwritten.
;; To adopt an existing manually maintained index, preserve it
;; elsewhere before allowing Kaun to generate its replacement.
;;
;; Set `kaun-auto-index' to nil to retain a manually maintained index
;; or use the Gemini server's native directory listing facilities.
;;
;; GOPHER MIRRORING
;;
;; When `kaun-auto-mirror' is non-nil, `kaun-publish' converts eligible
;; Gemini log entries into corresponding plain-text phlog entries.
;;
;; Gemtext headings are rendered as plain text, links are rendered
;; as readable references, and relative URLs are expanded.  Prose is
;; hard-wrapped according to `kaun-gopher-fill-column', while
;; preformatted content is preserved.
;;
;; The phlog gophermap is generated from all dated text files in the
;; phlog directory, including historical Gopher-only entries.
;;
;; When migrating an established phlog, set `kaun-mirror-start-date'
;; to the earliest date eligible for automatic conversion, expressed
;; as a YYYYMMDD string.
;;
;; Entries preceding this date are preserved even when corresponding
;; Gemini entries exist.
;;
;; A nil value makes all dated Gemini entries eligible for conversion,
;; including replacement of existing same-date Gopher entries.
;;
;; EDITORIAL CONVENTIONS
;;
;; The principal Gemini index and root Gopher gophermap are editorial
;; files and are maintained by the publisher.
;;
;; The automatically generated gemlog index and phlog gophermap
;; should not be edited manually while generation is enabled.
;; Both bear an attribution identifying Kaun as their generator.
;;
;; Generated Gopher equivalents should likewise be edited at their
;; Gemini source rather than in the derived text files.
;;
;; Generated files are rewritten only when their contents change.
;; Repeated publication of unchanged material should therefore
;; require no further content transfers.
;;
;; SYNCHRONIZATION AND DELETION
;;
;; Synchronization is unidirectional, from the local publication
;; tree to its remote destination.
;;
;; The variables `kaun-gemini-delete' and `kaun-gopher-delete'
;; determine whether remote-only files are removed during publication.
;;
;; Enable deletion only after reconciling the local and remote
;; collections and establishing the local trees as authoritative.
;;
;; Always preview publication after changing destinations, deletion
;; policies or the structure of an established publication tree.
;;
;; The ordinary publishing workflow is:
;;
;;   Write.  Save.  Publish.
;;
;; DESIGN PRINCIPLES
;;
;; Synchronization is a technical operation; publication is an
;; editorial decision.
;;
;; Presence in a publication tree constitutes authorization for
;; publication, subject to the configured exclusions.
;;
;; Editorial files are maintained by humans; derivative files are
;; maintained by software; distribution is maintained by rsync.
;;
;; Kaun follows the Principle of Least Astonishment (PLA) and the
;; Principle of Least Exasperation (PLE), as described in
;; "A Calculus of Exasperation: On the Philosophy of Software Design":
;;
;;   gemini://kaun.ca/exasperation.gmi
;;
;; Write once, publish twice.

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

(defcustom kaun-gemini-destination nil
  "Remote rsync destination for the Gemini capsule."
  :type '(choice (const :tag "Not configured" nil) string)
  :group 'kaun)

(defcustom kaun-gopher-directory "~/Documents/gopher/"
  "Local directory containing the Gopher publication tree."
  :type 'directory :group 'kaun)

(defcustom kaun-gopher-destination nil
  "Remote rsync destination for the Gopher publication tree."
  :type '(choice (const :tag "Not configured" nil) string)
  :group 'kaun)

(defcustom kaun-gemlog-directory "gemlog/"
  "Flight log directory relative to `kaun-gemini-directory'."
  :type 'string :group 'kaun)

(defcustom kaun-phlog-directory "phlog/"
  "Phlog directory relative to `kaun-gopher-directory'."
  :type 'string :group 'kaun)

(defcustom kaun-gemini-url "gemini://example.org/"
  "Public base URL of the Gemini capsule, including trailing slash."
  :type 'string :group 'kaun)

(defcustom kaun-gopher-host "example.org"
  "Public Gopher hostname (not the SSH alias)."
  :type 'string :group 'kaun)

(defcustom kaun-gopher-port 70
  "Public Gopher port."
  :type 'integer :group 'kaun)

(defcustom kaun-gopher-selector "/"
  "Public selector prefix of the Gopher publication root."
  :type 'string :group 'kaun)

(defcustom kaun-auto-mirror t
  "Whether `kaun-publish' generates and publishes the Gopher mirror."
  :type 'boolean :group 'kaun)

(defcustom kaun-mirror-start-date nil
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

(defcustom kaun-gemini-delete nil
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

(defcustom kaun-author (user-login-name)
  "Author identifier used when creating a flight log."
  :type 'string :group 'kaun)

(defcustom kaun-salutation ""
  "Optional salutation inserted into new log entries."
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
  "Use the first non-blank line of FILE as its phlog title."
  (let ((line (cl-find-if (lambda (s) (not (string-blank-p s)))
                          (split-string (kaun--read file) "\n"))))
    (if line
        (string-trim (replace-regexp-in-string "\\`#\\{1,3\\}[ \t]+" "" line))
      (file-name-base file))))

(defconst kaun--index-attribution "Automatically generated by kaun.el."
  "Ownership marker and public attribution for generated Gemini indexes.")

(defun kaun--gemtext-title (file)
  "Return the first nonempty Gemtext heading in FILE, outside fences.
Fall back to the filename without its extension if no heading exists."
  (let ((preformatted nil))
    (or (catch 'title
          (dolist (line (split-string (kaun--read file) "\n"))
            (cond
             ((string-prefix-p "```" line)
              (setq preformatted (not preformatted)))
             ((and (not preformatted)
                   (string-match "\\`#\\{1,3\\}\\([^#].*\\)\\'" line))
              (let ((title (string-trim (match-string 1 line))))
                (unless (string-empty-p title)
                  (throw 'title title)))))))
        (file-name-base file))))

(defun kaun--display-date (file)
  "Format the YYYYMMDD basename of FILE as YYYY-MM-DD."
  (let ((date (file-name-base file)))
    (format "%s-%s-%s" (substring date 0 4)
            (substring date 4 6) (substring date 6 8))))

(defun kaun--gemlog-index (directory)
  "Return a subscribable Gemtext index of dated posts in DIRECTORY."
  (when (or (string-blank-p kaun-gemlog-title)
            (string-match-p "[\r\n]" kaun-gemlog-title))
    (user-error "`kaun-gemlog-title' must be a nonempty single line"))
  (concat
   (format "# %s\n\n%s\n\n" kaun-gemlog-title kaun--index-attribution)
   (mapconcat
    (lambda (file)
      (format "=> %s %s %s\n" (file-name-nondirectory file)
              (kaun--display-date file) (kaun--gemtext-title file)))
    (sort (kaun--dated-files directory "gmi")
          (lambda (a b) (string< b a)))
    "")))

(defun kaun--generated-index-p (content)
  "Return non-nil if CONTENT bears Kaun's generated index header."
  (string-match-p
   (concat "\\`# [^\n]+\n\n" (regexp-quote kaun--index-attribution) "\n")
   content))

(defun kaun--generate-index (gemini &optional dry-run)
  "Generate the Gemini log index under GEMINI; return 0 or 1 changes.
With DRY-RUN, compare without writing.  Refuse unmanaged indexes and links."
  (let* ((directory (kaun--subdirectory kaun-gemlog-directory gemini))
         (file (expand-file-name "index.gmi" directory)))
    (unless (file-directory-p directory)
      (user-error "Flight log directory does not exist: %s" directory))
    (when (file-symlink-p file)
      (user-error "Refusing to overwrite symbolic link: %s" file))
    (let* ((old (when (file-exists-p file) (kaun--read file)))
           (content (kaun--gemlog-index directory))
           (changed (not (equal old content))))
      (when (and old (not (kaun--generated-index-p old)))
        (user-error "Unmanaged Gemini index: %s (move it aside or disable kaun-auto-index)"
                    file))
      (when changed
        (unless dry-run (kaun--write-if-changed file content))
        (kaun--log "%s: %s" (if dry-run "Would generate" "Generated")
                   (file-relative-name file gemini)))
      (kaun--log "Gemini index: %d generated file(s) %s."
                 (if changed 1 0) (if dry-run "would change" "changed"))
      (if changed 1 0))))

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

(defun kaun--stage-tree (source stage &optional name)
  "Copy SOURCE into a private child of STAGE for a read-only preview.
NAME selects the child directory (default tree/).
Preserve symbolic links rather than following them."
  (let ((tree (file-name-as-directory
               (expand-file-name (or name "tree/") stage))))
    (make-directory tree)
    (unless (eq 0 (call-process kaun-rsync-program nil
                               (get-buffer-create kaun--output-buffer) nil
                               "-a" "--" source tree))
      (user-error "Could not stage publication tree for preview: %s" source))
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

(defun kaun--publish (gemini-p gopher-p mirror-p dry-run &optional index-p)
  "Prepare publication; sync GEMINI-P and GOPHER-P, generate if MIRROR-P.
INDEX-P enables generation of the Gemini log index.
DRY-RUN uses temporary trees so no local files are rewritten."
  (when kaun--busy (user-error "Kaun publishing process already running"))
  (when (and gemini-p
             (not (and (stringp kaun-gemini-destination)
                       (not (string-blank-p kaun-gemini-destination)))))
    (user-error "Configure `kaun-gemini-destination' first"))

  (when (and gopher-p
             (not (and (stringp kaun-gopher-destination)
                       (not (string-blank-p kaun-gopher-destination)))))
    (user-error "Configure `kaun-gopher-destination' first"))
  (unless (executable-find kaun-rsync-program)
    (user-error "Cannot find rsync executable: %s" kaun-rsync-program))
  (let* ((gemini (when (or gemini-p mirror-p index-p)
                   (kaun--directory kaun-gemini-directory)))
         (gopher (when gopher-p (kaun--directory kaun-gopher-directory)))
         (gemini-transfer gemini)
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
          (when (and dry-run (or index-p mirror-p))
            (setq stage (make-temp-file "kaun-preview-" t)))
          (when index-p
            (when dry-run
              (setq gemini-transfer (kaun--stage-tree gemini stage "gemini/")))
            (kaun--generate-index gemini-transfer))
          (when mirror-p
            (when dry-run
              (setq gopher (kaun--stage-tree gopher stage "gopher/")))
            ;; Use the original Gemini tree for public URL calculation.
            (kaun--mirror gemini gopher))
          (when gemini-p
            (push (cons 'gemini (kaun--rsync-args 'gemini gemini-transfer dry-run)) jobs))
          (when gopher-p
            (push (cons 'gopher (kaun--rsync-args 'gopher gopher dry-run)) jobs))
          (kaun--run-jobs (nreverse jobs) stage dry-run))
      ((error quit)
       (kaun--finish stage (format "Publication aborted: %s" err))
       (signal (car err) (cdr err))))))

;;;###autoload
(defun kaun-publish (&optional dry-run)
  "Publish Gemini, generating the log index and Gopher mirror if enabled.
With prefix argument DRY-RUN, preview generation and synchronization
without modifying the local or remote publication trees."
  (interactive "P")
  (kaun--publish t kaun-auto-mirror kaun-auto-mirror dry-run kaun-auto-index))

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
(defun kaun-index (&optional dry-run)
  "Generate the local Gemini log index without publishing.
With prefix argument DRY-RUN, preview without modifying any files.
This explicit command works regardless of `kaun-auto-index'."
  (interactive "P")
  (when kaun--busy (user-error "Kaun publishing process already running"))
  (let ((gemini (kaun--directory kaun-gemini-directory)))
    (with-current-buffer (get-buffer-create kaun--output-buffer)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (fundamental-mode)
        (local-set-key (kbd "q") #'quit-window)))
    (display-buffer kaun--output-buffer)
    (kaun--generate-index gemini dry-run)
    (kaun--log "%s" (if dry-run "Preview complete; no local changes."
                       "Local index complete; nothing published."))))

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
      (insert "\n")
      (unless (string-empty-p kaun-salutation)
	(insert kaun-salutation "\n\n")))
    (goto-char (point-max))))

(provide 'kaun)

;;; kaun.el ends here

; LocalWords:  alnum sgophermap sRemaining sFlight
