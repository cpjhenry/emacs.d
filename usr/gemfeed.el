;;; gemfeed.el --- Gemini / Gopher subscription reader -*- lexical-binding: t; -*-

;; Version: 0.9
;; Package-Requires: ((emacs "29.1") (elpher "3.7.0"))

;;; Commentary:

;; Gemfeed is a lightweight subscription manager for Gemini and
;; Gopher publications, conceived as a newspaper for the Small
;; Internet rather than a conventional feed reader.
;;
;; Each scan publishes a new edition of newly discovered articles.
;; The current edition remains available until the next successful
;; scan. Previous editions can be recovered by undoing the last scan,
;; or a complete edition can be assembled from available articles.
;;
;; Subscribing to a publication initializes that subscription and
;; augments the current edition without rescanning other publications.
;; Articles may be filtered by date, publication or title, without
;; altering the underlying edition.
;;
;; Gemfeed uses Elpher to display articles. Subscription aliases,
;; discovery history and the current edition persist across Emacs
;; sessions.
;;
;; By design:
;;
;; - Opening Gemfeed does not initiate a scan.
;; - Reading an article does not change its state.
;; - There are no unread counts or reading obligations.
;; - There is no background polling or automatic scanning.
;; - The reader determines when a new edition is published.
;;
;; The availability of information does not constitute an
;; obligation to acquire it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tabulated-list)
(require 'url-parse)
(require 'url-expand)
(require 'url-util)
(require 'elpher)
(require 'easymenu)

(require 'network-stream)
(require 'gnutls)

(defgroup gemfeed nil
  "Gemini / Gopher feed subscriptions."
  :group 'applications)

(defcustom gemfeed-directory
  (expand-file-name "var/gemfeed/" user-emacs-directory)
  "Directory containing Gemfeed persistent data."
  :type 'directory)

(defvar gemfeed-subscriptions nil)
(defvar gemfeed-seen nil)
(defvar gemfeed-results nil)
(defvar gemfeed-last-scan nil)
(defvar gemfeed-previous-scan nil "Snapshot of the state preceding the most recent scan.")
(defvar gemfeed--loaded nil)

(defcustom gemfeed-feed-column-width 24
  "Width of the feed name column in Gemfeed."
  :type 'integer
  :group 'gemfeed)

(defvar-local gemfeed-filter nil
  "Regular expression used to filter the displayed edition.")

;;; Persistence

(defun gemfeed--state-file ()
  "Return the Gemfeed state filename."
  (expand-file-name "state.el" gemfeed-directory))

(defun gemfeed--load ()
  "Load persistent state once per session."
  (unless gemfeed--loaded
    (when (file-readable-p (gemfeed--state-file))
      (with-temp-buffer
        (insert-file-contents (gemfeed--state-file))
        (let ((state (read (current-buffer))))
          (setq gemfeed-subscriptions (plist-get state :subscriptions)
                gemfeed-seen (plist-get state :seen)
                gemfeed-results (plist-get state :results)
                gemfeed-last-scan (plist-get state :last-scan)
		gemfeed-previous-scan (plist-get state :previous-scan)
		gemfeed-aliases (plist-get state :aliases)))))
    (setq gemfeed--loaded t)))

(defun gemfeed--save ()
  "Save Gemfeed state."
  (make-directory gemfeed-directory t)
  (let ((file (gemfeed--state-file))
        (temp (make-temp-file
               (expand-file-name ".state-" gemfeed-directory))))
    (unwind-protect
        (progn
          (with-temp-file temp
            (let ((print-length nil)
                  (print-level nil))
              (prin1 (list :subscriptions gemfeed-subscriptions
                        :seen gemfeed-seen
                        :results gemfeed-results
                        :last-scan gemfeed-last-scan
			:previous-scan gemfeed-previous-scan
			:aliases gemfeed-aliases)
                  (current-buffer))))
          (rename-file temp file t))
      (when (file-exists-p temp)
        (delete-file temp)))))

(defvar gemfeed-aliases nil
  "Association list of subscription URLs and preferred names.")

;;; Subscriptions

(defun gemfeed--initialize-subscription (url)
  "Retrieve and initialize the subscription at URL."
  (let* ((started (float-time))
         (entries (gemfeed--retrieve url))
         (new (gemfeed--discover url entries t t)))
    (setq gemfeed-results
          (append gemfeed-results new))
    (gemfeed--report-scan
     url entries new (- (float-time) started))
    (length new)))

(defun gemfeed-subscribe (url)
  "Subscribe to a Gemini or Gopher feed at URL.
Initialize the subscription and refresh any existing Gemfeed buffer."
  (interactive "sFeed URL: ")
  (gemfeed--load)
  (setq url (string-trim url))

  (unless (or (string-prefix-p "gemini://" url)
              (and (string-prefix-p "gopher://" url)
                   (equal (elpher-address-type
                           (elpher-address-from-url url))
                          '(gopher ?1))))
    (user-error "Not a Gemini or Gopher feed URL"))

  (if (member url gemfeed-subscriptions)
      (message "Already subscribed to %s" url)

    (push url gemfeed-subscriptions)

    (condition-case err
        (gemfeed--initialize-subscription url)
      (error
       (message "Gemfeed: Initialization failed for %s: %s"
                url (error-message-string err))))

    (gemfeed--save)

    (when-let ((buffer (get-buffer "*Gemfeed*")))
      (with-current-buffer buffer
        (gemfeed--refresh)))))

(defun gemfeed-subscribe-current ()
  "Subscribe to the current Elpher page."
  (interactive)
  (unless (derived-mode-p 'elpher-mode)
    (user-error "Not in an Elpher buffer"))
  (gemfeed-subscribe
   (elpher-address-to-url
    (elpher-page-address elpher-current-page))))

(defun gemfeed-subscribe-link ()
  "Subscribe to the feed at point in Elpher."
  (interactive)
  (unless (derived-mode-p 'elpher-mode)
    (user-error "Not in an Elpher buffer"))
  (let* ((button (button-at (point)))
         (page (and button
                    (button-get button 'elpher-page))))
    (unless page
      (user-error "No Elpher link at point"))
    (gemfeed-subscribe
     (elpher-address-to-url
      (elpher-page-address page)))))

(defun gemfeed--select-subscription (prompt)
  "Select a subscription using PROMPT, displaying aliases where available."
  (gemfeed--load)
  (let* ((choices
          (mapcar
           (lambda (url)
             (let ((alias (cdr (assoc url gemfeed-aliases))))
               (cons (if alias
                         (format "%s — %s" alias url)
                       url)
                     url)))
           gemfeed-subscriptions))
         (choice (completing-read prompt choices nil t)))
    (cdr (assoc choice choices))))

(defun gemfeed-unsubscribe (url)
  "Remove subscription to URL."
  (interactive
   (list (gemfeed--select-subscription "Unsubscribe: ")))
  (gemfeed--load)
  (setq gemfeed-subscriptions
        (delete url gemfeed-subscriptions)
        gemfeed-seen
        (assoc-delete-all url gemfeed-seen)
	gemfeed-aliases
	(assoc-delete-all url gemfeed-aliases))
  (gemfeed--save)
  (when-let ((buffer (get-buffer "*Gemfeed*")))
    (with-current-buffer buffer
      (gemfeed--refresh)))
  (message "Unsubscribed from %s" url))

(defun gemfeed-list-subscriptions ()
  "Display current subscriptions with their preferred names."
  (interactive)
  (gemfeed--load)
  (with-current-buffer
      (get-buffer-create "*Gemfeed Subscriptions*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (dolist (url (sort (copy-sequence gemfeed-subscriptions)
                         #'string-lessp))
        (let ((alias (cdr (assoc url gemfeed-aliases))))
          (when alias
            (insert alias "\n  "))
          (insert url "\n\n"))))
    (special-mode)
    (goto-char (point-min))
    (pop-to-buffer (current-buffer))))

(defun gemfeed-rename-subscription (url name)
  "Assign NAME to subscription URL.
An empty NAME removes the alias."
  (interactive
   (let ((url (gemfeed--select-subscription
               "Rename subscription: ")))
     (list url
           (read-string
            "Feed name (empty to reset): "
            (cdr (assoc url gemfeed-aliases))))))
  (gemfeed--load)
  (unless (member url gemfeed-subscriptions)
    (user-error "Unknown subscription"))
  (setq name (string-trim name))
  (if (string-empty-p name)
      (setq gemfeed-aliases
            (assoc-delete-all url gemfeed-aliases))
    (setf (alist-get url gemfeed-aliases nil nil #'equal)
          name))
  (gemfeed--save)
  (when-let ((buffer (get-buffer "*Gemfeed*")))
    (with-current-buffer buffer
      (gemfeed--refresh t)))
  (message
   (if (string-empty-p name)
       "Gemfeed: alias removed"
     "Gemfeed: subscription renamed to %s")
   name))

(defun gemfeed--display-feed (entry)
  "Return the preferred feed name for ENTRY."
  (or (cdr (assoc (plist-get entry :subscription)
                  gemfeed-aliases))
      (plist-get entry :feed)))

;;; Gemtext parsing

(defun gemfeed--resolve-url (link base-url)
  "Resolve LINK relative to BASE-URL using Elpher."
  (let ((elpher-current-page
         (elpher-page-from-url base-url)))
    (elpher-address-to-url
     (elpher-address-from-gemini-url link))))

(defun gemfeed--parse-label (label)
  "Extract a normalized publication date and title from LABEL.
Return a plist containing :date and :title, or nil if undated."
  (let ((label (string-trim label))
        date title)
    (cond
     ;; YYYY-MM-DD Title
     ((string-match
       "\\`\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)[ \t]+\\(.*\\)\\'"
       label)
      (setq date (match-string 1 label)
            title (match-string 2 label)))

     ;; [YYYY-MM-DD] Title
     ((string-match
       "\\`\\[\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)\\][ \t]+\\(.*\\)\\'"
       label)
      (setq date (match-string 1 label)
            title (match-string 2 label)))

     ;; YYMMDD-HH - Title
     ((string-match
       (concat "\\`\\([0-9]\\{2\\}\\)"
               "\\([0-9]\\{2\\}\\)"
               "\\([0-9]\\{2\\}\\)"
               "-[0-9]\\{2\\}[ \t]+\\(.*\\)\\'")
       label)
      (setq date (format "20%s-%s-%s"
                         (match-string 1 label)
                         (match-string 2 label)
                         (match-string 3 label))
            title (match-string 4 label)))

     ;; Trailing YYYYMMDD (e.g. cl-yag generated phlogs).
     ((string-match
       "\\`\\(.+?\\)[ \t]*\\([12][0-9]\\{3\\}\\)\\([01][0-9]\\)\\([0-3][0-9]\\)\\'"
       label)
      (setq date (format "%s-%s-%s"
			 (match-string 2 label)
			 (match-string 3 label)
			 (match-string 4 label))
	    title (string-trim (match-string 1 label))))

     ;; Leading YY/MM/DD.
     ((string-match
       "\\`\\([0-9]\\{2\\}\\)/\\([0-9]\\{2\\}\\)/\\([0-9]\\{2\\}\\)[ \t]+\\(.+\\)\\'"
       label)
      (setq date (format "20%s-%s-%s"
			 (match-string 1 label)
			 (match-string 2 label)
			 (match-string 3 label))
	    title (match-string 4 label)))

     ;; Leading YYYYMMDD-HHMM-title.
     ((string-match
       "\\`\\([0-9]\\{4\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)-[0-9]\\{4\\}-\\(.+\\)\\'"
       label)
      (setq date (format "%s-%s-%s"
			 (match-string 1 label)
			 (match-string 2 label)
			 (match-string 3 label))
	    title (replace-regexp-in-string
		   "-" " " (match-string 4 label)))))

    (when date
      (list :date date
            :title
            (string-trim
             (replace-regexp-in-string
              "^[ \t:|>–—-]+" "" title))))))

(defun gemfeed--parse (body base-url)
  "Extract dated links from Gemtext BODY relative to BASE-URL."
  (let ((feed base-url)
        (heading-seen nil)
        (preformatted nil)
        (entries nil))
    (dolist (line (split-string body "\n"))
      (setq line (string-remove-suffix "\r" line))
      (cond
       ((string-prefix-p "```" line)
        (setq preformatted (not preformatted)))
       (preformatted nil)
       ((and (not heading-seen)
             (string-match "^#[ \t]+\\(.+\\)$" line))
        (setq feed (string-trim (match-string 1 line))
              heading-seen t))
       ((string-match
         "^=>[ \t]*\\([^ \t]+\\)[ \t]+\\(.+\\)$"
         line)
        (let* ((link (match-string 1 line))
               (label (match-string 2 line))
               (article (gemfeed--parse-label label)))
          (when article
            (push (list :url (gemfeed--resolve-url link base-url)
                        :date (plist-get article :date)
                        :title (plist-get article :title)
                        :feed feed)
                  entries))))))
    (mapcar (lambda (entry)
              (plist-put entry :feed feed))
            (nreverse entries))))

(defun gemfeed--parse-gopher (body base-url)
  "Extract dated articles from Gopher directory BODY.
Use BASE-URL as the default feed name."
  (let (entries)
    (dolist (line (split-string body "\n" t))
      (setq line (string-remove-suffix "\r" line))
      (when (memq (aref line 0) '(?0 ?1))
        (let ((fields (split-string line "\t")))
          (when (>= (length fields) 4)
            (let* ((type (aref line 0))
                   (label (substring (nth 0 fields) 1))
                   (selector (nth 1 fields))
                   (host (nth 2 fields))
                   (port (nth 3 fields))
                   (article (gemfeed--parse-label label)))
              (when article
                (push
                 (list :url
                       (format "gopher://%s:%s/%c%s"
                               host port type
                               (url-hexify-string
				selector
				(cons ?/ url-unreserved-chars)))
                       :date (plist-get article :date)
                       :title (plist-get article :title)
                       :feed base-url)
                 entries)))))))
    (nreverse entries)))

;;; Discovery

(defun gemfeed--discover (url entries &optional include-old reset)
  "Identify newly discovered ENTRIES from URL.
On first scan, establish a baseline unless INCLUDE-OLD is non-nil."
  (let* ((previous (assoc url gemfeed-seen))
         (known (cdr previous))
         (current (mapcar (lambda (entry)
                            (plist-get entry :url))
                          entries))
         (new (cond
	       (reset entries)
	       ((or previous include-old)
		(cl-remove-if
		 (lambda (entry)
		   (member (plist-get entry :url) known))
		 entries)))))
    (setf (alist-get url gemfeed-seen nil nil #'equal)
          (delete-dups (append current known)))
    new))

;;; Retrieval

(defcustom gemfeed-timeout 15
  "Maximum time in seconds allowed for a feed retrieval."
  :type 'integer
  :group 'gemfeed)

(defcustom gemfeed-fetch-function #'gemfeed--fetch
  "Function retrieving raw Gemtext from a Gemini URL.
The function must return a string or signal an error."
  :type 'function
  :group 'gemfeed)

(defun gemfeed--fetch (url)
  "Retrieve raw Gemtext from URL without affecting Elpher."
  (unless (gnutls-available-p)
    (error "GnuTLS is unavailable"))
  (unless (string-prefix-p "gemini://" url)
    (error "Not a Gemini URL: %s" url))
  (when (string-match-p "[\r\n]" url)
    (error "Invalid Gemini URL"))
  (let* ((address (elpher-address-from-url url))
         (host (elpher-address-host address))
         (port (elpher-address-port address))
         (service (if (> port 0) port 1965))
         (request (encode-coding-string
                   (concat url "\r\n") 'utf-8))
         (process nil))
    (when (> (string-bytes request) 1024)
      (error "Gemini request exceeds 1024 bytes"))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (unwind-protect
          (with-timeout
              (gemfeed-timeout
               (error "Gemini retrieval timed out: %s" url))
            (setq process
                  (open-network-stream
                   "gemfeed" (current-buffer)
                   host service
                   :type 'tls
                   :coding 'binary
                   :client-certificate nil))
            (set-process-query-on-exit-flag process nil)
            (set-process-sentinel process #'ignore)
            (set-process-coding-system process 'binary 'binary)
            (process-send-string process request)
            (while (process-live-p process)
              (accept-process-output process 0.1))
            (unless (eq (process-status process) 'closed)
              (error "Gemini connection failed: %s" url))
            (goto-char (point-min))
            (unless (looking-at
                     "\\([0-9][0-9]\\) \\([^\r\n]*\\)\r\n")
              (error "Invalid Gemini response"))
            (let ((status (match-string 1))
                  (meta (match-string 2))
                  (body-start (match-end 0))
                  (case-fold-search t))
              (unless (string-prefix-p "2" status)
                (error "Gemini status %s: %s" status meta))
              (unless (or (string-empty-p meta)
                          (string-match-p
                           "\\`text/gemini\\(?:;\\|\\'\\)"
                           meta))
                (error "Not a Gemtext document: %s" meta))
              (decode-coding-string
               (buffer-substring-no-properties
                body-start (point-max))
               'utf-8)))
        (when (processp process)
          (delete-process process))))))

(defun gemfeed--fetch-gopher (url)
  "Retrieve a raw Gopher directory from URL."
  (let* ((address (elpher-address-from-url url))
	 (host (elpher-address-host address))
	 (port (elpher-address-port address))
	 (filename (elpher-address-filename address))
	 (selector (substring filename 2))
	 (process nil))
    (when (zerop port)
      (setq port 70))
    (unless (equal (elpher-address-type address)
                   '(gopher ?1))
      (error "Not a Gopher directory: %s" url))
    (when (string-match-p "[\r\n\t]" selector)
      (error "Invalid Gopher selector"))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (unwind-protect
          (with-timeout
              (gemfeed-timeout
               (error "Gopher retrieval timed out: %s" url))
            (setq process
                  (open-network-stream
                   "gemfeed-gopher" (current-buffer)
                   host port
                   :type 'plain
                   :coding 'binary))
            (set-process-query-on-exit-flag process nil)
            (set-process-sentinel process #'ignore)
            (process-send-string
             process
             (encode-coding-string
              (concat selector "\r\n") 'utf-8))
            (while (process-live-p process)
              (accept-process-output process 0.1))
            (unless (eq (process-status process) 'closed)
              (error "Gopher connection failed: %s" url))
            (decode-coding-string (buffer-string) 'utf-8))
        (when (processp process)
          (delete-process process))))))

(defun gemfeed--retrieve (url)
  "Retrieve and parse a subscribed feed at URL."
  (let ((entries
         (cond
          ((string-prefix-p "gemini://" url)
           (gemfeed--parse
            (funcall gemfeed-fetch-function url) url))
          ((string-prefix-p "gopher://" url)
           (gemfeed--parse-gopher
            (gemfeed--fetch-gopher url) url))
          (t
           (error "Unsupported feed protocol: %s" url)))))
    (mapcar
     (lambda (entry)
       (plist-put entry :subscription url))
     entries)))

;;; Scanning

(defun gemfeed--report-scan (url entries new elapsed)
  "Report scan results for URL, including ELAPSED seconds."
  (let ((name (or (cdr (assoc url gemfeed-aliases))
                  (plist-get (car entries) :feed)
                  url)))
    (if entries
        (message "Gemfeed: %s — %d entries, %d new (%.2fs)"
                 name (length entries) (length new) elapsed)
      (message "Gemfeed: %s — no recognizable dated entries (%.2fs)"
               name elapsed))))

(defun gemfeed-scan (&optional include-old reset)
  "Scan subscriptions and display newly discovered articles.

With prefix argument INCLUDE-OLD, include historical articles
from subscriptions that have not previously been scanned.

When RESET is non-nil, include all currently available articles."
  (interactive "P")
  (gemfeed--load)
  (unless gemfeed-subscriptions
    (user-error "No subscriptions"))
  (let ((results nil)
	(failures nil)
	(successes 0)
	(snapshot
	 (list :seen (copy-tree gemfeed-seen)
               :results (copy-tree gemfeed-results)
               :last-scan gemfeed-last-scan))
	(scan-started (float-time)))
    (dolist (url gemfeed-subscriptions)
      (message "Scanning %s..." url)
      (condition-case err
          (let* ((started (float-time))
		 (entries (gemfeed--retrieve url))
		 (new (gemfeed--discover
		       url entries include-old reset))
		 (elapsed (- (float-time) started)))
	    (gemfeed--report-scan url entries new elapsed)
	    (setq results (nconc results new))
	    (cl-incf successes))
        (error
         (push (cons url (error-message-string err))
               failures))))
    (when (> successes 0)
      (setq gemfeed-previous-scan snapshot
            gemfeed-results results
            gemfeed-last-scan
            (format-time-string "%Y-%m-%d %H:%M"))
      (gemfeed--save))
    (gemfeed)
    (dolist (failure failures)
      (message "Gemfeed: %s: %s"
               (car failure)
               (cdr failure)))
    (message "Gemfeed: %d new, %d failed (%.2fs total)"
             (length results)
             (length failures)
             (- (float-time) scan-started))))

(defun gemfeed-reset ()
  "Scan all subscriptions and include all available articles.
The previous edition can be restored with `gemfeed-undo-scan'."
  (interactive)
  (gemfeed-scan t t))

(defun gemfeed-undo-scan ()
  "Restore the edition and discovery state preceding the last scan."
  (interactive)
  (gemfeed--load)
  (unless gemfeed-previous-scan
    (user-error "No previous scan to restore"))
  (setq gemfeed-seen
        (plist-get gemfeed-previous-scan :seen)
        gemfeed-results
        (plist-get gemfeed-previous-scan :results)
        gemfeed-last-scan
        (plist-get gemfeed-previous-scan :last-scan)
        gemfeed-previous-scan nil)
  (gemfeed--save)
  (gemfeed)
  (message "Gemfeed: previous edition restored (%d articles)"
           (length gemfeed-results)))

;;; Statistics

(defun gemfeed-stats ()
  "Display statistics for the current Gemfeed edition."
  (interactive)
  (gemfeed--load)
  (let ((counts (make-hash-table :test 'equal))
        (total (length gemfeed-results))
        stats)
    (dolist (entry gemfeed-results)
      (cl-incf
       (gethash (plist-get entry :subscription) counts 0)))
    (dolist (url gemfeed-subscriptions)
      (let ((name
             (or (cdr (assoc url gemfeed-aliases))
                 (plist-get
                  (cl-find url gemfeed-results
                           :key (lambda (entry)
                                  (plist-get entry :subscription))
                           :test #'equal)
                  :feed)
                 url)))
        (push (cons name (gethash url counts 0)) stats)))
    (setq stats
          (sort stats
                (lambda (a b) (> (cdr a) (cdr b)))))
    (with-current-buffer
        (get-buffer-create "*Gemfeed Statistics*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Gemfeed — Edition Statistics\n\n")
        (insert (format "Subscriptions:       %d\n"
                        (length gemfeed-subscriptions)))
        (insert (format "Contributing feeds:  %d\n"
                        (cl-count-if
                         (lambda (entry) (> (cdr entry) 0))
                         stats)))
        (insert (format "Gemini feeds:        %d\n"
                        (cl-count-if
                         (lambda (url)
                           (string-prefix-p "gemini://" url))
                         gemfeed-subscriptions)))
        (insert (format "Gopher feeds:        %d\n"
                        (cl-count-if
                         (lambda (url)
                           (string-prefix-p "gopher://" url))
                         gemfeed-subscriptions)))
        (insert (format "Articles:            %d\n" total))
        (insert (format "Last scan:           %s\n\n"
                        (or gemfeed-last-scan "Not scanned")))
        (insert (format "%-32s %8s %8s\n"
                        "Feed" "Articles" "Share"))
        (insert (make-string 50 ?-) "\n")
        (dolist (entry stats)
          (insert
           (format "%-32s %8d %7.1f%%\n"
                   (car entry)
                   (cdr entry)
                   (if (> total 0)
                       (* 100.0 (/ (float (cdr entry)) total))
                     0.0)))))
      (special-mode)
      (goto-char (point-min))
      (pop-to-buffer (current-buffer)))))

;;; Filter

(defun gemfeed--matches-filter-p (entry)
  "Return non-nil if ENTRY matches the current filter."
  (or (null gemfeed-filter)
      (let ((case-fold-search t))
        (string-match-p
         gemfeed-filter
         (concat (plist-get entry :date) " "
                 (gemfeed--display-feed entry) " "
                 (plist-get entry :title))))))

(defun gemfeed-filter (regexp)
  "Filter the current edition by REGEXP.
An empty expression clears the filter."
  (interactive
   (list (read-string "Gemfeed filter: " gemfeed-filter)))
  (unless (string-empty-p regexp)
    (string-match-p regexp ""))
  (setq gemfeed-filter
        (unless (string-empty-p regexp) regexp))
  (gemfeed))

(defun gemfeed-clear-filter ()
  "Clear the active Gemfeed filter."
  (interactive)
  (gemfeed-filter ""))

;;; Presentation

(defvar gemfeed-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "/") #'gemfeed-filter)
    (define-key map (kbd "RET") #'gemfeed-open)
    (define-key map (kbd "R") #'gemfeed-reset)
    (define-key map (kbd "S") #'gemfeed-stats)
    (define-key map (kbd "g") #'gemfeed-scan)
    (define-key map (kbd "s") #'gemfeed-list-subscriptions)
    (define-key map (kbd "a") #'gemfeed-subscribe)
    (define-key map (kbd "r") #'gemfeed-rename-subscription)
    (define-key map (kbd "u") #'gemfeed-undo-scan)
    (define-key map (kbd "q") #'quit-window)
    map))

(easy-menu-define gemfeed-menu gemfeed-mode-map
  "Menu for Gemfeed."
  '("Gemfeed"
    ["Open Article" gemfeed-open t]
    ["Filter Edition" gemfeed-filter t]
    ["Clear Filter" gemfeed-clear-filter
     :enable gemfeed-filter]
    "---"
    ["Scan Subscriptions" gemfeed-scan t]
    ["Reset Edition" gemfeed-reset t]
    ["Undo Last Scan" gemfeed-undo-scan
     :enable gemfeed-previous-scan]
    "---"
    ["Subscribe" gemfeed-subscribe t]
    ["Unsubscribe" gemfeed-unsubscribe
     :enable gemfeed-subscriptions]
    ["Rename Subscription" gemfeed-rename-subscription
     :enable gemfeed-subscriptions]
    ["List Subscriptions" gemfeed-list-subscriptions t]
    "---"
    ["Statistics" gemfeed-stats t]
    "---"
    ["Customize Gemfeed"
     (customize-group 'gemfeed) t]
    ["Quit" quit-window t]))

(define-derived-mode gemfeed-mode tabulated-list-mode "Gemfeed"
  "Major mode for Gemini / Gopher subscription updates."
  (setq tabulated-list-format
	(vector
	 '("Date" 12 t)
	 (list "Feed" gemfeed-feed-column-width t)
	 '("Title" 0 t)))
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key '("Date" . t))
  (tabulated-list-init-header))

(defun gemfeed-open ()
  "Open the article at point in Elpher, preserving its title."
  (interactive)
  (let ((entry (tabulated-list-get-id)))
    (unless entry
      (user-error "No article at point"))
    (let ((page
           (elpher-make-page
            (plist-get entry :title)
            (elpher-address-from-url
             (plist-get entry :url)))))
      (unless (get-buffer-window elpher-buffer-name t)
        (switch-to-buffer elpher-buffer-name))
      (elpher-with-clean-buffer
       (elpher-visit-page page)))))

(defun gemfeed--refresh (&optional full)
  "Refresh the Gemfeed display.
With FULL non-nil, redraw all entries."
  (unless (derived-mode-p 'gemfeed-mode)
    (user-error "Not a Gemfeed buffer"))
  (setq tabulated-list-entries
        (mapcar
         (lambda (entry)
           (list entry
                 (vector
                  (plist-get entry :date)
                  (gemfeed--display-feed entry)
                  (plist-get entry :title))))
         (cl-remove-if-not #'gemfeed--matches-filter-p
                           gemfeed-results)))

  (setq mode-line-process
        (format " [%d feeds; %s articles%s; %s]"
                (length gemfeed-subscriptions)
                (if gemfeed-filter
                    (format "%d/%d"
                            (length tabulated-list-entries)
                            (length gemfeed-results))
                  (number-to-string (length gemfeed-results)))
                (if gemfeed-filter
                    (format "; /%s/" gemfeed-filter)
                  "")
                (or gemfeed-last-scan "Never scanned")))

  (tabulated-list-print t (not full)))

;;;###autoload
(defun gemfeed ()
  "Display the current Gemfeed edition."
  (interactive)
  (gemfeed--load)
  (let ((buffer (get-buffer-create "*Gemfeed*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'gemfeed-mode)
        (gemfeed-mode))
      (gemfeed--refresh))
    (pop-to-buffer buffer)))

(provide 'gemfeed)

;;; gemfeed.el ends here

; LocalWords:  sFeed yag phlogs GnuTLS
