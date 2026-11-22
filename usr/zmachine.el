;;; zmachine.el --- Z-machine games in Emacs using Frotz -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Paul J. Henry

;; Author: Paul J. Henry
;; Version: 1.0
;; Keywords: games, applications
;; URL:

;;; Commentary:

;; Play Z-machine interactive fiction in Emacs using Frotz.
;;
;; Story files are discovered through configurable directories and
;; identified using the Treaty of Babel interpreter metadata tools.
;; Bibliographic titles are obtained from a local iFiction catalogue
;; and presented through Emacs completion.
;;
;; Missing bibliographic records can be retrieved from the
;; Interactive Fiction Database (IFDB) and merged into the local
;; catalogue using an external Python script.
;;
;; Requirements:
;;   - Frotz, for playing games
;;   - Babel, for identifying story files
;;   - Python 3, for catalogue maintenance
;;   - merge-ifiction.py, for merging iFiction records
;;
;; Commands:
;;   `zmachine'                  Play a Z-machine story.
;;   `zmachine-quit'             Terminate the running game.
;;   `zmachine-update-catalogue' Retrieve missing metadata.
;;
;; The ZCODE_PATH environment variable is set from
;; `zmachine-directories' when this module is loaded.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'xml)

;;; Z-Machine — Frotz

(defvar zmachine-directory
  (expand-file-name "~/Documents/Games/")
  "Base directory for Z-machine games and metadata.")

(defvar zmachine-directories
  (mapcar #'expand-file-name
          '("~/Documents/Games/Infocom"
            "~/Documents/Games/z-code"))
  "Directories containing Z-machine story files.")

(defvar zmachine-catalogue
  (expand-file-name "babel.ifiction" zmachine-directory)
  "Local iFiction bibliographic catalogue.")

(defvar zmachine-save-directory
  (expand-file-name
   "~/Library/Mobile Documents/iCloud~com~flippencorp~frotz/Documents/Saves/")
  "Directory for Quetzal saves shared with Frotz on iPadOS.")

;; Export the story search path to Frotz.
(setenv "ZCODE_PATH"
        (mapconcat #'identity
                   zmachine-directories
                   path-separator))

(defun zmachine-xml-child (node name)
  "Return the first XML child of NODE named NAME."
  (when node
    (cl-find-if
     (lambda (child)
       (and (consp child)
            (string=
             (car (last
                   (split-string
                    (symbol-name (xml-node-name child))
                    "[:}]")))
             name)))
     (xml-node-children node))))

(require 'shr)

(defun zmachine-xml-text (node)
  "Return textual content of XML NODE, decoding numeric entities."
  (when node
    (let ((text
           (string-trim
            (mapconcat #'identity
                       (cl-remove-if-not
                        #'stringp (xml-node-children node))
                       ""))))
      (replace-regexp-in-string
       "&#\\(x[[:xdigit:]]+\\|[0-9]+\\);"
       (lambda (entity)
         (let ((code
                (if (string-prefix-p "&#x" entity)
                    (string-to-number
                     (substring entity 3 -1) 16)
                  (string-to-number
                   (substring entity 2 -1)))))
           (if (<= 0 code #x10FFFF)
               (char-to-string code)
             entity)))
       text t t))))

(defun zmachine-titles ()
  "Return a hash table mapping story IFIDs to titles."
  (require 'cl-lib)
  (require 'xml)
  (require 'subr-x)
  (let ((table (make-hash-table :test #'equal)))
    (when (file-readable-p zmachine-catalogue)
      (dolist (root (xml-parse-file zmachine-catalogue))
        (dolist (story (xml-node-children root))
          (when (and (consp story)
                     (string=
                      (car (last
                            (split-string
                             (symbol-name (xml-node-name story))
                             "[:}]")))
                      "story"))
            (let* ((ident
                    (zmachine-xml-child
                     story "identification"))
                   (biblio
                    (zmachine-xml-child
                     story "bibliographic"))
                   (title
                    (zmachine-xml-text
                     (zmachine-xml-child
                      biblio "title"))))
              (when (and title (not (string-empty-p title)))
                (dolist (child (xml-node-children ident))
                  (when (and (consp child)
                             (string=
                              (car (last
                                    (split-string
                                     (symbol-name
                                      (xml-node-name child))
                                     "[:}]")))
                              "ifid"))
                    (let ((ifid (zmachine-xml-text child)))
                      (when ifid
                        (puthash ifid title table)))))))))))
    table))

(defun zmachine-ifid (file)
  "Return the IFID of story FILE using Babel."
  (when (executable-find "babel")
    (with-temp-buffer
      (when (zerop
             (process-file "babel" nil t nil
                           "-ifid" (expand-file-name file)))
        (goto-char (point-min))
        (when (re-search-forward
               "^IFID: +\\([^[:space:]]+\\)" nil t)
          (match-string-no-properties 1))))))

(defun zmachine--sort-title (title)
  "Return TITLE normalized for bibliographic sorting."
  (downcase
   (replace-regexp-in-string
    "\\`\\(a\\|an\\|the\\) +"
    ""
    title t t)))

(defun zmachine-read-story ()
  "Select a Z-machine story using its bibliographic title."
  (let ((titles (zmachine-titles))
        (candidates nil)
        (case-fold-search t)
        (regexp "\\.\\(z[1-8]\\|zblorb\\|blorb\\|dat\\)\\'"))
    (dolist (dir zmachine-directories)
      (when (file-directory-p dir)
        (dolist (file (directory-files-recursively dir regexp))
          (let* ((ifid (zmachine-ifid file))
                 (title (and ifid (gethash ifid titles)))
                 (relative (file-relative-name file dir))
                 (label (concat (format "%s  [%s/%s]"
					(or title (file-name-base file))
					(file-name-nondirectory
					 (directory-file-name dir))
					relative)
				(if (and ifid (not title))
				    (format " IFID: %s" ifid)
				  ""))))
            (push (cons label file) candidates)))))
    (unless candidates
      (user-error "No Z-machine stories found"))
    (cdr
     (assoc
      (completing-read
       "Z-machine story: "
       (lambda (string pred action)
	 (if (eq action 'metadata)
             '(metadata
               (display-sort-function . identity)
               (cycle-sort-function . identity))
	   (complete-with-action
            action
            (sort candidates
		  (lambda (a b)
                    (string-lessp
                     (zmachine--sort-title (car a))
                     (zmachine--sort-title (car b)))))
            string pred)))
       nil t)
      candidates))))

(defun zmachine--save-directory (file)
  "Return the iCloud save directory for story FILE.
Create the directory if necessary."
  (let ((dir (expand-file-name
              (concat (file-name-nondirectory file) ".d/")
              zmachine-save-directory)))
    (make-directory dir t)
    dir))

(defun zmachine-quit ()
  "Terminate the running Z-machine interpreter."
  (interactive)
  (when-let* ((process (get-buffer-process (current-buffer))))
    (delete-process process)))

(defun zmachine (file)
  "Play a Z-machine story FILE using Frotz in Emacs."
  (interactive (list (zmachine-read-story)))
  (require 'term)
  (let* ((file (expand-file-name file))
         (default-directory (zmachine--save-directory file))
         (buffer
          (make-term "Z-Machine" "frotz" nil file))
         (process (get-buffer-process buffer)))
    (with-current-buffer buffer
      (term-char-mode)
      (local-set-key (kbd "C-c C-q") #'zmachine-quit))
    (set-process-sentinel
     process
     (lambda (proc _event)
       (when (memq (process-status proc) '(exit signal))
         (when-let* ((buf (process-buffer proc)))
           (when (buffer-live-p buf)
             (dolist (window (get-buffer-window-list buf nil t))
               (quit-window t window))
             (when (buffer-live-p buf)
               (kill-buffer buf)))))))
    (switch-to-buffer buffer)))

;;; Z-Machine catalogue maintenance

(defun zmachine-fetch-metadata (ifid destination)
  "Download IFDB iFiction metadata for IFID into DESTINATION.
Return non-nil only if the response contains a matching record."
  (require 'url)
  (let* ((url-user-agent "Emacs-ZMachine/1.0")
         (url (concat
               "https://ifdb.org/viewgame?ifiction&ifid="
               (url-hexify-string ifid)))
         (buffer (url-retrieve-synchronously url t t 20)))
    (when buffer
      (unwind-protect
          (with-current-buffer buffer
            (goto-char (point-min))
            (when (looking-at "HTTP/[0-9.]+ 200\\b")
              (when (re-search-forward "\r?\n\r?\n" nil t)
                (let ((coding-system-for-write 'utf-8))
                  (write-region (point) (point-max)
                                destination nil 'silent))
                ;; Reuse our catalogue parser to validate the
                ;; retrieved XML and confirm the requested IFID.
                (condition-case nil
                    (let ((zmachine-catalogue destination))
                      (gethash ifid (zmachine-titles)))
                  (error nil)))))
        (kill-buffer buffer)))))

(defun zmachine-update-catalogue ()
  "Find uncatalogued Z-machine games and retrieve their IFDB metadata."
  (interactive)
  (unless (executable-find "babel")
    (user-error "Babel is not available"))
  (unless (executable-find "python3")
    (user-error "Python 3 is not available"))
  (let* ((script
          (expand-file-name "merge-ifiction.py"
                            zmachine-directory))
         (titles (zmachine-titles))
         (seen (make-hash-table :test #'equal))
         (tempdir (make-temp-file "zmachine-metadata-" t))
         (downloads nil)
         (missing nil)
         (found 0)
         (report (get-buffer-create "*Z-Machine Catalogue*"))
         (case-fold-search t)
         (regexp "\\.\\(z[1-8]\\|zblorb\\|blorb\\|dat\\)\\'"))
    (unless (file-readable-p script)
      (delete-directory tempdir t)
      (user-error "Cannot find %s" script))
    (with-current-buffer report
      (erase-buffer)
      (insert "Z-Machine Catalogue Update\n\n"))
    (unwind-protect
        (progn
          (dolist (dir zmachine-directories)
            (when (file-directory-p dir)
              (dolist (file (directory-files-recursively
                             dir regexp))
                (cl-incf found)
                (let ((ifid (zmachine-ifid file)))
                  (when (and ifid
                             (not (gethash ifid titles))
                             (not (gethash ifid seen)))
                    (puthash ifid t seen)
                    (message "Checking IFDB: %s" ifid)
                    (let ((destination
                           (expand-file-name
                            (format "%d.ifiction"
                                    (hash-table-count seen))
                            tempdir)))
                      (if (zmachine-fetch-metadata
                           ifid destination)
                          (progn
                            (push destination downloads)
                            (with-current-buffer report
                              (insert (format
                                       "Found: %s\n" ifid))))
                        (push ifid missing)
                        (with-current-buffer report
                          (insert (format
                                   "Not found: %s\n" ifid))))))))))

          (when downloads
            (with-current-buffer report
              (insert "\nMerging catalogue...\n"))
            (let ((status
                   (apply #'process-file
                          "python3" nil report nil
                          script (reverse downloads))))
              (unless (and (integerp status) (zerop status))
                (error "Catalogue merge failed; see %s"
                       (buffer-name report)))))

          (with-current-buffer report
            (goto-char (point-max))
            (insert
             (format
              "Story files scanned: %d\nRecords downloaded: %d\nUnresolved IFIDs: %d\n"
              found (length downloads) (length missing))))
          (with-current-buffer report
	    (special-mode))
	  (display-buffer report)
	  (message "Z-Machine catalogue scan complete"))
      (delete-directory tempdir t))))

(provide 'zmachine)

;;; zmachine.el ends here

; LocalWords:  zmachine py xdigit ZMachine nMerging nStory nRecords
; LocalWords:  nUnresolved
