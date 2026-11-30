;;; zmachine.el --- Z-machine games in Emacs using Frotz -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Paul J. Henry

;; Author: Paul J. Henry
;; Version: 1.0
;; Keywords: games, applications
;; URL:

;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published
;; by the Free Software Foundation, either version 3 of the License,
;; or (at your option) any later version.
;;
;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Z-machine interactive fiction library for Emacs, using Frotz.
;;
;; Story files are discovered in configurable directories and
;; identified using Babel's implementation of the Treaty of Babel.
;; Bibliographic metadata is read from a local iFiction catalogue
;; and presented through Emacs completion or an interactive,
;; sortable game catalogue.
;;
;; Both interfaces use a shared game inventory containing titles,
;; authors, publication dates, series information, descriptions,
;; IFIDs, and actual Z-machine versions.
;;
;; Game selection uses bibliographic title sorting, ignoring
;; leading articles. The game catalogue groups works by directory,
;; placing series before standalone titles and ordering series
;; entries by their recorded sequence numbers. Blank rows separate
;; directories and series from standalone works.
;;
;; Series-aware sorting is enabled by default and may be disabled
;; through `zmachine-sort-series', reverting to bibliographic title
;; sorting within each directory.
;;
;; Missing bibliographic records can be retrieved from the
;; Interactive Fiction Database (IFDB) and merged into the local
;; catalogue using an external Python script.
;;
;; Bibliographic descriptions are formatted for display, decoding
;; common HTML entities, removing source indentation, and
;; preserving paragraph boundaries. The source metadata is
;; left unchanged.
;;
;; Frotz runs in an Emacs terminal buffer, which is automatically
;; closed when the interpreter exits. Saved games use the Quetzal
;; format and are stored in per-game directories, optionally
;; shared through iCloud Drive with Frotz on iPadOS.
;;
;; Requirements:
;;   - Frotz, for playing games
;;   - Babel, for identifying story files
;;   - Python 3, for catalogue maintenance
;;   - merge-ifiction.py, for merging iFiction records
;;
;; Commands:
;;   `zmachine' Select and play a game.
;;   `zmachine-list-games' Browse the game catalogue.
;;   `zmachine-update-catalogue' Retrieve missing metadata.
;;
;; Game catalogue:
;;   RET Play the selected game.
;;   i Display bibliographic information.
;;   f Open the story directory in Dired.
;;   g Refresh the catalogue.
;;   q Close the catalogue.
;;
;; Running games:
;;   C-c C-q Terminate Frotz and close the game buffer.
;;
;; Configuration:
;;   `zmachine-directory' Base directory for game metadata.
;;   `zmachine-directories' Directories containing story files.
;;   `zmachine-catalogue' Local iFiction catalogue.
;;   `zmachine-save-directory' Directory for Quetzal saves.
;;
;; ZCODE_PATH is synchronized with `zmachine-directories' through
;; the customization setter.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tabulated-list)
(require 'xml)

;;; Z-Machine — Frotz

(defvar zmachine-directory
  (expand-file-name "~/Documents/Games/")
  "Base directory for Z-machine games and metadata.")

(defun zmachine--set-directories (symbol value)
  "Set SYMBOL to VALUE and update ZCODE_PATH."
  (set-default symbol value)
  (setenv "ZCODE_PATH"
          (mapconcat #'expand-file-name value path-separator)))

(defcustom zmachine-directories
  '("~/Documents/Games/Infocom"
    "~/Documents/Games/z-code")
  "Directories containing Z-machine story files."
  :type '(repeat directory)
  :group 'zmachine
  :set #'zmachine--set-directories)

;; Export the story search path to Frotz.
(zmachine--set-directories
 'zmachine-directories zmachine-directories)

(defvar zmachine-catalogue
  (expand-file-name "babel.ifiction" zmachine-directory)
  "Local iFiction bibliographic catalogue.")

(defcustom zmachine-sort-series t
  "Non-nil means sort catalogue games by series within each directory.
When nil, sort games bibliographically by title within each directory."
  :type 'boolean
  :group 'zmachine)

(defcustom zmachine-save-directory
  (expand-file-name "Saves/" zmachine-directory)
  "Base directory for per-game Quetzal save files."
  :type 'directory
  :group 'zmachine)

(defun zmachine--save-directory (file)
  "Return the iCloud save directory for story FILE.
Create the directory if necessary."
  (let ((dir (expand-file-name
              (concat (file-name-nondirectory file) ".d/")
              zmachine-save-directory)))
    (make-directory dir t)
    dir))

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

(defun zmachine-xml-text (node)
  "Return textual content of XML NODE, decoding HTML entities."
  (when node
    (let ((text
           (string-trim
            (mapconcat #'identity
                       (cl-remove-if-not
                        #'stringp (xml-node-children node))
                       ""))))
      (with-temp-buffer
        (insert text)
        (goto-char (point-min))
        (while (re-search-forward
                "&\\(#x[[:xdigit:]]+\\|#[0-9]+\\|[[:alpha:]]+\\);" nil t)
          (let* ((entity (match-string 1))
                 (replacement
                  (cond
                   ((string-prefix-p "#x" entity)
                    (char-to-string
                     (string-to-number (substring entity 2) 16)))
                   ((string-prefix-p "#" entity)
                    (char-to-string
                     (string-to-number (substring entity 1))))
                   (t
		    (cdr (assoc entity
				'(("quot" . "\"")
				  ("apos" . "'")
				  ("amp"  . "&")
				  ("lt"   . "<")
				  ("gt"   . ">")
				  ("nbsp" . " "))))))))
            (when replacement
              (replace-match replacement t t))))
        (buffer-string)))))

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

(defun zmachine--format (file)
  "Return the actual Z-machine format of story FILE.
Handle both raw Z-code files and Blorb containers."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (let ((version
           (if (and (>= (buffer-size) 12)
                    (string= (buffer-substring 1 5) "FORM")
                    (string= (buffer-substring 9 13) "IFRS"))
               ;; Blorb: locate the embedded ZCOD chunk.
               (let ((pos 13)
                     (found nil))
                 (while (and (not found)
                             (<= (+ pos 7) (point-max)))
                   (let* ((type (buffer-substring pos (+ pos 4)))
                          (size (buffer-substring
                                 (+ pos 4) (+ pos 8)))
                          (length
                           (cl-reduce
                            (lambda (n byte) (+ (* n 256) byte))
                            (string-to-list size)
                            :initial-value 0)))
                     (when (and (string= type "ZCOD")
                                (> length 0)
                                (< (+ pos 8) (point-max)))
                       (setq found (char-after (+ pos 8))))
                     (setq pos (+ pos 8 length (% length 2)))))
                 found)
             ;; Ordinary Z-code: version is the first byte.
             (char-after (point-min)))))
      (if (and version (<= 1 version 8))
          (format "Z%d" version)
        "Unknown"))))

(defun zmachine--sort-title (title)
  "Return TITLE normalized for bibliographic sorting."
  (replace-regexp-in-string
   "\\`\\(a\\|an\\|the\\) +"
   ""
   (downcase title) t t))

(defun zmachine--year (date)
  "Return the four-digit year from DATE, or an empty string."
  (if (and date
           (string-match "\\`[0-9]\\{4\\}" date))
      (match-string 0 date)
    ""))

(defun zmachine--metadata ()
  "Return a hash table of iFiction metadata indexed by IFID."
  (let ((table (make-hash-table :test #'equal)))
    (when (file-readable-p zmachine-catalogue)
      (dolist (root (xml-parse-file zmachine-catalogue))
        (dolist (story (xml-node-children root))
          (when (and (consp story)
                     (string-suffix-p
                      "story" (symbol-name (xml-node-name story))))
            (let* ((ident (zmachine-xml-child
                           story "identification"))
                   (biblio (zmachine-xml-child
                            story "bibliographic"))
                   (record
                    (list
                     :title (zmachine-xml-text
                             (zmachine-xml-child biblio "title"))
                     :author (zmachine-xml-text
                              (zmachine-xml-child biblio "author"))
                     :year (zmachine-xml-text
                            (zmachine-xml-child
                             biblio "firstpublished"))
                     :description (zmachine-xml-text
                                   (zmachine-xml-child
                                    biblio "description"))
		     :series (zmachine-xml-text
			      (zmachine-xml-child biblio "series"))
		     :seriesnumber (zmachine-xml-text
				    (zmachine-xml-child biblio "seriesnumber"))
		     :genre (zmachine-xml-text
			     (zmachine-xml-child biblio "genre"))
		     :forgiveness (zmachine-xml-text
				   (zmachine-xml-child biblio "forgiveness")))))
              (when ident
                (dolist (child (xml-node-children ident))
                  (when (and (consp child)
                             (string-suffix-p
                              "ifid"
                              (symbol-name (xml-node-name child))))
                    (when-let* ((ifid (zmachine-xml-text child)))
                      (puthash ifid record table))))))))))
    table))

(defun zmachine--games ()
  "Return the available Z-machine games with bibliographic metadata."
  (let ((metadata (zmachine--metadata))
        (games nil)
        (case-fold-search t)
        (regexp "\\.\\(z[1-8]\\|zblorb\\|blorb\\|dat\\)\\'"))
    (dolist (dir zmachine-directories)
      (when (file-directory-p dir)
        (dolist (file (directory-files-recursively dir regexp))
          (let* ((ifid (zmachine-ifid file))
                 (record (and ifid (gethash ifid metadata)))
                 (title (or (plist-get record :title)
                            (file-name-base file))))
            (push
             (list :file file
                   :directory (file-name-nondirectory
                               (directory-file-name dir))
                   :relative (file-relative-name file dir)
                   :ifid ifid
                   :catalogued (and record t)
                   :title title
                   :author (plist-get record :author)
                   :year (plist-get record :year)
                   :description (plist-get record :description)
                   :format (zmachine--format file)
		   :series (plist-get record :series)
		   :seriesnumber (plist-get record :seriesnumber)
		   :genre (plist-get record :genre)
		   :forgiveness (plist-get record :forgiveness))
             games)))))
    (nreverse games)))

(defun zmachine-read-story ()
  "Select a Z-machine story using its bibliographic title."
  (let ((candidates nil))
    (dolist (game (zmachine--games))
      (let ((title (plist-get game :title))
            (dir (plist-get game :directory))
            (relative (plist-get game :relative))
            (ifid (plist-get game :ifid))
            (catalogued (plist-get game :catalogued))
            (file (plist-get game :file)))
        (push
         (cons
          (concat
           (format "%s  [%s/%s]" title dir relative)
           (if (and ifid (not catalogued))
               (format " IFID: %s" ifid)
             ""))
          file)
         candidates)))
    (unless candidates
      (user-error "No Z-machine stories found"))
    (setq candidates
          (sort candidates
                (lambda (a b)
                  (string-lessp
                   (zmachine--sort-title (car a))
                   (zmachine--sort-title (car b))))))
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
            action candidates string pred)))
       nil t)
      candidates))))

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
         (buffer (get-buffer-create "*Z-Machine*")))
    ;; Display the buffer before initializing the terminal.
    (switch-to-buffer buffer)
    (make-term "Z-Machine" "frotz" nil file)
    (let ((process (get-buffer-process buffer)))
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
                 (kill-buffer buf))))))))))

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
      (fundamental-mode)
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
			  script "--catalogue"
			  (expand-file-name zmachine-catalogue)
			  (reverse downloads))))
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

;;; Z-Machine game catalogue

(defvar-local zmachine--catalogue-games nil
  "Games displayed in the current Z-machine catalogue.")

(defvar zmachine-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "RET") #'zmachine-list-play)
    (define-key map (kbd "i") #'zmachine-describe-game)
    (define-key map (kbd "f") #'zmachine-list-dired)
    map)
  "Keymap for `zmachine-list-mode'.")

(define-derived-mode zmachine-list-mode tabulated-list-mode
  "Z-Machine Games"
  "Major mode for browsing a Z-machine game catalogue."
  (setq tabulated-list-format
      [("Directory" 12 t :pad-right 2)
       ("Title"     45 t :pad-right 2)
       ("Author"    35 t :pad-right 2)
       ("Year"       6 t :pad-right 2)
       ("Format"     8 t)])
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key nil)
  (add-hook 'tabulated-list-revert-hook
            #'zmachine-list-refresh nil t)
  (tabulated-list-init-header))

(defun zmachine--game-lessp (a b)
  "Sort games by directory, series, series number, then title."
  (let* ((dir-a (downcase (plist-get a :directory)))
         (dir-b (downcase (plist-get b :directory)))
         (series-a (plist-get a :series))
         (series-b (plist-get b :series))
         (number-a (plist-get a :seriesnumber))
         (number-b (plist-get b :seriesnumber))
         (title-a (zmachine--sort-title (plist-get a :title)))
         (title-b (zmachine--sort-title (plist-get b :title))))
    (cond
     ;; Directory first.
     ((not (string= dir-a dir-b))
      (string-lessp dir-a dir-b))

     ;; When series sorting is disabled, sort by title.
     ((not zmachine-sort-series)
      (string-lessp title-a title-b))

     ;; Series precede standalone works.
     ((and series-a (not series-b)) t)
     ((and series-b (not series-a)) nil)

     ;; Different series sort alphabetically.
     ((and series-a series-b
           (not (string-equal-ignore-case series-a series-b)))
      (string-lessp (downcase series-a)
                    (downcase series-b)))

     ;; Within a series, numbered entries come first.
     ((and series-a series-b number-a (not number-b)) t)
     ((and series-a series-b number-b (not number-a)) nil)

     ;; Within a series, sort by numeric position.
     ((and series-a series-b number-a number-b
           (/= (string-to-number number-a)
               (string-to-number number-b)))
      (< (string-to-number number-a)
         (string-to-number number-b)))

     ;; Otherwise, sort bibliographically by title.
     (t (string-lessp title-a title-b)))))

(defun zmachine-list-refresh ()
  "Refresh the Z-machine catalogue entries."
  (setq zmachine--catalogue-games
        (sort (zmachine--games) #'zmachine--game-lessp))
  (let ((previous nil)
	(entries nil))
    (dolist (game zmachine--catalogue-games)
      (when (and previous
		 (or
		  ;; Always separate directories.
		  (not (equal (plist-get previous :directory)
                              (plist-get game :directory)))

		  ;; Separate series from standalone works only
		  ;; when series sorting is enabled.
		  (and zmachine-sort-series
                       (plist-get previous :series)
                       (not (plist-get game :series)))))
	(push (list nil (vector "" "" "" "" "")) entries))
      (push
       (list (plist-get game :file)
             (vector
              (plist-get game :directory)
              (plist-get game :title)
              (or (plist-get game :author) "")
              (zmachine--year (plist-get game :year))
              (plist-get game :format)))
       entries)
      (setq previous game))
    (setq tabulated-list-entries (nreverse entries)))
  (setq tabulated-list-sort-key nil))

(defun zmachine-list-games ()
  "Display the available Z-machine games in a catalogue."
  (interactive)
  (let ((buffer (get-buffer-create "*Z-Machine Games*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'zmachine-list-mode)
        (zmachine-list-mode))
      (zmachine-list-refresh)
      (tabulated-list-print t))
    (pop-to-buffer buffer)))

(defun zmachine--game-at-point ()
  "Return the catalogue record at point."
  (let ((file (tabulated-list-get-id)))
    (or (cl-find file zmachine--catalogue-games
                 :key (lambda (game) (plist-get game :file))
                 :test #'equal)
        (user-error "No game on this line"))))

(defun zmachine-list-play ()
  "Play the Z-machine game at point."
  (interactive)
  (zmachine (plist-get (zmachine--game-at-point) :file)))

(defun zmachine-list-dired ()
  "Visit the selected game's directory in Dired."
  (interactive)
  (dired (file-name-directory
          (plist-get (zmachine--game-at-point) :file))))

(defun zmachine--format-description (description)
  "Format DESCRIPTION, preserving paragraphs and removing indentation."
  (with-temp-buffer
    (insert description)

    ;; Convert HTML breaks into paragraph separators.
    (goto-char (point-min))
    (while (re-search-forward
            "<br[[:space:]]*/?>\\|</?p[^>]*>" nil t)
      (replace-match "\n\n" t t))

    ;; Split into paragraphs before normalizing whitespace.
    (let ((paragraphs
           (split-string (buffer-string)
                         "\n[ \t]*\n+" t)))
      (mapconcat
       (lambda (paragraph)
         ;; Join source lines and remove XML indentation.
         (string-trim
          (replace-regexp-in-string
           "[[:space:]]+" " " paragraph)))
       paragraphs
       "\n\n"))))

(defun zmachine-describe-game ()
  "Display bibliographic details of the game at point."
  (interactive)
  (let* ((game (zmachine--game-at-point))
         (buffer (get-buffer-create "*Z-Machine Info*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert
	 (format "%s\n\n" (plist-get game :title))
	 (format "Author:      %s\n"
		 (or (plist-get game :author) "Unknown"))
	 (format "Published:   %s\n"
		 (or (plist-get game :year) "Unknown")))

	;; Optional bibliographic fields.
	(when-let* ((series (plist-get game :series)))
	  (insert
	   (format "Series:      %s%s\n"
		   series
		   (if-let* ((number (plist-get game :seriesnumber)))
		       (format " (%s)" number)
		     ""))))

	(when-let* ((genre (plist-get game :genre)))
	  (insert (format "Genre:       %s\n" genre)))

	(when-let* ((forgiveness (plist-get game :forgiveness)))
	  (insert (format "Forgiveness: %s\n" forgiveness)))

	;; File information.
	(insert
	 (format "Directory:   %s\n"
		 (plist-get game :directory))
	 (format "Format:      %s\n"
		 (plist-get game :format))
	 (format "IFID:        %s\n"
		 (or (plist-get game :ifid) "Unknown"))
	 (format "Story file:  %s\n"
		 (plist-get game :file)))
        (when-let* ((description
		     (plist-get game :description)))
	  (insert "\nDescription:\n\n"
		  (zmachine--format-description description)
		  "\n"))
        (goto-char (point-min))
        (special-mode)
	(visual-line-mode 1)))
    (display-buffer buffer)))

(provide 'zmachine)

;;; zmachine.el ends here

; LocalWords:  zmachine py xdigit ZMachine nMerging nStory nRecords
; LocalWords:  nUnresolved firstpublished br nDescription apos lt
; LocalWords:  seriesnumber
