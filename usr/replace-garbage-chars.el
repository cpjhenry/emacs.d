;;; replace-garbage-chars.el --- Repair and normalize typography -*- lexical-binding: t; -*-

;; Author: cpj
;; Version: 0.2
;; Keywords: convenience, text
;; Package-Requires: ((emacs "24.4"))

;;; Commentary:

;; Originally inspired by:
;; https://www.emacswiki.org/emacs/ReplaceGarbageChars
;;
;; Two distinct operations:
;;
;;   M-x replace-garbage-chars
;;       Repair mojibake, CP1252 artefacts and common HTML
;;       entities, preserving legitimate Unicode typography.
;;
;;   M-x normalize-ascii-chars
;;       Repair text and normalize typography to conventional
;;       ASCII equivalents.
;;
;; Both commands:
;; - operate on the active region or the whole buffer
;; - work in read-only buffers
;; - report the number of replacements made
;; - suppress messages with a prefix argument
;;
;; String-based counterparts:
;;
;;   replace-garbage-chars-in-string
;;   normalize-ascii-chars-in-string
;;
;; Replacement tables and their derived caches share a
;; common implementation.

;;; Code:

(defmacro define-replacement-table (name table &optional doc)
  "Define TABLE and derived caches for NAME."
  (let* ((alist   (intern (format "%s-alist" name)))
         (regexp  (intern (format "%s--regexp" name)))
         (htable  (intern (format "%s--table" name)))
         (rebuild (intern (format "%s--rebuild-cache" name))))
    `(progn
       (defvar ,alist ,table ,doc)

       (defvar ,regexp nil
         ,(format "Regexp matching entries in `%s'." alist))

       (defvar ,htable nil
         ,(format "Hash table derived from `%s'." alist))

       (defun ,rebuild ()
         ,(format "Rebuild internal caches for `%s'." name)
         (setq ,regexp
               (regexp-opt (mapcar #'car ,alist)))
         (setq ,htable
               (let ((table (make-hash-table :test #'equal)))
                 (dolist (pair ,alist table)
                   (puthash (car pair) (cdr pair) table))))))))

;;; Unicode repair table

(define-replacement-table
 replace-garbage-chars
 '(;; CP1252 control characters
   ("\u0085" . "…")
   ("\u0091" . "‘")
   ("\u0092" . "’")
   ("\u0093" . "“")
   ("\u0094" . "”")
   ("\u0095" . "•")
   ("\u0096" . "–")
   ("\u0097" . "—")

   ;; UTF-8 misinterpreted as Latin-1
   ("\u00e2\u0080\u0098" . "‘")
   ("\u00e2\u0080\u0099" . "’")
   ("\u00e2\u0080\u009c" . "“")
   ("\u00e2\u0080\u009d" . "”")
   ("\u00e2\u0080\u0093" . "–")
   ("\u00e2\u0080\u0094" . "—")
   ("\u00e2\u0080\u00a6" . "…")
   ("\u00e2\u0080\u00a2" . "•")

   ;; UTF-8 misinterpreted as CP1252
   ("â€˜" . "‘")
   ("â€™" . "’")
   ("â€œ" . "“")
   ("â€\u009d" . "”")
   ("â€“" . "–")
   ("â€”" . "—")
   ("â€¦" . "…")
   ("â€¢" . "•")

   ;; Named HTML entities
   ("&amp;"    . "&")
   ("&quot;"   . "\"")
   ("&apos;"   . "'")
   ("&lt;"     . "<")
   ("&gt;"     . ">")
   ("&nbsp;"   . "\u00a0")
   ("&lsquo;"  . "‘")
   ("&rsquo;"  . "’")
   ("&ldquo;"  . "“")
   ("&rdquo;"  . "”")
   ("&ndash;"  . "–")
   ("&mdash;"  . "—")
   ("&hellip;" . "…")
   ("&bull;"   . "•")

   ;; Decimal HTML entities
   ("&#34;"   . "\"")
   ("&#38;"   . "&")
   ("&#39;"   . "'")
   ("&#039;"  . "'")
   ("&#60;"   . "<")
   ("&#62;"   . ">")
   ("&#160;"  . "\u00a0")
   ("&#8211;" . "–")
   ("&#8212;" . "—")
   ("&#8216;" . "‘")
   ("&#8217;" . "’")
   ("&#8220;" . "“")
   ("&#8221;" . "”")
   ("&#8226;" . "•")
   ("&#8230;" . "…")

   ;; Hexadecimal HTML entities
   ("&#x22;"   . "\"")
   ("&#x26;"   . "&")
   ("&#x27;"   . "'")
   ("&#x2013;" . "–")
   ("&#x2014;" . "—")
   ("&#x2018;" . "‘")
   ("&#x2019;" . "’")
   ("&#x201c;" . "“")
   ("&#x201C;" . "“")
   ("&#x201d;" . "”")
   ("&#x201D;" . "”")
   ("&#x2022;" . "•")
   ("&#x2026;" . "…"))

 "Alist of replacements for repairing malformed text.")

;;; ASCII typography table

(define-replacement-table
 normalize-ascii-chars
 '(("‘" . "'")
   ("’" . "'")
   ("“" . "\"")
   ("”" . "\"")
   ("–" . "--")
   ("—" . "---")
   ("―" . "---")
   ("⸻" . "------")
   ("…" . "...")
   ("•" . "-")
   ("\u00a0" . " ")
   ("\u202f" . " "))

 "Alist of replacements for ASCII typography normalization.")

;;; Shared replacement engine

(defun replace-garbage-chars--buffer (beg end regexp table)
  "Replace matches of REGEXP using TABLE between BEG and END.
Return the number of replacements made."
  (let ((count 0)
        (case-fold-search nil)
        (inhibit-read-only t))
    (atomic-change-group
      (save-excursion
        (save-restriction
          (narrow-to-region beg end)
          (goto-char (point-min))
          (while (re-search-forward regexp nil t)
            (let* ((face (get-text-property
                          (match-beginning 0) 'face))
                   (replacement
                    (gethash (match-string-no-properties 0)
                             table)))
              (when replacement
                (replace-match replacement t t)
                (when face
                  (add-text-properties
                   (- (point) (length replacement))
                   (point)
                   `(face ,face)))
                (setq count (1+ count))))))))
    count))

(defun replace-garbage-chars--string (string regexp table)
  "Replace matches in STRING of REGEXP using TABLE."
  (let ((case-fold-search nil))
    (replace-regexp-in-string
     regexp
     (lambda (match)
       (gethash (substring-no-properties match)
                table match))
     string t t)))

(defun replace-garbage-chars--bounds ()
  "Return the active region bounds, or nil bounds."
  (if (region-active-p)
      (list (region-beginning) (region-end))
    (list nil nil)))

;;; Cache management

;;;###autoload
(defun replace-garbage-chars-rebuild-cache ()
  "Rebuild caches for repair and ASCII normalization."
  (interactive)
  (replace-garbage-chars--rebuild-cache)
  (normalize-ascii-chars--rebuild-cache)
  (when (called-interactively-p 'interactive)
    (message "Replacement caches rebuilt.")))

;;; String operations

;;;###autoload
(defun replace-garbage-chars-in-string (string)
  "Repair malformed characters in STRING.
Preserve legitimate Unicode typography."
  (replace-garbage-chars--string
   string
   replace-garbage-chars--regexp
   replace-garbage-chars--table))

;;;###autoload
(defun normalize-ascii-chars-in-string (string)
  "Repair STRING and normalize its typography to ASCII."
  (replace-garbage-chars--string
   (replace-garbage-chars-in-string string)
   normalize-ascii-chars--regexp
   normalize-ascii-chars--table))

;;; Interactive buffer operations

;;;###autoload
(defun replace-garbage-chars (&optional beg end)
  "Repair malformed text between BEG and END.

Operate on the active region, or the entire buffer.
With a prefix argument, suppress the interactive message.

Return the number of replacements made."
  (interactive (replace-garbage-chars--bounds))
  (let ((count
         (replace-garbage-chars--buffer
          (or beg (point-min))
          (or end (point-max))
          replace-garbage-chars--regexp
          replace-garbage-chars--table)))
    (when (and (called-interactively-p 'interactive)
               (not current-prefix-arg))
      (message "Garbage in, garbage out. %d replacement%s made."
               count
               (if (= count 1) "" "s")))
    count))

;;;###autoload
(defun normalize-ascii-chars (&optional beg end)
  "Repair text and normalize its typography to ASCII.

Operate on BEG and END, the active region, or the
entire buffer.

With a prefix argument, suppress the interactive message.

Return the total number of replacements made."
  (interactive (replace-garbage-chars--bounds))
  (let ((count 0))
    (atomic-change-group
      (save-restriction
        (narrow-to-region (or beg (point-min))
                          (or end (point-max)))
        (setq count
              (+ (replace-garbage-chars
                  (point-min) (point-max))
                 (replace-garbage-chars--buffer
                  (point-min)
                  (point-max)
                  normalize-ascii-chars--regexp
                  normalize-ascii-chars--table)))))
    (when (and (called-interactively-p 'interactive)
               (not current-prefix-arg))
      (message "Typography normalized. %d replacement%s made."
               count
               (if (= count 1) "" "s")))
    count))

;; Build caches at load time.
(replace-garbage-chars-rebuild-cache)

(provide 'replace-garbage-chars)

;;; replace-garbage-chars.el ends here
