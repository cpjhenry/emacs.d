;;; normalize-text.el --- DWIM text normalization helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; This package provides routines for normalizing pasted or imported
;; text while preserving intentional structure.
;;
;; The primary entry point is `normalize-text-dwim', which operates on
;; the active region if one exists, otherwise on the entire buffer.
;;
;; The normalization process is intentionally conservative:
;;
;; - Removes leading whitespace at the beginning of lines.
;; - Removes trailing whitespace at the ends of lines.
;; - Collapses runs of multiple literal spaces into a single space.
;; - Preserves internal tabs.
;; - Normalizes asterisk list markers in non-Org text buffers.
;; - Collapses excessive blank lines while preserving paragraph breaks.
;;
;; Protected structures are excluded from all normalization:
;;
;; - Org tables
;; - Org source blocks
;; - Org example blocks
;; - Org fixed-width regions
;; - Org inline code and verbatim text
;; - Markdown fenced code blocks
;; - Markdown inline code
;;
;; Markdown-style code protection does not depend on `markdown-mode'
;; and is also available in ordinary text and Fundamental mode buffers.
;; Unclosed code fences are protected through the end of the buffer.
;;
;; The package is intended primarily for cleaning text pasted from web
;; browsers, PDFs, email, generated content, or other external sources
;; before restructuring or editing.
;;
;; Philosophy:
;;
;; The goal is not typographic perfection, but practical normalization:
;; reduce noise, preserve meaning, and avoid damaging intentional
;; formatting.
;;
;; Normalize the prose; preserve the code.
;;
;; This package reflects a "do what I mean" editing style, favouring
;; safe cleanup operations over aggressive reformatting.

;; Related org tools:

;; The `normalize-text-org-unfill' command removes hard line breaks
;; within Org prose paragraphs, allowing visual-line-mode to wrap text
;; according to the available window width.
;;
;; The command operates on the active region, or the entire buffer
;; when no region is active.  It uses the Org element parser to
;; distinguish prose paragraphs from structural elements, preserving
;; headings, metadata, properties, tables, source blocks, drawers,
;; and paragraphs containing explicit Org line breaks.
;;
;; Unlike general-purpose unfill commands, it respects the structure
;; of an Org document.

;;; Code:

(require 'cl-lib)

(declare-function org-element-parse-buffer "org-element")
(declare-function org-element-map "org-element")
(declare-function org-element-property "org-element")

(defun normalize-text--org-regions ()
  "Return ranges of protected Org elements."
  (when (derived-mode-p 'org-mode)
    (org-element-map
        (org-element-parse-buffer)
        '(table src-block example-block fixed-width code verbatim)
      (lambda (element)
        (let ((beg (org-element-property :begin element))
              (end (org-element-property :end element)))
          (when (and beg end)
            (cons beg end)))))))

(defun normalize-text--fenced-regions ()
  "Return ranges of Markdown-style fenced code blocks.

Recognizes backtick and tilde fences of three or more characters.
A closing fence must use the same character and be at least as
long as the opening fence.  An unclosed fence extends to the end
of the buffer."
  (save-excursion
    (goto-char (point-min))
    (let (regions)
      (while (re-search-forward
              "^[ \t]*\\(`\\{3,\\}\\|~\\{3,\\}\\).*"
              nil t)
        (let* ((beg (line-beginning-position))
               (fence (match-string-no-properties 1))
               (char (substring fence 0 1))
               (len (length fence))
               (closing
                (format "^[ \t]*%s\\{%d,\\}[ \t]*$"
                        (regexp-quote char) len)))
          (forward-line 1)
          (if (re-search-forward closing nil t)
              (forward-line 1)
            (goto-char (point-max)))
          (push (cons beg (point)) regions)))
      (nreverse regions))))

(defun normalize-text--inline-regions (beg end)
  "Return ranges of backtick-delimited inline code between BEG and END.

Opening and closing backtick runs must have the same length."
  (save-excursion
    (goto-char beg)
    (let (regions)
      (while (re-search-forward "`+" end t)
        (let ((start (match-beginning 0))
              (resume (point))
              (len (length (match-string-no-properties 0)))
              found)
          (while (and (not found)
                      (re-search-forward "`+" end t))
            (when (= len (length (match-string-no-properties 0)))
              (setq found t)
              (push (cons start (point)) regions)))
          (unless found
            (goto-char resume))))
      (nreverse regions))))

(defun normalize-text--merge-regions (regions)
  "Sort and merge overlapping or adjacent REGIONS."
  (let (merged)
    (dolist (region
             (sort (copy-sequence regions)
                   (lambda (a b) (< (car a) (car b)))))
      (if (and merged
               (<= (car region) (cdar merged)))
          (setcdr (car merged)
                  (max (cdar merged) (cdr region)))
        (push (cons (car region) (cdr region)) merged)))
    (nreverse merged)))

(defun normalize-text--protected-regions ()
  "Return merged ranges of protected content in the buffer."
  (save-match-data
    (save-restriction
      (widen)
      (let* ((blocks
              (normalize-text--merge-regions
               (append (normalize-text--org-regions)
                       (normalize-text--fenced-regions))))
             (pos (point-min))
             inline)
        ;; Detect inline code only outside protected blocks.
        (unless (derived-mode-p 'org-mode)
          (dolist (block blocks)
            (when (< pos (car block))
              (setq inline
                    (nconc inline
                           (normalize-text--inline-regions
                            pos (car block)))))
            (setq pos (cdr block)))
          (when (< pos (point-max))
            (setq inline
                  (nconc inline
                         (normalize-text--inline-regions
                          pos (point-max))))))
        (normalize-text--merge-regions
         (append blocks inline))))))

(defun normalize-text--protected-p (beg end regions)
  "Return non-nil if BEG through END overlaps protected REGIONS."
  (cl-some
   (lambda (region)
     (and (< beg (cdr region))
          (> end (car region))))
   regions))

(defun normalize-text--replace (regexp replacement regions)
  "Replace REGEXP with REPLACEMENT outside protected REGIONS.
Return the number of replacements made."
  (let ((count 0))
    (goto-char (point-min))
    (while (re-search-forward regexp nil t)
      (unless (normalize-text--protected-p
               (match-beginning 0)
               (match-end 0)
               regions)
        (replace-match replacement t t)
        (setq count (1+ count))))
    count))

(defun normalize-text--prose (regions)
  "Normalize prose outside protected REGIONS.
Return the total number of replacements made."
  (let ((count 0))

    ;; Remove leading and trailing whitespace.
    (cl-incf count
             (normalize-text--replace "^[ \t]+" "" regions))
    (cl-incf count
             (normalize-text--replace "[ \t]+$" "" regions))

    ;; Normalize Markdown-style bullets in non-Org text buffers.
    (when (and (derived-mode-p 'text-mode)
               (not (derived-mode-p 'org-mode)))
      (cl-incf count
               (normalize-text--replace "^\\* " "- " regions)))

    ;; Collapse runs of literal spaces, preserving internal tabs.
    (cl-incf count
             (normalize-text--replace "  +" " " regions))

    ;; Collapse excessive blank lines, preserving paragraph breaks.
    (cl-incf count
             (normalize-text--replace "\n\\{3,\\}" "\n\n" regions))

    count))

(defun normalize-text-dwim (beg end)
  "Normalize text in region, or whole buffer if no region.

Remove leading and trailing whitespace, collapse runs of literal
spaces, and reduce excessive blank lines.

Preserve internal tabs and intentional formatting in protected
Org structures, fenced code blocks, and inline code.

With a prefix argument, suppress the interactive message.

Return the number of replacements made."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (list (point-min) (point-max))))

  (unless (or (derived-mode-p 'text-mode)
              (eq major-mode 'fundamental-mode))
    (user-error "Not a text or Fundamental mode buffer"))

  (let ((count 0))
    (save-excursion
      (save-restriction
        (let ((regions
               (mapcar
                (lambda (region)
                  (cons (copy-marker (car region) t)
                        (copy-marker (cdr region))))
                (normalize-text--protected-regions))))
          (unwind-protect
              (progn
                (narrow-to-region beg end)
                (atomic-change-group
                  (setq count
                        (normalize-text--prose regions))))
            ;; Release temporary markers.
            (dolist (region regions)
              (set-marker (car region) nil)
              (set-marker (cdr region) nil))))))

    (when (and (called-interactively-p 'interactive)
               (not current-prefix-arg))
      (message
       (if (zerop count)
           "Text already normalized."
         (format "Text normalized. %d replacement%s made."
                 count
                 (if (= count 1) "" "s")))))
    count))

(defun normalize-text-org-unfill (beg end)
  "Unfill Org prose paragraphs in the active region or buffer.
Preserve other Org elements and skip paragraphs containing
explicit line breaks."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (list (point-min) (point-max))))
  (unless (derived-mode-p 'org-mode)
    (user-error "Not an Org buffer"))
  (require 'org-element)
  (let ((fill-column most-positive-fixnum))
    (atomic-change-group
      (save-excursion
        (dolist
            (pos
             (reverse
              (org-element-map (org-element-parse-buffer)
                  'paragraph
                (lambda (p)
                  (let ((start (org-element-property
                                :contents-begin p))
                        (finish (org-element-property
                                 :contents-end p)))
                    (when (and start finish
                               (>= start beg)
                               (<= finish end)
                               (not (org-element-lineage
                                     p '(drawer property-drawer)))
                               (not (org-element-map
                                     p 'line-break #'identity nil t)))
                      start))))))
          (goto-char pos)
          (org-fill-paragraph nil nil))))))

(defun normalize-text-org-unfill-dwim ()
  "Unfill the active region or current Org paragraph."
  (interactive)
  (require 'org-element)
  (if (use-region-p)
      (normalize-text-org-unfill
       (region-beginning) (region-end))
    (let ((p (org-element-lineage
              (org-element-context) '(paragraph) t)))
      (when p
        (normalize-text-org-unfill
         (org-element-property :contents-begin p)
         (org-element-property :contents-end p))))))

(provide 'normalize-text)

;;; normalize-text.el ends here

; LocalWords:  src
