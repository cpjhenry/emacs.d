;;; kaun.el --- Publishing tools for Geminispace -*- lexical-binding: t; -*-

;; 2026-11-30

;;; Commentary:

;; Tools for maintaining and publishing Gemini capsules.
;; Content is maintained locally and published using rsync over SSH.

;;; Code:

(defgroup kaun nil
  "Tools for publishing Gemini capsules."
  :group 'applications
  :prefix "kaun-")

(defcustom kaun-gemini-directory "~/Documents/gemini/"
  "Local directory containing the Gemini capsule."
  :type 'directory
  :group 'kaun)

(defcustom kaun-gemini-destination "overcat:/srv/gemini/"
  "Remote rsync destination for the Gemini capsule."
  :type 'string
  :group 'kaun)

(defcustom kaun-rsync-excludes
  '(".DS_Store" ".~/***" "*~")
  "Patterns excluded when publishing the capsule."
  :type '(repeat string)
  :group 'kaun)

;;;###autoload
(defun kaun-publish (&optional dry-run)
  "Publish the Gemini capsule using rsync.
With prefix argument DRY-RUN, preview changes without publishing."
  (interactive "P")
  (let* ((source (file-name-as-directory
                  (expand-file-name kaun-gemini-directory)))
         (args (append
                (list (if dry-run "-ain" "-ai") "--delete")
                (mapcar (lambda (pattern)
                          (concat "--exclude=" pattern))
                        kaun-rsync-excludes)
                (list source kaun-gemini-destination))))
    (unless (file-directory-p source)
      (user-error "Capsule directory does not exist: %s" source))
    (when (get-buffer-process "*kaun*")
      (user-error "Kaun publishing process already running"))
    (async-shell-command
     (mapconcat #'shell-quote-argument
                (cons "rsync" args) " ")
     "*kaun*")
    (with-current-buffer "*kaun*"
      (local-set-key (kbd "q") #'quit-window))))

;;;###autoload
(defun kaun-new-entry (title)
  "Create today's flight log entry with TITLE."
  (interactive "sFlight log title: ")
  (require 'calendar)
  (require 'ind)
  (let* ((now (current-time))
         (date (calendar-current-date))
         (file (expand-file-name
                (format-time-string "%Y%m%d.gmi" now)
                (expand-file-name "users/cpj/"
                                  kaun-gemini-directory))))
    (find-file file)
    ;; markdown-mode auto-selected by auto-mode-alist in use-package
    (when (zerop (buffer-size))
      (insert
       (format "# %s\n%s/cpj\n%s\n\nSi vales, bene est; ego valeo.\n\n"
               title
               (format-time-string "%F" now)
               (ind--roman-calendar-line date t))))
    (goto-char (point-max))))

(provide 'kaun)

;;; kaun.el ends here
; LocalWords:  srv ain
