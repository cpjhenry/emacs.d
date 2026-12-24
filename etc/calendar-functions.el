;;; calendar-functions.el --- my functions -*- lexical-binding: t; -*-

;;; Code:
(require 'calendar)
(require 'holidays)
(require 'solar)

(require 'cl-lib)
(require 'diary-lib)
(require 'parse-time)
(defvar displayed-year)
(defvar displayed-month)

(defun calendar-world-clock ()
  "Display a world clock alongside the Calendar."
  (interactive)
  (let ((calendar-window (selected-window)))
    (world-clock)
    (select-window calendar-window)
    (calendar-redraw)))

(defun display-current-date-and-time ()
  "Display current date and time."
  (interactive)
  (message (format-time-string "%Y-%m-%d %H:%M:%S")))

(defun list-holidays-this-year ()
  "Display holidays for the current or displayed year."
  (interactive)
  (list-holidays
   (or (and (boundp 'displayed-year) displayed-year)
       (nth 2 (calendar-current-date)))))

(defun list-holidays-and-diary-this-month (&optional month)
  "Display holidays and diary entries for MONTH.

When called interactively with a prefix argument, prompt for MONTH.
Otherwise use the currently displayed calendar month, or the
current month if no calendar month is displayed."
  (interactive
   (list
    (when current-prefix-arg
      (read-number "Month: "))))
  (let* ((today (calendar-current-date))
         (month (or month
                    (and (boundp 'displayed-month)
                         displayed-month)
                    (nth 0 today)))
         (year (or (and (boundp 'displayed-year)
                        displayed-year)
                   (nth 2 today)))
         (last-day (calendar-last-day-of-month month year))
         (buf (get-buffer-create "*Month Almanac*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "%s %d\n"
                        (calendar-month-name month)
                        year))

        (dotimes (i last-day)
          (let* ((day (1+ i))
                 (date (list month day year))
                 (entries
                  (append
                   (calendar-check-holidays date)
                   (mapcar #'cadr
                           (diary-list-entries date 1 t)))))
            (when entries
              (insert "\n")
              (insert (format "%02d  %s\n" day (car entries)))
              (dolist (entry (cdr entries))
                (insert (format "    %s\n" entry))))))

        (view-mode)))
    (switch-to-buffer buf)
    (goto-char (point-min))))

;; Harvest solar events via `solar-equinoxes-solstices' (DST-correct),
;; then filter/de-duplicate for full-year display.

(defun list-solar-events-this-year ()
  "Display equinoxes and solstices for the displayed or current year."
  (interactive)
  (let* ((year (or (and (boundp 'displayed-year) displayed-year)
                   (nth 2 (calendar-current-date))))
         (buf (get-buffer-create "*Solar Events*"))
         (entries nil))
    ;; Harvest Emacs' own formatted solar entries month by month.
    (dotimes (m 12)
      (let ((displayed-year year)
            (displayed-month (1+ m)))
        (setq entries (append entries (solar-equinoxes-solstices)))))
    ;; Keep only entries that belong to the requested year.
    (setq entries
          (cl-remove-if-not
           (lambda (entry)
             (= (nth 2 (car entry)) year))
           entries))
    ;; Remove duplicates, then sort by date.
    (setq entries (cl-delete-duplicates entries :test #'equal))
    (setq entries
          (sort entries
                (lambda (a b)
                  (< (calendar-absolute-from-gregorian (car a))
                     (calendar-absolute-from-gregorian (car b))))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Solar events for %d\n\n" year))
        (dolist (entry entries)
          (insert (format "%-30s %s\n"
                          (cadr entry)
                          (calendar-date-string (car entry) nil t))))
        (goto-char (point-min))
        (view-mode 1)))
    (pop-to-buffer buf)))

(defun list-friday-the-13ths (&optional y1 y2)
  "Return Friday the 13th dates from Y1 through Y2 as ISO strings.

Y1 defaults to the current local year and Y2 defaults to Y1.
Interactively, prompt for both years and display the dates in
a read-only buffer."
  (interactive
   (let* ((start-year
           (calendar-read-sexp
            "Starting year (>0)"
            (lambda (year) (and (integerp year) (> year 0)))
            (calendar-extract-year (calendar-current-date))))
          (end-year
           (calendar-read-sexp
            "Ending year (inclusive, >=%s)"
            (lambda (year) (and (integerp year) (>= year start-year)))
            start-year
            start-year)))
     (list start-year end-year)))
  (let* ((start-year (or y1 (calendar-extract-year (calendar-current-date))))
         (end-year (or y2 start-year))
         dates)
    (unless (and (integerp start-year) (> start-year 0)
                 (integerp end-year) (>= end-year start-year))
      (user-error "Enter positive integer years in ascending order"))
    (dotimes (offset (1+ (- end-year start-year)))
      (let ((year (+ start-year offset)))
        (dotimes (index 12)
          (let ((month (1+ index)))
            (when (= (calendar-day-of-week (list month 13 year)) 5)
              (push (format "%04d-%02d-13" year month) dates))))))
    (setq dates (nreverse dates))
    (when (called-interactively-p 'interactive)
      (let ((buffer (get-buffer-create "*Friday the 13ths*"))
            (label (if (= start-year end-year)
                       (format "%d" start-year)
                     (format "%d–%d" start-year end-year))))
        (with-current-buffer buffer
          (special-mode)
          (let ((inhibit-read-only t))
            (erase-buffer)
            (dolist (date dates)
              (let ((month (string-to-number (substring date -5 -3))))
                (insert date ": " (calendar-month-name month) "\n"))))
          (goto-char (point-min))
          (calendar-set-mode-line
           (format "Fridays the 13th in %s" label)))
        (pop-to-buffer-same-window buffer)))
    dates))


;;; cleanup routines

(defun calendar-exit-kill ()
  "Kill Calendar when exiting."
  (interactive)
  (calendar-exit 'kill)
  (delete-other-windows)
  (let ((buffer "*wclock*"))
    (and (get-buffer buffer)
	 (kill-buffer buffer))))

(defun save-diary (&rest _)
  "Save `diary-file' if its buffer is modified."
  (when-let* ((diary-buffer (get-file-buffer diary-file)))
    (when (buffer-modified-p diary-buffer)
      (with-current-buffer diary-buffer
        (save-buffer)))))

;; https://www.emacswiki.org/emacs/DiaryMode
(defun alt-clean-equal-signs () "Make lines of = signs invisible."
	(goto-char (point-min))
	(let ((state buffer-read-only))
		(when state (setq buffer-read-only nil))
		(while (not (eobp)) (search-forward-regexp "^=+$" nil 'move)
		(add-text-properties (match-beginning 0) (match-end 0) '(invisible t)))
		(when state (setq buffer-read-only t))))

;; Replace the built-in `calendar-goto-info-node'.
;;
;; The stock version enlarges the Info window but leaves other windows
;; visible. We instead save the current window configuration, display
;; the Calendar/Diary manual full-frame, and restore the original
;; Calendar layout when quitting Info.

(defvar cpj/calendar--saved-window-configuration nil)

(defun calendar-goto-info-node ()
  "Go to the Info node for the calendar."
  (interactive)
  (let ((calendar-buffer (current-buffer)))
    (setq cpj/calendar--saved-window-configuration
          (current-window-configuration))
    (info "(emacs)Calendar/Diary")
    (delete-other-windows)
    (local-set-key
     (kbd "q")
     (lambda ()
       (interactive)
       (quit-window)
       (when (window-configuration-p cpj/calendar--saved-window-configuration)
         (set-window-configuration cpj/calendar--saved-window-configuration))
       (when (buffer-live-p calendar-buffer)
         (switch-to-buffer calendar-buffer)
         (calendar-redraw))))))


;;; Diary

(defun cpj/calendar-view-diary (&optional arg)
  "Display diary entries for the date at point, including an empty day."
  (interactive "p")
  (let ((display-function diary-display-function))
    (let ((diary-display-function
           (lambda ()
             (unless diary-entries-list
               (setq diary-entries-list
                     (list (list original-date " " "" nil nil))))
             (funcall display-function))))
      (diary-view-entries arg))))

(defun cpj/diary-weekday (&rest weekdays)
  "Return non-nil if diary DATE falls on one of WEEKDAYS.

Each weekday is a symbol such as `monday', `tuesday', or `saturday'."
  (let ((today (calendar-day-of-week date)))
    (seq-some
     (lambda (weekday)
       (let ((entry
              (assoc-string (symbol-name weekday)
                            parse-time-weekdays)))
         (unless entry
           (error "Unknown weekday: %S" weekday))
         (= today (cdr entry))))
     weekdays)))

(defun cpj/diary-fortnightly (month day year)
  "Return non-nil every fourteen days from MONTH DAY YEAR."
  (let ((today (calendar-absolute-from-gregorian date))
        (start
         (calendar-absolute-from-gregorian
          (list month day year))))
    (and (>= today start)
         (zerop (% (- today start) 14)))))

(defun cpj/diary-fortnightly-summer ()
  "Return non-nil every fourteen days from June's first Saturday through September."
  (let* ((year (calendar-extract-year date))
         (today (calendar-absolute-from-gregorian date))
         (start
          (calendar-absolute-from-gregorian
           (calendar-nth-named-day 1 6 6 year)))
         (end
          (calendar-absolute-from-gregorian
           (list 9 30 year))))
    (and (<= start today end)
         (zerop (% (- today start) 14)))))

(defun diary-historical-anniversary (month day year text)
  "Display historical anniversary TEXT for MONTH, DAY, and YEAR."
  (when (and (= (calendar-extract-month date) month)
             (= (calendar-extract-day date) day))
    ;; Org Agenda propagates the final character's text properties
    ;; across diary entries.  U+200B confines superscripting to the suffix.
    (format "%s (%d) - %s\u200b"
        text year
        (ordinal-number (- (calendar-extract-year date) year)))))


;;; calfw

(defun cpj/maccalfw-list-calendars ()
  "Display macOS Calendar details in a temporary buffer."
  (interactive)
  (let ((calendars
	 (sort (copy-sequence (maccalfw-get-calendars))
               (lambda (a b)
		 (string-lessp
                  (or (plist-get a :title) "")
                  (or (plist-get b :title) ""))))))
    (with-current-buffer
        (get-buffer-create "*maccalfw calendars*")
      (let ((inhibit-read-only t))
        (erase-buffer)

        (insert "macOS Calendars\n"
                "===============\n\n"
                (format "%d calendar%s found.\n\n"
                        (length calendars)
                        (if (= (length calendars) 1) "" "s")))

        (cl-loop
         for calendar in calendars
         for number from 1
         do
         (insert (format "%d. %s\n"
                         number
                         (or (plist-get calendar :title)
                             "Unnamed Calendar"))
                 (make-string
                  (+ 3 (length
                        (or (plist-get calendar :title)
                            "Unnamed Calendar")))
                  ?-)
                 "\n"
                 (format "  Editable: %s\n"
                         (if (plist-get calendar :editable)
                             "yes"
                           "no"))
                 (format "  Default:  %s\n"
                         (if (plist-member calendar :default)
                             (if (plist-get calendar :default)
                                 "yes"
                               "no")
                           "no"))
                 (format "  Colour:   %s\n"
                         (or (plist-get calendar :color)
                             "unspecified"))
                 (format "  ID:       %s\n\n"
                         (or (plist-get calendar :id)
                             "unspecified"))))

        (goto-char (point-min))
        (special-mode))

      (display-buffer (current-buffer)))))

(provide 'calendar-functions)
;;; calendar-functions.el ends here.

;; Local Variables:
;; truncate-lines: t
;; End:

;; This is a test of truncate lines to see if it behaves and stuff. I want it to do its thing, so that local variables can be cool.
