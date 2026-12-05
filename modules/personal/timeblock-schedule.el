;;; timeblock-schedule.el --- One-prompt times for the timeblock grid -*- lexical-binding: t; -*-

;; s in the timeblock grid and list asks once for a time and takes what
;; you would write by hand: "10-11", "10:30+45m", "2pm-3:30pm", "1000".
;; It replaces org-timeblock's s, which first asks time[s]tamp,
;; time[r]ange or other [d]ay and then reads strict HHMM digits, beeping
;; on ":" or "-".  The entry keeps its date; a start time alone keeps the
;; current length.  The writing is org-timeblock's own
;; `org-timeblock--schedule', so repeaters and warnings survive.  To move
;; a task to another day, or to reschedule marked blocks, use the old
;; command, M-x org-timeblock-schedule.

;;; Code:

(require 'org)
(require 'org-element)

(declare-function org-timeblock-selected-block-marker "org-timeblock")
(declare-function org-timeblock-redraw-buffers "org-timeblock")
(declare-function org-timeblock--daterangep "org-timeblock")
(declare-function org-timeblock--schedule "org-timeblock")
(declare-function org-timeblock-timestamp-to-time "org-timeblock")
(declare-function org-timeblock-time-diff "org-timeblock")
(declare-function org-timeblock-time-apply "org-timeblock")
(declare-function org-timeblock-time-inc "org-timeblock")
(defvar org-timeblock-mode-map)
(defvar org-timeblock-list-mode-map)

(defun rsr/timeblock--parse-clock (s)
  "Return clock time S (\"10\", \"9:30\", \"930\", \"2pm\") as minutes, else nil."
  (let ((case-fold-search t))
    (when (string-match "\\`\\([0-9]\\{1,2\\}\\)\\(?::?\\([0-9]\\{2\\}\\)\\)?\\([ap]m\\)?\\'" s)
      (let ((h (string-to-number (match-string 1 s)))
            (m (if (match-string 2 s) (string-to-number (match-string 2 s)) 0))
            (ampm (and (match-string 3 s) (downcase (match-string 3 s)))))
        (when (and (< m 60) (if ampm (<= 1 h 12) (<= h 23)))
          (when ampm
            (setq h (+ (% h 12) (if (string= ampm "pm") 12 0))))
          (+ (* h 60) m))))))

(defun rsr/timeblock--parse-duration (s)
  "Return duration S (\"1h\", \"1h30\", \"90m\", \"90\", \"1:30\") as minutes, else nil."
  (cond ((string-match "\\`\\([0-9]+\\):\\([0-5][0-9]\\)\\'" s)
         (+ (* 60 (string-to-number (match-string 1 s)))
            (string-to-number (match-string 2 s))))
        ((string-match "\\`\\(?:\\([0-9]+\\)h\\)?\\(?:\\([0-9]+\\)m?\\)?\\'" s)
         (when (or (match-string 1 s) (match-string 2 s))
           (+ (* 60 (string-to-number (or (match-string 1 s) "0")))
              (string-to-number (or (match-string 2 s) "0")))))))

(defun rsr/timeblock-parse-time-input (input)
  "Parse INPUT into (START . END) in minutes after midnight.
INPUT is START, START-END or START+DURATION.  END is nil for START
alone.  An END earlier than START and before noon is read as pm, so
\"11-1\" is 11:00-13:00.  Signal a `user-error' when INPUT is invalid."
  (let* ((input (replace-regexp-in-string "[ \t]+" "" input))
         (parts (if (string-match "\\`\\([^-+]+\\)\\([-+]\\)\\(.+\\)\\'" input)
                    (list (match-string 1 input) (match-string 2 input)
                          (match-string 3 input))
                  (list input)))
         (start (rsr/timeblock--parse-clock (nth 0 parts)))
         (end (pcase (nth 1 parts)
                ("-" (rsr/timeblock--parse-clock (nth 2 parts)))
                ("+" (let ((dur (rsr/timeblock--parse-duration (nth 2 parts))))
                       (and dur start (> dur 0) (+ start dur)))))))
    (unless (and start (or (null (nth 1 parts)) end))
      (user-error "Can't read %S; try 10-11, 10:30+45m or 2pm" input))
    (when (and end (<= end start) (< end (* 12 60)))
      (setq end (+ end (* 12 60))))
    (when (and end (or (<= end start) (> end (* 24 60))))
      (user-error "End time must be after the start, on the same day"))
    (cons start end)))

(defun rsr/timeblock-schedule ()
  "Set the time of the selected block or list entry from one prompt.
Keep the entry's date.  A start time alone keeps the current length."
  (interactive)
  (let ((marker (if (derived-mode-p 'org-timeblock-list-mode)
                    (get-text-property (line-beginning-position) 'marker)
                  (org-timeblock-selected-block-marker))))
    (unless (and marker (marker-buffer marker))
      (user-error "No task selected"))
    (org-with-point-at marker
      (let ((timestamp (org-element-timestamp-parser)))
        (when (or (null timestamp) (org-timeblock--daterangep timestamp))
          (user-error "Can't set a time on this entry's timestamp"))
        (let* ((date (org-timeblock-timestamp-to-time timestamp))
               (old-end (org-timeblock-timestamp-to-time timestamp t))
               (old-length (and old-end (org-element-property :hour-start timestamp)
                                (org-timeblock-time-diff old-end date)))
               (range (rsr/timeblock-parse-time-input
                       (read-string
                        (format "Time on %s (10-11, 10:30+45m, 2pm): "
                                (format-time-string "%a %d %b" (encode-time date))))))
               (at (lambda (minutes)
                     (org-timeblock-time-apply date :hour (/ minutes 60)
                                               :minute (% minutes 60))))
               (start (funcall at (car range)))
               (end (cond ((cdr range) (funcall at (cdr range)))
                          (old-length (org-timeblock-time-inc
                                       'minute old-length start)))))
          (org-timeblock--schedule start end))))
    (org-timeblock-redraw-buffers)))

(with-eval-after-load 'org-timeblock
  (keymap-set org-timeblock-mode-map "s" #'rsr/timeblock-schedule)
  (keymap-set org-timeblock-list-mode-map "s" #'rsr/timeblock-schedule))

(provide 'timeblock-schedule)
;;; timeblock-schedule.el ends here
