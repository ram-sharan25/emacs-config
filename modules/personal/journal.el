;;; journal.el --- The journal day and the Journal habit's word count -*- lexical-binding: t; -*-

;; A journal day starts at `my/journal-day-start-hour' (4 am), not at
;; midnight: an entry written at 00:30 belongs to the evening before.  The
;; capture `C-c c j' files under that day's "* YYYY-MM-DD Day" heading, and
;; each entry's words are logged on the Journal habit for that day: the first
;; entry marks the habit done (its SCHEDULED moves on), later ones add their
;; words with `my/habit-add', so the habit shows the day's total.
;;
;; Loads in `emacs -Q' with org, org-habit and habits.el, so the server's
;; bridge can log phone entries the same way.

(require 'org)
(require 'habits)

(defvar my/journal-day-start-hour 4
  "Hour at which a new journal day starts.")

(defconst my/journal-habit-id "444F6DF4-0310-4F5A-BDA0-CC31AD29A7C9"
  "ID of the Journal habit in `my/rituals-file'.")

(defun my/journal-day (&optional time)
  "A time on the journal day holding TIME (default now)."
  (time-subtract (or time (current-time)) (* my/journal-day-start-hour 3600)))

(defun my/journal-event-time (&optional time)
  "TIME, or 23:59 of the journal day when TIME is before the day starts."
  (let ((time (or time (current-time))))
    (if (>= (nth 2 (decode-time time)) my/journal-day-start-hour)
        time
      (let ((d (decode-time (my/journal-day time))))
        (encode-time 0 59 23 (nth 3 d) (nth 4 d) (nth 5 d))))))

(defun journal--ensure-daily-heading ()
  "Go to the end of the journal day's \"* YYYY-MM-DD Day\" heading, creating it."
  (goto-char (point-min))
  (let ((heading (format-time-string "%Y-%m-%d %A" (my/journal-day))))
    (unless (re-search-forward (format "^\\* %s$" (regexp-quote heading)) nil t)
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert (format "\n* %s\n" heading)))
    (end-of-line)))

(defun my/journal-count-words (text)
  "Words written in TEXT, not counting headings, drawers or the \"- src:\" line."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (while (re-search-forward
            "^[ \t]*:[A-Za-z_-]+:[ \t]*\n\\(?:.*\n\\)*?[ \t]*:END:[ \t]*$" nil t)
      (replace-match ""))
    (goto-char (point-min))
    (while (re-search-forward "^\\(?:\\*+ .*\\|[ \t]*- src: .*\\)$" nil t)
      (replace-match ""))
    (count-words (point-min) (point-max))))

(defun my/journal-log-words (words &optional time)
  "Credit WORDS to the Journal habit on the journal day holding TIME.
The day's first entry marks the habit done, moving its SCHEDULED to the
next journal day; later entries add their words to the same day."
  (when (> words 0)
    (let* ((time (or time (current-time)))
           (day (my/journal-day time))
           (my/habit-event-time (my/journal-event-time time))
           (value (number-to-string words))
           (done (seq-find (lambda (e) (and (equal (plist-get e :id) my/journal-habit-id)
                                            (equal (plist-get e :kind) "done")))
                           (my/habit-events-between day day))))
      (with-current-buffer (find-file-noselect my/rituals-file)
        (org-with-wide-buffer
         (goto-char (or (org-find-entry-with-id my/journal-habit-id)
                        (user-error "Journal habit %s not found in %s"
                                    my/journal-habit-id my/rituals-file)))
         (if done
             (my/habit-add (my/habit--def-here) value)
           ;; `org-today' decides where a .+1d repeater goes
           (let ((my/habit-value value)
                 (org-extend-today-until my/journal-day-start-hour))
             (org-todo "DONE"))
           (save-buffer)))))))

;;;; The C-c c j capture

(defvar my/journal--capture-words 0
  "Words of the entry being captured, counted before finalizing.")

(defun my/journal-capture-count ()
  "Note the words of the entry being captured (:prepare-finalize).
The buffer is still narrowed to the entry here."
  (setq my/journal--capture-words
        (my/journal-count-words (buffer-substring-no-properties (point-min) (point-max)))))

(defun my/journal-capture-log ()
  "Log the captured entry's words on the Journal habit (:after-finalize)."
  (let ((words my/journal--capture-words))
    (setq my/journal--capture-words 0)
    (unless (or org-note-abort (= words 0))
      (condition-case err
          (progn (my/journal-log-words words)
                 (message "Journal: %d words logged on the habit" words))
        (error (message "Journal: words not logged: %s" (error-message-string err)))))))

(provide 'journal)
;;; journal.el ends here
