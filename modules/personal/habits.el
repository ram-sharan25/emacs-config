;;; habits.el --- Habit events, measurements and the day snapshot -*- lexical-binding: t; -*-

;; Design D18 (Brain notes-structure findings): habits are defined in
;; gtd/rituals.org, every habit event is one line in gtd/habits-log-<year>.org,
;; and the day snapshot is computed from those lines plus the clock.
;;
;;   **** HH:MM done|skip|note [[id:ID][Title]] [H:MM] [toggl:ID] [=value unit]
;;   notes for the event on the lines under it
;;
;; What lives here:
;;  - `my/habit--log-state-change' writes a done or skip line when a habit in
;;    rituals.org is marked done (any done keyword).  Duration and Toggl id
;;    come from the clock that `org-clock-out-when-done' just closed; that
;;    CLOCK line is then moved out of rituals.org, the event carries it.
;;  - `my/habit-skip' marks the habit done for the day without a done event.
;;  - `my/habit-note' appends the day's note event.
;;  - The day agenda is the snapshot: log mode is on by default and shows
;;    the habit events from the log like closed tasks.
;;  - The day agenda hides every tag but a sitting's `deep', so a clocked
;;    line reads "Clocked: (1:30) Heading :deep:" for a deep sitting.
;;  - `my/habits-log-merge-conflicts' folds Syncthing .sync-conflict-* copies
;;    of a log file back into it, line-identity union per day.
;;
;; HABIT_TRACK says what a habit's events record:
;;   tick    done or not done
;;   timed   done; the clock gives its duration
;;   amount  a number on each done event (=24 pages=), summed per day.
;;           HABIT_TARGET "20 pages" is the least for a done day,
;;           HABIT_LIMIT "2 cups" the most; a habit may have both.
;;   avoid   done means a clean day (no sugar); not marking it is a slip
;;   metric  a number with no goal (weight, mood); HABIT_UNIT names the unit
;;           and the day is never missed
;;   clock   counted from CLOCK lines under headings tagged HABIT_CLOCK_TAG
;;           (deep work); nothing is logged, HABIT_TARGET counts sittings
;; HABIT_PERIOD week|month makes TARGET and LIMIT count over the calendar
;; week (Monday to Sunday) or month instead of the day (coffee at most 1 a
;; week).  Such a habit needs no SCHEDULED: log each one with `my/habit-add'.
;; An amount event without a value counts as 1 when the habit has no unit.
;; HABIT_SUM_OF "ID ID" also counts the done events of those habits, so a
;; weekly distance can add up the short and the long runs.
;; HABIT_FREQ n/1 asks for n done events a day (medicine 2/1); the extra
;; ones come from `my/habit-add', which logs without advancing the repeater.
;; HABIT_WEEK last|not-last narrows HABIT_DAYS to the month's last such
;; weekday or to the others (monthly review on the last Sunday, weekly
;; review on the rest).  When Org repeats a habit with HABIT_DAYS, its
;; SCHEDULED moves on to the next day it is due.
;; HABIT_PAUSED "2026-12-20..2027-01-05" pauses a habit over those days
;; (several ranges separated by spaces; "2026-12-20.." stays open until
;; you end it).  A due day in a pause counts as skip, neither done nor
;; missed, and the agenda hides the habit while today is paused.  Add
;; ranges rather than replacing old ones: the old ones keep past days
;; skipped.  `my/habits-pause' adds a range to one habit or to all of them
;; (travel, illness); `my/habits-today' shows each habit's day status.

(require 'org)
(require 'org-clock)
(require 'org-element)
(require 'cl-lib)
(require 'subr-x)
(require 'paths)

;;;; Settings

(defvar my/habits-log-dir my/gtd-dir
  "Directory holding habits-log-<year>.org.")

(defvar my/habit-move-clock-to-log t
  "When non-nil, the CLOCK line of a finished habit leaves rituals.org.
The event line in the log carries its duration and Toggl id instead, so
rituals.org does not grow by one line per habit per day.")

(defvar my/habit-measure-files-function
  (lambda () (seq-filter #'file-regular-p (org-agenda-files)))
  "Function returning the files whose CLOCK lines feed tag measurements.")

;; The log holds the history now, so org need not add a
;; `- State "DONE" from "TODO"' line to rituals.org at every repeat.
(setq org-log-repeat nil)

(defconst my/habit-event-re
  (concat "^\\*\\*\\*\\* \\([0-9][0-9]:[0-9][0-9]\\) \\(done\\|skip\\|note\\)"
          "\\(?: \\[\\[id:\\([^]]+\\)\\]\\[\\([^]]*\\)\\]\\]\\)?\\(.*\\)$")
  "Groups: 1 time, 2 kind, 3 habit id, 4 title, 5 rest of line.")

(defconst my/habit-day-re "^\\*\\*\\* \\([0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]\\)"
  "Day heading in the log; group 1 is the ISO date.")

;;;; Time helpers

(defun my/habit--day-start (time)
  "Midnight at the start of the day holding TIME."
  (let ((d (decode-time time)))
    (encode-time 0 0 0 (nth 3 d) (nth 4 d) (nth 5 d))))

(defun my/habit--iso (time) (format-time-string "%Y-%m-%d" time))

(defun my/habit--minutes-string (minutes)
  (format "%d:%02d" (/ minutes 60) (% minutes 60)))

(defun my/habit--parse-hhmm (s)
  "Minutes since midnight for S like \"09:30\"."
  (when (and s (string-match "\\`\\([0-9]+\\):\\([0-9][0-9]\\)\\'" s))
    (+ (* 60 (string-to-number (match-string 1 s)))
       (string-to-number (match-string 2 s)))))

;;;; The log file

(defun my/habits-log-file (&optional time)
  "Path of the log file for the year of TIME (default now)."
  (expand-file-name (format-time-string "habits-log-%Y.org" time)
                    my/habits-log-dir))

(defun my/habit--log-buffer (time)
  "Buffer of the log file for TIME, created with its header if missing."
  (let* ((file (my/habits-log-file time))
         (new (not (file-exists-p file)))
         (buf (find-file-noselect file)))
    (when new
      (with-current-buffer buf
        (insert (format-time-string "#+TITLE: Habits log %Y\n" time)
                "#+STARTUP: overview\n"
                "# One line per habit event: HH:MM done|skip|note [[id:HABIT][Title]] [duration] [toggl:ID] [=value unit]\n"
                "# Notes for an event go on the lines under it. Not an agenda file. See design D18.\n\n"
                (format-time-string "* %Y\n" time))
        (save-buffer)))
    buf))

(defun my/habit--goto-or-insert-heading (level prefix text bound)
  "Find heading of LEVEL whose title starts with PREFIX before BOUND, or insert TEXT.
Point ends on the heading line.  New headings go before the first sibling
that sorts after PREFIX, so the datetree stays in order."
  (let* ((stars (make-string level ?*))
         (re (concat "^" (regexp-quote stars) " \\(.*\\)$"))
         (found nil) (insert-at nil))
    (save-excursion
      (while (and (not found) (re-search-forward re bound t))
        (let ((title (match-string 1)))
          (cond ((string-prefix-p prefix title)
                 (setq found (line-beginning-position)))
                ((and (not insert-at) (string> title prefix))
                 (setq insert-at (line-beginning-position)))))))
    (cond (found (goto-char found))
          (t (goto-char (or insert-at bound))
             (unless (bolp) (insert "\n"))
             (insert stars " " text "\n")
             (forward-line -1)))))

(defun my/habit--goto-day (time)
  "In the current log buffer, go to the day heading for TIME, creating it.
Returns the end position of the day's subtree."
  (widen)
  (goto-char (point-min))
  (let* ((year (format-time-string "%Y" time))
         (month (format-time-string "%Y-%m" time))
         (day (my/habit--iso time)))
    (my/habit--goto-or-insert-heading 1 year year (point-max))
    (let ((year-end (save-excursion (org-end-of-subtree t t) (point))))
      (forward-line 1)
      (my/habit--goto-or-insert-heading
       2 month (format-time-string "%Y-%m %B" time) year-end))
    (let ((month-end (save-excursion (org-end-of-subtree t t) (point))))
      (forward-line 1)
      (my/habit--goto-or-insert-heading
       3 day (format-time-string "%Y-%m-%d %A" time) month-end))
    (save-excursion (org-end-of-subtree t t) (point))))

(defun my/habit--day-has-line-p (line day-end)
  "Non-nil if LINE already appears before DAY-END (from point)."
  (save-excursion
    (let ((case-fold-search nil))
      (re-search-forward (concat "^" (regexp-quote line) "$") day-end t))))

(defun my/habit--sort-day-events ()
  "Sort the event blocks of the day at point by their HH:MM.  Point on day heading."
  (let* ((end (save-excursion (org-end-of-subtree t t) (point-marker)))
         (start (progn (forward-line 1) (point)))
         (text (buffer-substring start end))
         (blocks nil) (cur nil))
    (dolist (l (split-string text "\n"))
      (if (string-match-p "\\`\\*\\*\\*\\* " l)
          (progn (when cur (push (nreverse cur) blocks)) (setq cur (list l)))
        (when cur (push l cur))))
    (when cur (push (nreverse cur) blocks))
    (setq blocks (nreverse blocks))
    (let ((sorted (cl-stable-sort
                   (mapcar (lambda (b)
                             (let ((lines (seq-remove #'string-empty-p b)))
                               (cons (if (string-match "\\`\\*\\*\\*\\* \\([0-9:]+\\)" (car b))
                                         (match-string 1 (car b))
                                       "99:99")
                                     lines)))
                           blocks)
                   #'string< :key #'car)))
      (delete-region start end)
      (goto-char start)
      (dolist (b sorted)
        (insert (string-join (cdr b) "\n") "\n"))
      (set-marker end nil))))

(defvar my/habit--repeat-ok nil
  "Non-nil lets an event repeat an identical line of the same day.
`my/habit-add' binds it: two glasses in the same minute are two events.")

(defun my/habit-append-event (time kind &optional id title duration toggl-id value notes)
  "Append one event line to the log for TIME.
KIND is \"done\", \"skip\" or \"note\".  DURATION is minutes.  VALUE is a
string such as \"12.3 km\".  NOTES is a string placed on the lines below.
Returns the line, or nil when the identical line was already there."
  (let* ((line (concat (format "**** %s %s" (format-time-string "%H:%M" time) kind)
                       (when id (format " [[id:%s][%s]]" id (or title "")))
                       (when (and duration (> duration 0))
                         (concat " " (my/habit--minutes-string duration)))
                       (when toggl-id (format " toggl:%s" toggl-id))
                       (when (and value (not (string-empty-p value)))
                         (concat " =" value "="))))
         (buf (my/habit--log-buffer time)))
    (with-current-buffer buf
      (save-excursion
        (let ((day-end (my/habit--goto-day time)))
          (if (and (not (equal kind "note")) (not my/habit--repeat-ok)
                   (my/habit--day-has-line-p line day-end))
              (progn (message "Habit log already has: %s" line) nil)
            (goto-char day-end)
            (unless (bolp) (insert "\n"))
            (insert line "\n")
            (when (and notes (not (string-empty-p (string-trim notes))))
              (insert (string-trim notes) "\n"))
            (save-buffer)
            line))))))

;;;; Reading the log

(defun my/habit--events-in-buffer (from to)
  "Events in the current log buffer with dates in [FROM, TO] (ISO strings).
Each is a plist (:date :time :kind :id :title :rest :notes)."
  (let ((events nil) (day nil))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^\\*\\*\\*\\*? " nil t)
        (beginning-of-line)
        (cond
         ((looking-at my/habit-day-re)
          (setq day (match-string-no-properties 1))
          (forward-line 1))
         ((and day (not (string< day from)) (not (string< to day))
               (looking-at my/habit-event-re))
          (let ((ev (list :date day
                          :marker (copy-marker (line-beginning-position))
                          :time (match-string-no-properties 1)
                          :kind (match-string-no-properties 2)
                          :id (match-string-no-properties 3)
                          :title (match-string-no-properties 4)
                          :rest (string-trim (match-string-no-properties 5))))
                (notes nil))
            (forward-line 1)
            (while (and (not (eobp)) (not (looking-at "^\\*")))
              (push (buffer-substring-no-properties (line-beginning-position)
                                                    (line-end-position))
                    notes)
              (forward-line 1))
            (push (plist-put ev :notes (string-join (nreverse notes) "\n")) events)))
         (t (forward-line 1)))))
    (nreverse events)))

(defvar my/habit--events-pool nil
  "When non-nil, (FROM TO . EVENTS): every event of those days, already read.
`my/habit-events-between' answers from it for any range inside FROM..TO, so
one summary reads the log and the clock lines once, not once per habit.")

(defun my/habit--pool (from-time to-time)
  "A value for `my/habit--events-pool' covering FROM-TIME to TO-TIME.
It starts early enough for the week and month totals of FROM-TIME."
  (let* ((from (car (sort (list (my/habit--iso from-time)
                                (car (my/habit--period-bounds '(:period "week") from-time))
                                (car (my/habit--period-bounds '(:period "month") from-time)))
                          #'string<)))
         (to (my/habit--iso to-time)))
    (cons from (cons to (my/habit--read-events from to)))))

(defun my/habit-events-between (from-time to-time)
  "Events in the log between FROM-TIME and TO-TIME (inclusive days)."
  (let ((from (my/habit--iso from-time))
        (to (my/habit--iso to-time))
        (pool my/habit--events-pool))
    (if (and pool (not (string< from (car pool))) (not (string< (cadr pool) to)))
        (seq-filter (lambda (e) (let ((d (plist-get e :date)))
                                  (and (not (string< d from)) (not (string< to d)))))
                    (cddr pool))
      (my/habit--read-events from to))))

(defun my/habit--read-events (from to)
  "Events from the log files and the clock for ISO days FROM..TO."
  (let* ((years (number-sequence (string-to-number (substring from 0 4))
                                 (string-to-number (substring to 0 4))))
         (events nil))
    (dolist (y years)
      (let ((file (expand-file-name (format "habits-log-%d.org" y) my/habits-log-dir)))
        (when (file-exists-p file)
          (with-current-buffer (find-file-noselect file)
            (setq events (append events (my/habit--events-in-buffer from to)))))))
    (append events (my/habit--clock-events from to))))

;;;; Habits counted from the clock

;; HABIT_TRACK clock with HABIT_CLOCK_TAG deep: every closed CLOCK line under
;; a heading carrying that tag (inherited tags count) is a done event of the
;; habit, made up when the log is read and never written.  Its line rest is
;; the clocked duration, so a unit-less HABIT_TARGET counts sittings.

(defun my/habit--clock-events (from to)
  "Made-up done events for clock habits, from CLOCK lines dated FROM..TO (ISO)."
  (let ((defs (and (file-exists-p my/rituals-file)
                   (seq-filter (lambda (d) (and (equal (plist-get d :track) "clock")
                                                (plist-get d :clock-tag)))
                               (my/habit--definitions))))
        (events nil))
    (when defs
      (dolist (file (funcall my/habit-measure-files-function))
        (with-current-buffer (find-file-noselect file)
          (org-with-wide-buffer
           (goto-char (point-min))
           (while (re-search-forward
                   (concat "^[ \t]*CLOCK: \\[\\([0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]\\)"
                           " [^] 0-9]* *\\([0-9][0-9]:[0-9][0-9]\\)\\]--\\[[^]]*\\]"
                           " => +\\([0-9]+:[0-9][0-9]\\)")
                   nil t)
             (let ((date (match-string-no-properties 1))
                   (time (match-string-no-properties 2))
                   (dur (match-string-no-properties 3)))
               (when (and (not (string< date from)) (not (string< to date)))
                 (let ((tags (save-excursion
                               (ignore-errors (org-back-to-heading t) (org-get-tags))))
                       (heading (save-excursion
                                  (ignore-errors (org-back-to-heading t)
                                                 (org-get-heading t t t t)))))
                   (dolist (def defs)
                     (when (member (plist-get def :clock-tag) tags)
                       (push (list :date date :time time :kind "done" :auto t
                                   :id (plist-get def :id)
                                   :title (plist-get def :title)
                                   :rest dur :notes (or heading ""))
                             events)))))))))))
    (sort events (lambda (a b) (string< (concat (plist-get a :date) (plist-get a :time))
                                        (concat (plist-get b :date) (plist-get b :time)))))))

(defun my/habit--event-duration (ev)
  "Minutes recorded on EV's line, or nil."
  (let ((rest (plist-get ev :rest)))
    (when (string-match "\\(?:\\`\\| \\)\\([0-9]+\\):\\([0-9][0-9]\\)\\(?: \\|\\'\\)" rest)
      (+ (* 60 (string-to-number (match-string 1 rest)))
         (string-to-number (match-string 2 rest))))))

;;;; Definitions in rituals.org

(defun my/habit--def-here ()
  "The habit definition of the entry at point, as a plist."
  (list :id (org-entry-get nil "ID")
        :title (org-get-heading t t t t)
        :state (org-get-todo-state)
        :role (org-entry-get nil "HABIT_ROLE")
        :track (org-entry-get nil "HABIT_TRACK")
        :window (org-entry-get nil "HABIT_WINDOW")
        :freq (org-entry-get nil "HABIT_FREQ")
        :days (org-entry-get nil "HABIT_DAYS")
        :week (org-entry-get nil "HABIT_WEEK")
        :end (org-entry-get nil "HABIT_END")
        :target (org-entry-get nil "HABIT_TARGET")
        :limit (org-entry-get nil "HABIT_LIMIT")
        :unit (org-entry-get nil "HABIT_UNIT")
        :scheduled (org-entry-get nil "SCHEDULED")
        :created (org-entry-get nil "CREATED")
        :period (org-entry-get nil "HABIT_PERIOD")
        :sum-of (org-entry-get nil "HABIT_SUM_OF")
        :clock-tag (org-entry-get nil "HABIT_CLOCK_TAG")
        :paused (org-entry-get nil "HABIT_PAUSED")))

(defun my/habit--definitions ()
  "Habits defined in `my/rituals-file', newest file contents, as plists."
  (with-current-buffer (find-file-noselect my/rituals-file)
    (org-with-wide-buffer
     (org-map-entries #'my/habit--def-here "STYLE=\"habit\"" 'file))))

(defun my/habit--live-definitions (date-iso)
  "Definitions not retired on DATE-ISO and not in a cancelled state."
  (seq-filter (lambda (d)
                (and (my/habit--active-p d date-iso)
                     (not (member (plist-get d :state) '("CANCELED" "CANCELLED")))))
              (my/habit--definitions)))

(defun my/habit--measures ()
  "Measurement rows under \"* Measurements\" in `my/rituals-file'."
  (with-current-buffer (find-file-noselect my/rituals-file)
    (org-with-wide-buffer
     (org-map-entries
      (lambda ()
        (list :title (org-get-heading t t t t)
              :measure (org-entry-get nil "MEASURE")
              :floor (org-entry-get nil "FLOOR")))
      "MEASURE={.}" 'file))))

(defun my/habit--paused-p (paused date-iso)
  "Non-nil if HABIT_PAUSED value PAUSED covers DATE-ISO.
PAUSED holds ranges FROM..TO separated by spaces; a range without TO
has no end."
  (and paused
       (seq-find (lambda (range)
                   (and (string-match "\\`<?\\([0-9-]\\{10\\}\\)[^.]*\\.\\.<?\\([0-9-]\\{10\\}\\)?"
                                      range)
                        (not (string< date-iso (match-string 1 range)))
                        (or (null (match-string 2 range))
                            (not (string< (match-string 2 range) date-iso)))))
                 (split-string paused))))

(defun my/habit-agenda-skip-paused ()
  "Skip a habit whose HABIT_PAUSED covers today, for agenda skip functions."
  (when (my/habit--paused-p (org-entry-get nil "HABIT_PAUSED") (my/habit--iso nil))
    (or (outline-next-heading) (point-max))))

(defun my/habit--active-p (def date-iso)
  "Non-nil if DEF was not retired on or before DATE-ISO.
A habit created after DATE-ISO, or created that day after its window
closed, is not active yet either."
  (let ((end (plist-get def :end))
        (created (plist-get def :created))
        (win-end (and (plist-get def :window)
                      (string-match "-\\([0-9:]+\\)" (plist-get def :window))
                      (match-string 1 (plist-get def :window)))))
    (and (or (null end)
             (and (string-match "[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]" end)
                  (string< date-iso (match-string 0 end))))
         (or (null created)
             (not (string-match "\\([0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]\\)[^]0-9]*\\([0-9:]*\\)" created))
             (let ((cday (match-string 1 created))
                   (ctime (match-string 2 created)))
               (cond ((string< date-iso cday) nil)
                     ((string< cday date-iso) t)
                     ;; created on DATE-ISO: active unless its window had closed
                     (t (not (and win-end (not (string-empty-p ctime))
                                  (> (my/habit--parse-hhmm win-end) 180)
                                  (string< win-end ctime))))))))))

(defun my/habit--week-p (def time)
  "Non-nil when the day of TIME fits DEF's HABIT_WEEK (last, not-last, or none)."
  (let* ((d (decode-time time))
         (last (> (+ (nth 3 d) 7) (date-days-in-month (nth 5 d) (nth 4 d)))))
    (pcase (plist-get def :week)
      ("last" last)
      ("not-last" (not last))
      (_ t))))

(defun my/habit--due-p (def time)
  "Non-nil when DEF is expected on the day of TIME.
Daily habits are due every day, habits with HABIT_DAYS on those weekdays.
Weekly and monthly habits without fixed days return `window'."
  (let* ((days (plist-get def :days))
         (freq (or (plist-get def :freq) "1/1"))
         (period (if (string-match "/\\([0-9]+\\)" freq)
                     (string-to-number (match-string 1 freq))
                   1)))
    (cond (days (and (member (format-time-string "%a" time) (split-string days))
                     (my/habit--week-p def time)
                     t))
          ((plist-get def :period) 'window)
          ((= period 1) t)
          (t 'window))))

(defun my/habit--period-bounds (def time)
  "Start and end (ISO strings) of DEF's HABIT_PERIOD holding TIME, or nil.
A week runs Monday to Sunday, a month is the calendar month."
  (let ((d (decode-time time)))
    (pcase (plist-get def :period)
      ("week" (let* ((back (mod (+ (nth 6 d) 6) 7))
                     (mon (time-subtract (my/habit--day-start time) (* back 86400))))
                (cons (my/habit--iso mon)
                      (my/habit--iso (time-add mon (* 6.5 86400))))))
      ("month" (cons (format "%04d-%02d-01" (nth 5 d) (nth 4 d))
                     (format "%04d-%02d-%02d" (nth 5 d) (nth 4 d)
                             (date-days-in-month (nth 5 d) (nth 4 d))))))))

(defun my/habit--period-total (def time)
  "Sum of DEF's values from the start of its period through the day of TIME."
  (let ((bounds (my/habit--period-bounds def time)))
    (my/habit--day-total
     def (my/habit-events-between (org-time-string-to-time (car bounds)) time))))

(defun my/habit--period-range (def time)
  "Start and end times of DEF's current period around TIME: week or month."
  (let* ((freq (or (plist-get def :freq) "1/1"))
         (period (if (string-match "/\\([0-9]+\\)" freq)
                     (string-to-number (match-string 1 freq))
                   1))
         (d (decode-time time)))
    (cond ((>= period 28)
           (cons (encode-time 0 0 0 1 (nth 4 d) (nth 5 d))
                 (time-subtract (encode-time 0 0 0 1 (1+ (nth 4 d)) (nth 5 d)) 86400)))
          (t (let* ((dow (nth 6 d))                ; 0 Sunday
                    (back (mod (+ dow 6) 7))        ; days since Monday
                    (mon (time-subtract (my/habit--day-start time) (* back 86400))))
               (cons mon (time-add mon (* 6 86400))))))))

;;;; Values: amounts and metrics

(defvar my/habit-value nil
  "Value for the next done event, such as \"24 pages\", instead of asking.
The phone bridge binds it around `org-todo', since it never prompts.")

(defvar my/habit-event-time nil
  "Time for the next event line instead of now.
journal.el binds it so a journal written after midnight counts for the
evening before.")

(defvar my/habit-ask-value t
  "When non-nil, marking an amount or metric habit done asks for its value.
Never asked in a daemon or in batch: the server's bridge cannot answer.")

(defun my/habit--quantity (s)
  "(NUMBER . UNIT) from S like \"20 pages\" or \"2.5\", or nil."
  (when (and s (string-match
                "\\`[ \t]*\\(-?[0-9]+\\(?:\\.[0-9]+\\)?\\)[ \t]*\\(.*?\\)[ \t]*\\'" s))
    (cons (string-to-number (match-string 1 s)) (match-string 2 s))))

(defun my/habit--event-value (ev)
  "Number recorded as =N unit= on EV's line, or nil."
  (let ((rest (or (plist-get ev :rest) "")))
    (when (string-match "=\\([^=]+\\)=" rest)
      (car (my/habit--quantity (match-string 1 rest))))))

(defun my/habit--unit (def)
  "Unit of DEF's values, from HABIT_UNIT, HABIT_TARGET or HABIT_LIMIT."
  (or (plist-get def :unit)
      (cdr (my/habit--quantity (plist-get def :target)))
      (cdr (my/habit--quantity (plist-get def :limit)))
      ""))

(defun my/habit--wants-value-p (def)
  (member (plist-get def :track) '("amount" "metric")))

(defun my/habit--per-day (def)
  "Done events DEF asks for in one day: n of HABIT_FREQ n/1, else 1."
  (let ((freq (or (plist-get def :freq) "1/1")))
    (if (string-match "\\`\\([0-9]+\\)/1\\'" freq)
        (max 1 (string-to-number (match-string 1 freq)))
      1)))

(defun my/habit--normalize-value (def s)
  "S with DEF's unit added when S is a bare number; nil when S is empty."
  (let ((s (string-trim (or s ""))))
    (cond ((string-empty-p s) nil)
          ((and (string-match-p "\\`-?[0-9.]+\\'" s)
                (not (string-empty-p (my/habit--unit def))))
           (concat s " " (my/habit--unit def)))
          (t s))))

(defun my/habit--read-value (def)
  "Ask for DEF's value, or nil when asking is off or impossible."
  (when (and my/habit-ask-value (not noninteractive) (not (daemonp)))
    (my/habit--normalize-value
     def (read-string (format "%s (%s, empty for none): "
                              (plist-get def :title)
                              (let ((u (my/habit--unit def)))
                                (if (string-empty-p u) "number" u)))))))

(defun my/habit--value-for (def)
  "The value for a done event of DEF: `my/habit-value', else asked."
  (when (my/habit--wants-value-p def)
    (if my/habit-value
        (my/habit--normalize-value def my/habit-value)
      (my/habit--read-value def))))

;;;; Capturing events from rituals.org

(defvar my/habit--skipping nil
  "Dynamically bound to t or a note string while `my/habit-skip' marks a habit.")

(defvar my/habit--last-toggl-id nil
  "Id of the Toggl entry stopped by the most recent clock-out.")

(defun my/habit--remember-toggl-id ()
  "Keep the Toggl entry id before `org-toggl-clock-out' clears it."
  (setq my/habit--last-toggl-id
        (and (boundp 'toggl-current-time-entry)
             (alist-get 'id toggl-current-time-entry))))

(add-hook 'org-clock-out-hook #'my/habit--remember-toggl-id -90)

(defun my/habit--in-rituals-p ()
  (and buffer-file-name
       (file-equal-p buffer-file-name my/rituals-file)))

(defun my/habit--take-recent-clock ()
  "Duration in minutes of a CLOCK line in this entry closed within 3 minutes.
With `my/habit-move-clock-to-log', that line is removed.  Returns nil when
there is no such clock."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (org-end-of-subtree t t) (point)))
          (now (float-time)) (found nil))
      (while (and (not found)
                  (re-search-forward org-clock-line-re end t))
        (let ((el (org-element-at-point)))
          (when (and (eq (org-element-type el) 'clock)
                     (eq (org-element-property :status el) 'closed))
            (let* ((ts (org-element-property :value el))
                   (end-time (org-timestamp-to-time ts t))
                   (dur (org-element-property :duration el)))
              (when (and end-time dur
                         (< (abs (- now (float-time end-time))) 180))
                (setq found (my/habit--parse-hhmm dur))
                (when my/habit-move-clock-to-log
                  (let ((b (line-beginning-position))
                        (e (progn (forward-line 1) (point))))
                    (delete-region b e))))))))
      found)))

(defun my/habit--log-state-change ()
  "On a done keyword for a habit in rituals.org, append its event line."
  (when (and (my/habit--in-rituals-p)
             (member org-state org-done-keywords)
             (equal (org-entry-get nil "STYLE") "habit"))
    (let* ((def (my/habit--def-here))
           (id (plist-get def :id))
           (title (plist-get def :title))
           (skip my/habit--skipping)
           (duration (unless skip (my/habit--take-recent-clock)))
           (toggl (and duration my/habit--last-toggl-id))
           (value (unless skip (my/habit--value-for def)))
           (line (my/habit-append-event (or my/habit-event-time (current-time))
                                        (if skip "skip" "done")
                                        id title duration toggl value
                                        (and (stringp skip) skip))))
      (setq my/habit--last-toggl-id nil)
      (when line (message "Habit log: %s" line)))))

(add-hook 'org-after-todo-state-change-hook #'my/habit--log-state-change 50)

;;;; Keeping SCHEDULED on the habit's days

;; A repeater can only add days, weeks or months, so a habit on set days
;; (HABIT_DAYS, maybe narrowed by HABIT_WEEK) drifts: ++1m from the last
;; Sunday of November lands on a Tuesday.  After Org repeats such a habit,
;; its SCHEDULED moves on to the next day the habit is due, keeping the time.

(defvar my/habit--scheduled-before-repeat nil
  "SCHEDULED time of the entry being marked done, before Org repeats it.")

(defun my/habit--remember-schedule ()
  "Note SCHEDULED when a done state is set.
Org's repeat calls `org-todo' again to go back to TODO; that second call
must not clear the note."
  (when (member org-state org-done-keywords)
    (setq my/habit--scheduled-before-repeat (org-get-scheduled-time (point)))))

(add-hook 'org-after-todo-state-change-hook #'my/habit--remember-schedule)

(defun my/habit--next-due-day (def after)
  "First day after the day of AFTER on which DEF is due, or nil within a year."
  (let ((day (my/habit--day-start after))
        (n 0)
        found)
    (while (and (not found) (< (cl-incf n) 400))
      (setq day (my/habit--day-start (time-add day (* 36 3600))))
      (when (eq (my/habit--due-p def day) t) (setq found day)))
    found))

(defun my/habit--align-schedule ()
  "Move a repeated habit's SCHEDULED to its next due day (HABIT_DAYS habits only)."
  (when (and (equal (org-entry-get nil "STYLE") "habit")
             (org-entry-get nil "HABIT_DAYS")
             (org-get-scheduled-time (point)))
    (let* ((old my/habit--scheduled-before-repeat)
           ;; done early: the next one comes after the day it was planned for
           (from (if (and old (time-less-p (current-time) old)) old (current-time)))
           (next (my/habit--next-due-day (my/habit--def-here) from))
           (delta (and next (- (time-to-days next)
                               (time-to-days (org-get-scheduled-time (point)))))))
      (setq my/habit--scheduled-before-repeat nil)
      (when (and delta (/= delta 0))
        (save-excursion
          (org-back-to-heading t)
          (re-search-forward org-scheduled-time-regexp (org-entry-end-position))
          (goto-char (match-beginning 1))
          (org-timestamp-change delta 'day))))))

(add-hook 'org-todo-repeat-hook #'my/habit--align-schedule)

(defun my/habit-skip (&optional note)
  "Mark the habit at point skipped today: a skip event, the repeater advances.
Works in an org buffer and in the agenda.  NOTE goes under the event line."
  (interactive (list (read-string "Skip, because (optional): ")))
  (let ((my/habit--skipping (if (and note (not (string-empty-p note))) note t)))
    (if (derived-mode-p 'org-agenda-mode)
        (org-agenda-todo "DONE")
      (org-todo "DONE"))))

(defun my/habit-note (text)
  "Append the day's note event to the log with TEXT under it."
  (interactive (list (read-string "What did today want that it did not get? ")))
  (my/habit-append-event (current-time) "note" nil nil nil nil nil text)
  (message "Day note logged."))

(defun my/habit--pick ()
  "The habit at point (Org entry or agenda line), else one chosen by title."
  (let ((m (cond ((derived-mode-p 'org-agenda-mode) (org-get-at-bol 'org-hd-marker))
                 ((derived-mode-p 'org-mode) (point-marker)))))
    (or (and m (marker-buffer m)
             (org-with-point-at m
               (unless (org-before-first-heading-p)
                 (org-back-to-heading t)
                 (and (equal (org-entry-get nil "STYLE") "habit")
                      (my/habit--def-here)))))
        (let* ((defs (my/habit--live-definitions (my/habit--iso nil)))
               (title (completing-read "Habit: "
                                       (mapcar (lambda (d) (plist-get d :title)) defs)
                                       nil t)))
          (seq-find (lambda (d) (equal (plist-get d :title) title)) defs)))))

(defun my/habit-add (def &optional value)
  "Log one more done event for habit DEF now, without advancing its repeater.
For a second dose, another glass of water, or pages read in two sittings.
Interactively DEF is the habit at point or one chosen by title, and VALUE
is asked for amount and metric habits."
  (interactive
   (let ((def (my/habit--pick)))
     (list def (my/habit--value-for def))))
  (let* ((my/habit--repeat-ok t)
         (line (my/habit-append-event (or my/habit-event-time (current-time)) "done"
                                     (plist-get def :id) (plist-get def :title)
                                     nil nil
                                     (my/habit--normalize-value def value))))
    (when line (message "Habit log: %s" line))
    line))

(defun my/habits-pause (from to &optional note habit)
  "Pause HABIT, or every live habit when nil, from FROM to TO (times).
HABIT is one definition or a list of them; interactively, pick one or
more titles separated by commas.
Adds the range FROM..TO to HABIT_PAUSED in rituals.org, so its due days
count neither done nor missed and the agenda hides it meanwhile.  TO nil
leaves the pause open until you end it.  NOTE is kept in the habit's
HABIT_PAUSED_NOTE.  Return the number of habits paused."
  (interactive
   (let* ((all "All habits (vacation)")
          (defs (my/habit--live-definitions (my/habit--iso nil)))
          (titles (completing-read-multiple
                   "Pause (several: separate with commas): "
                   (cons all (mapcar (lambda (d) (plist-get d :title)) defs))
                   nil t nil nil all))
          (from (org-read-date nil t nil "Pause from: "))
          (to (let ((time (org-read-date nil t nil "Pause to (empty: until you resume): ")))
                ;; an empty answer reads as today; it means no end here
                (unless (string-empty-p (string-trim org-read-date-final-answer))
                  time))))
     (list from to (read-string "Because (optional): ")
           (unless (or (null titles) (member all titles))
             (seq-filter (lambda (d) (member (plist-get d :title) titles)) defs)))))
  (when (and to (string< (my/habit--iso to) (my/habit--iso from)))
    (user-error "The pause ends before it starts"))
  (let ((range (concat (my/habit--iso from) ".." (and to (my/habit--iso to))))
        (ids (if habit
                 (mapcar (lambda (d) (plist-get d :id))
                         (if (keywordp (car habit)) (list habit) habit))
               (mapcar (lambda (d) (plist-get d :id))
                       (my/habit--live-definitions (my/habit--iso from)))))
        (count 0))
    (with-current-buffer (find-file-noselect my/rituals-file)
      (org-with-wide-buffer
       (org-map-entries
        (lambda ()
          (when (member (org-entry-get nil "ID") ids)
            (let ((old (org-entry-get nil "HABIT_PAUSED")))
              (unless (member range (split-string (or old "")))
                (org-entry-put nil "HABIT_PAUSED" (if old (concat old " " range) range))
                (when (and note (not (string-empty-p note)))
                  (org-entry-put nil "HABIT_PAUSED_NOTE" note))
                (cl-incf count)))))
        "STYLE=\"habit\"" 'file))
      (save-buffer))
    (message "Paused %d habit(s) %s" count range)
    count))

(defun my/habits-resume (habit)
  "End HABIT's open pause today, or every open pause when HABIT is nil.
A range FROM.. becomes FROM..yesterday, or is removed when FROM is today
or later."
  (interactive
   (let* ((all "All paused habits")
          (defs (seq-filter (lambda (d) (plist-get d :paused))
                            (my/habit--live-definitions (my/habit--iso nil))))
          (title (completing-read "Resume: " (cons all (mapcar (lambda (d) (plist-get d :title)) defs))
                                  nil t nil nil all)))
     (list (unless (equal title all)
             (seq-find (lambda (d) (equal (plist-get d :title) title)) defs)))))
  (let ((today (my/habit--iso nil))
        (yesterday (my/habit--iso (time-subtract (current-time) 86400)))
        (count 0))
    (with-current-buffer (find-file-noselect my/rituals-file)
      (org-with-wide-buffer
       (org-map-entries
        (lambda ()
          (let ((old (org-entry-get nil "HABIT_PAUSED")))
            (when (and old (or (null habit) (equal (org-entry-get nil "ID") (plist-get habit :id))))
              (let ((new (delq nil
                               (mapcar (lambda (r)
                                         (cond ((not (string-match "\\`\\([0-9-]\\{10\\}\\)\\.\\.\\(.*\\)\\'" r)) r)
                                               ((and (not (string-empty-p (match-string 2 r)))
                                                     (string< (match-string 2 r) today))
                                                r)
                                               ((not (string< (match-string 1 r) today)) nil)
                                               (t (concat (match-string 1 r) ".." yesterday))))
                                       (split-string old)))))
                (unless (equal new (split-string old))
                  (cl-incf count)
                  (if new
                      (org-entry-put nil "HABIT_PAUSED" (string-join new " "))
                    (org-entry-delete nil "HABIT_PAUSED")
                    (org-entry-delete nil "HABIT_PAUSED_NOTE")))))))
        "STYLE=\"habit\"" 'file))
      (save-buffer))
    (message "Resumed %d habit(s)" count)
    count))

;;;; Measurements from CLOCK lines

(defun my/habit--clock-intervals (file date-iso)
  "Closed CLOCK intervals in FILE that start on DATE-ISO.
Each is (minutes heading)."
  (when (file-exists-p file)
    (with-current-buffer (find-file-noselect file)
      (org-with-wide-buffer
       (goto-char (point-min))
       (let ((res nil)
             (re (concat "^[ \t]*CLOCK: \\[" (regexp-quote date-iso)
                         "[^]]*\\]--\\[[^]]*\\] => +\\([0-9]+\\):\\([0-9][0-9]\\)")))
         (while (re-search-forward re nil t)
           (let ((mins (+ (* 60 (string-to-number (match-string 1)))
                          (string-to-number (match-string 2))))
                 (heading (save-excursion
                            (ignore-errors (org-back-to-heading t)
                                           (org-get-heading t t t t)))))
             (push (list mins heading) res)))
         (nreverse res))))))

(defun my/habit--measure (row date-iso)
  "Evaluate measurement ROW for DATE-ISO: (sessions minutes intervals).
The :measure spec names the files as file=<path>, relative to `my/brain-dir';
without it, the files come from `my/habit-measure-files-function'."
  (let* ((spec (or (plist-get row :measure) ""))
         (files (cond ((string-match "file=\\(\\S-+\\)" spec)
                       (list (expand-file-name (match-string 1 spec) my/brain-dir)))
                      (t (funcall my/habit-measure-files-function))))
         (intervals (apply #'append
                           (mapcar (lambda (f) (my/habit--clock-intervals f date-iso))
                                   files))))
    (list (length intervals)
          (apply #'+ (mapcar #'car intervals))
          intervals)))

;;;; The day in the agenda

;; The day agenda (`C-c a a') is the snapshot.  Log mode is on by default,
;; so clocked and closed tasks show on the time grid, and so do habit events:
;; log mode only knows CLOSED, CLOCK and State lines in agenda files, and a
;; finished habit leaves none in rituals.org (the repeater drops CLOSED,
;; `org-log-repeat' is nil, the CLOCK line moved to the log).  So when log
;; mode scans rituals.org, the day's lines are read from the habits log and
;; handed back as log items.  RET on one jumps to the line in the log.

(setq org-agenda-start-with-log-mode '(closed clock state))

;; A sitting is one task clocked by its state change; its depth is a
;; `deep' tag set when it was carved (Plans/Brain/working-sessions).  The
;; agenda hides every tag except that one, so a clocked line reads
;; "Clocked: (1:30) Heading :deep:" for a deep sitting and shows no tag
;; for a shallow one.  The regexp matches every tag that is not exactly
;; "deep"; `org-agenda-fix-displayed-tags' hides a tag when it matches.
(setq org-agenda-hide-tags-regexp
      (rx bos (or (not (any "d"))
                  (seq "d" (or eos (not (any "e"))))
                  (seq "de" (or eos (not (any "e"))))
                  (seq "dee" (or eos (not (any "p"))))
                  (seq "deep" anything))))

(defun my/habit--agenda-log-items (date)
  "Agenda log items for the habit events on DATE, a gregorian (M D Y) list."
  (let* ((time (encode-time 0 0 0 (nth 1 date) (nth 0 date) (nth 2 date)))
         ;; Called in rituals.org's buffer: its #+CATEGORY labels the lines.
         (category (or (org-get-category (point-min)) "rituals"))
         (items nil))
    ;; Clock-habit events are the clocked lines log mode already shows.
    (dolist (ev (seq-remove (lambda (e) (plist-get e :auto))
                            (my/habit-events-between time time)))
      (let* ((marker (plist-get ev :marker))
             (kind (plist-get ev :kind))
             (value (and (string-match "=\\([^=]+\\)=" (or (plist-get ev :rest) ""))
                         (match-string 1 (plist-get ev :rest))))
             (title (concat (or (plist-get ev :title) "Day note")
                            (if value (concat "  " value) "")))
             (dur (my/habit--event-duration ev))
             (extra (pcase kind
                      ("done" (if dur (format "Done:      (%s) " (my/habit--minutes-string dur))
                                "Done:       "))
                      ("skip" "Skipped:    ")
                      (_ "Note:       ")))
             ;; A full <timestamp> puts the item on the time grid at HH:MM.
             (stamp (format-time-string (concat "<%Y-%m-%d %a " (plist-get ev :time) ">") time))
             (txt (org-agenda-format-item extra title 1 category nil stamp)))
        (push (org-add-props txt nil
                'org-marker marker 'org-hd-marker marker
                'face (if (equal kind "skip") 'org-agenda-dimmed-todo-face 'org-agenda-done)
                'type "closed" 'date date 'priority 100000 'level 1
                'undone-face 'org-warning 'done-face 'org-agenda-done)
              items)))
    (nreverse items)))

(defun my/habit--agenda-progress-advice (orig &rest args)
  "Append the log's habit events when log mode scans rituals.org."
  (let ((items (apply orig args)))
    (if (and (my/habit--in-rituals-p) (boundp 'date) (listp date))
        (append items (my/habit--agenda-log-items date))
      items)))

(advice-add 'org-agenda-get-progress :around #'my/habit--agenda-progress-advice)

(defun my/habit--day-total (def events)
  "Sum of the values on DEF's done EVENTS.
For an amount habit without a unit (a counter: ice cream, movie) an event
without a value counts as 1; with a unit (km, pages) it counts as nothing."
  (let ((one (and (member (plist-get def :track) '("amount" "clock"))
                  (string-empty-p (my/habit--unit def))
                  1)))
    (apply #'+ (delq nil (mapcar (lambda (e) (or (my/habit--event-value e) one))
                                 (my/habit--done-events def events))))))

(defun my/habit--done-events (def events)
  "DEF's done events among EVENTS, with those of the habits in its HABIT_SUM_OF."
  (let ((ids (cons (plist-get def :id)
                   (split-string (or (plist-get def :sum-of) "")))))
    (seq-filter (lambda (e) (and (member (plist-get e :id) ids)
                                 (equal (plist-get e :kind) "done")))
                events)))

(defun my/habit--status (def events time)
  "Status of DEF on the day of TIME given that day's EVENTS:
done, skip, pending, missed, or nil when not due that day.
An amount habit is done when the day's values reach HABIT_TARGET and
missed when they pass HABIT_LIMIT; with only a limit, a day that stays
under it is done once it is over.  A habit with HABIT_FREQ n/1 needs n
done events.  A metric is done when it has a value and never missed.
A day that is due (pending or missed) inside HABIT_PAUSED is skip."
  (let ((status (my/habit--status-1 def events time)))
    (if (and (memq status '(pending missed))
             (my/habit--paused-p (plist-get def :paused) (my/habit--iso time)))
        'skip
      status)))

(defun my/habit--status-1 (def events time)
  "Status of DEF on the day of TIME, before HABIT_PAUSED; see `my/habit--status'."
  (let* ((track (plist-get def :track))
         (dones (my/habit--done-events def events))
         (total (my/habit--day-total def events))
         (target (car (my/habit--quantity (plist-get def :target))))
         (limit (car (my/habit--quantity (plist-get def :limit))))
         (past-p (string< (my/habit--iso time) (my/habit--iso (current-time)))))
    (cond
     ((plist-get def :period)
      ;; Counted over the week or month.  A day with events is done, or
      ;; missed when the period's running total has passed the limit; the
      ;; period's last day is missed when a target was not reached.
      (let* ((so-far (my/habit--period-total def time))
             (last-day (equal (my/habit--iso time)
                              (cdr (my/habit--period-bounds def time)))))
        (cond ((and dones limit (> so-far limit)) 'missed)
              ((and target (>= so-far target) dones) 'done)
              ((and target last-day past-p (< so-far target)) 'missed)
              (dones 'done)
              ((seq-find (lambda (e) (and (equal (plist-get e :id) (plist-get def :id))
                                          (equal (plist-get e :kind) "skip")))
                         events)
               'skip))))
     ((and limit (> total limit)) 'missed)
     ((equal track "metric") (and dones 'done))
     ((and (member track '("amount" "clock")) (or target limit))
      (cond ((and target (>= total target)) 'done)
            ((and (not target) past-p) 'done)
            (t (my/habit--status-by-events def events time))))
     ((>= (length dones) (my/habit--per-day def)) 'done)
     (t (my/habit--status-by-events def events time)))))

(defun my/habit--scheduled-by-p (def time)
  "Non-nil when DEF's SCHEDULED date is on or before the day of TIME."
  (let ((s (plist-get def :scheduled)))
    (and s (string-match "[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]" s)
         (not (string< (my/habit--iso time) (match-string 0 s))))))

(defun my/habit--status-by-events (def events time)
  "Status of DEF from its done and skip EVENTS on the day of TIME."
  (let* ((id (plist-get def :id))
         (mine (seq-filter (lambda (e) (equal (plist-get e :id) id)) events))
         (mine (if (or (> (my/habit--per-day def) 1)
                       (member (plist-get def :track) '("amount" "clock")))
                   ;; a done event alone does not finish these
                   (seq-remove (lambda (e) (equal (plist-get e :kind) "done")) mine)
                 mine))
         (due (my/habit--due-p def time))
         (today-p (equal (my/habit--iso time) (my/habit--iso (current-time))))
         (past-p (string< (my/habit--iso time) (my/habit--iso (current-time))))
         (win-end (and (plist-get def :window)
                       (string-match "-\\([0-9:]+\\)" (plist-get def :window))
                       (my/habit--parse-hhmm (match-string 1 (plist-get def :window)))))
         (now-min (let ((d (decode-time))) (+ (* 60 (nth 2 d)) (nth 1 d)))))
    (cond
     ((seq-find (lambda (e) (equal (plist-get e :kind) "done")) mine) 'done)
     ((seq-find (lambda (e) (equal (plist-get e :kind) "skip")) mine) 'skip)
     ;; A weekly or monthly habit without fixed days waits from its scheduled
     ;; date until it is done; it is never missed, the repeater just runs late.
     ((and (eq due 'window) today-p (my/habit--scheduled-by-p def time)) 'pending)
     ((not (eq due t)) nil)
     (past-p 'missed)
     ((and today-p win-end (> win-end 180) (> now-min win-end)) 'missed)
     (t 'pending))))

(defun my/habit--progress (def events &optional time)
  "Short progress text for DEF on a day with EVENTS, such as \"12/20 pages\".
A habit with HABIT_PERIOD shows its total so far in the week or month
holding TIME (default today), as in \"1 of max 2 this month\"."
  (let* ((unit (my/habit--unit def))
         (period (plist-get def :period))
         (total (if period
                    (my/habit--period-total def (or time (current-time)))
                  (my/habit--day-total def events)))
         (n (length (my/habit--done-events def events)))
         (fmt (lambda (x) (if (= x (truncate x)) (format "%d" x) (format "%.1f" x)))))
    (pcase (plist-get def :track)
      ("amount"
       (let ((target (car (my/habit--quantity (plist-get def :target))))
             (limit (car (my/habit--quantity (plist-get def :limit)))))
         (string-trim
          (concat (funcall fmt total)
                  (cond (target (concat "/" (funcall fmt target)))
                        (limit (concat " of max " (funcall fmt limit)))
                        (t ""))
                  (if (string-empty-p unit) "" (concat " " unit))
                  (if period (concat " this " period) "")))))
      ("metric" (if (> n 0) (string-trim (concat (funcall fmt total) " " unit)) ""))
      ("clock"
       (let ((target (car (my/habit--quantity (plist-get def :target))))
             (mins (apply #'+ (delq nil (mapcar #'my/habit--event-duration
                                                (my/habit--done-events def events))))))
         (concat (funcall fmt total)
                 (if target (concat "/" (funcall fmt target)) "")
                 (if (string-empty-p unit) "" (concat " " unit))
                 (if (> mins 0) (concat " · " (my/habit--minutes-string mins)) ""))))
      (_ (if (> (my/habit--per-day def) 1)
             (format "%d/%d" n (my/habit--per-day def))
           "")))))

(defun my/habits-today (&optional time)
  "Show every live habit's status for the day of TIME (default today).
With a prefix argument, ask for the day."
  (interactive (list (when current-prefix-arg (org-read-date nil t nil "Day: "))))
  (let* ((time (or time (current-time)))
         (iso (my/habit--iso time))
         (my/habit--events-pool (my/habit--pool time time))
         (events (my/habit-events-between time time))
         (rows (delq nil
                     (mapcar (lambda (def)
                               (let ((status (my/habit--status def events time)))
                                 (when status
                                   (list status (plist-get def :title)
                                         (or (plist-get def :track) "tick")
                                         (my/habit--progress def events time)))))
                             (my/habit--live-definitions iso)))))
    (with-current-buffer (get-buffer-create "*Habits today*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format-time-string "Habits on %Y-%m-%d %A\n\n" time))
        (dolist (r rows)
          (insert (propertize (format "  %-8s" (nth 0 r))
                              'face (pcase (nth 0 r)
                                      ('done 'org-agenda-done)
                                      ('missed 'org-warning)
                                      ('skip 'org-agenda-dimmed-todo-face)
                                      (_ 'default)))
                  (format " %-28s %-7s %s\n" (nth 1 r) (nth 2 r) (nth 3 r))))
        (unless rows (insert "  Nothing due.\n")))
      (special-mode)
      (goto-char (point-min))
      (pop-to-buffer (current-buffer)))))

(defun my/habit-summary (date-iso days)
  "Every live habit on DATE-ISO with its last DAYS days, for the phone bridge.
A list of plists, one per habit: :id :title :track :target :limit :unit
:freq :days :window (strings or nil), :status and :progress for DATE-ISO,
:count (done events that day), :streak, :paused (HABIT_PAUSED) and
:paused-today (non-nil when it covers DATE-ISO), and :history, a list of
\(DATE-ISO . STATUS) oldest first with DATE-ISO itself last.  STATUS is
done, skip, pending, missed, or nil when not due.  The streak counts done
days back from DATE-ISO; skipped and not-due days neither count nor break
it, nor does DATE-ISO itself while pending."
  (let* ((end (org-time-string-to-time date-iso))
         (start (time-subtract end (* (max 0 (1- days)) 86400)))
         (my/habit--events-pool (my/habit--pool start end))
         (events (my/habit-events-between start end))
         (dates (let (ds (d start))
                  (while (not (string< date-iso (my/habit--iso d)))
                    (push (my/habit--iso d) ds)
                    (setq d (my/habit--day-start (time-add d (* 36 3600)))))
                  (nreverse ds)))
         (by-date (mapcar (lambda (d)
                            (cons d (seq-filter (lambda (e) (equal (plist-get e :date) d))
                                                events)))
                          dates)))
    (mapcar
     (lambda (def)
       (let* ((history (mapcar (lambda (de)
                                 (cons (car de)
                                       (and (my/habit--active-p def (car de))
                                            (my/habit--status def (cdr de)
                                                              (org-time-string-to-time (car de))))))
                               by-date))
              (today (cdr (assoc date-iso by-date)))
              (streak (let ((n 0))
                        (catch 'broken
                          (dolist (h (reverse history))
                            (pcase (cdr h)
                              ('done (cl-incf n))
                              ('missed (throw 'broken nil)))))
                        n)))
         (list :id (plist-get def :id)
               :title (substring-no-properties (plist-get def :title))
               :track (or (plist-get def :track) "tick")
               :target (plist-get def :target)
               :limit (plist-get def :limit)
               :unit (let ((u (my/habit--unit def))) (unless (string-empty-p u) u))
               :freq (plist-get def :freq)
               :days (plist-get def :days)
               :window (plist-get def :window)
               :period (plist-get def :period)
               :sum-of (plist-get def :sum-of)
               :status (cdr (assoc date-iso history))
               :progress (my/habit--progress def today end)
               :count (length (my/habit--done-events def today))
               :streak streak
               :paused (plist-get def :paused)
               :paused-today (my/habit--paused-p (plist-get def :paused) date-iso)
               :history history)))
     (my/habit--live-definitions date-iso))))

;;;; Syncthing conflict copies

(defun my/habits-log-merge-conflicts ()
  "Fold every habits-log-*.sync-conflict-*.org into its log file.
Events are a union per day on exact line identity; the days touched are
re-sorted by time.  Merged conflict copies move to Archives/sync-conflicts/."
  (interactive)
  (let ((copies (directory-files my/habits-log-dir t
                                 "\\`habits-log-[0-9]\\{4\\}\\.sync-conflict-.*\\.org\\'"))
        (merged 0))
    (dolist (copy copies)
      (let* ((year (and (string-match "habits-log-\\([0-9]\\{4\\}\\)" copy)
                        (match-string 1 copy)))
             (main (expand-file-name (format "habits-log-%s.org" year) my/habits-log-dir))
             (events (with-current-buffer (find-file-noselect copy)
                       (my/habit--events-in-buffer "0000-00-00" "9999-99-99")))
             (days nil))
        (with-current-buffer (find-file-noselect main)
          (dolist (ev events)
            (let* ((time (org-time-string-to-time
                          (format "%s %s" (plist-get ev :date) (plist-get ev :time))))
                   (day-end (my/habit--goto-day time))
                   (line (concat (format "**** %s %s" (plist-get ev :time) (plist-get ev :kind))
                                 (when (plist-get ev :id)
                                   (format " [[id:%s][%s]]" (plist-get ev :id) (plist-get ev :title)))
                                 (if (string-empty-p (plist-get ev :rest)) ""
                                   (concat " " (plist-get ev :rest))))))
              (unless (my/habit--day-has-line-p line day-end)
                (goto-char day-end)
                (unless (bolp) (insert "\n"))
                (insert line "\n")
                (unless (string-empty-p (plist-get ev :notes))
                  (insert (plist-get ev :notes) "\n"))
                (cl-incf merged)
                (cl-pushnew (plist-get ev :date) days :test #'equal))))
          (dolist (d days)
            (goto-char (point-min))
            (when (re-search-forward (concat "^\\*\\*\\* " (regexp-quote d)) nil t)
              (beginning-of-line)
              (my/habit--sort-day-events)))
          (save-buffer))
        (let ((dest-dir (expand-file-name "sync-conflicts/" my/archive-dir)))
          (make-directory dest-dir t)
          (rename-file copy (expand-file-name (file-name-nondirectory copy) dest-dir) t))))
    (message "Merged %d event(s) from %d conflict cop%s"
             merged (length copies) (if (= (length copies) 1) "y" "ies"))))

;;;; Keys in the agenda (C-c t keys are in keymaps.el)

(with-eval-after-load 'org-agenda
  (define-key org-agenda-mode-map "K" #'my/habit-skip))
;; C-c t a adds an event, C-c t h shows the day, C-c t p pauses (keymaps.el).

(provide 'habits)
;;; habits.el ends here
