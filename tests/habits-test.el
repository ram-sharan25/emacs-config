;;; habits-test.el --- Tests for habit kinds, values and pauses -*- lexical-binding: t; -*-

;; Run: cd ~/.emacs.d && /Applications/Emacs.app/Contents/MacOS/Emacs -Q --batch \
;;        -L modules/personal -l tests/habits-test.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'org)
(require 'org-habit)
(require 'habits)

(defun habits-test--habit (title id track &rest props)
  "A habit entry TITLE with ID, HABIT_TRACK TRACK and extra PROPS (name value ...)."
  (concat "* TODO " title "\n"
          "SCHEDULED: <" (format-time-string "%Y-%m-%d %a") " .+1d>\n"
          ":PROPERTIES:\n"
          ":ID:       " id "\n"
          ":HABIT_TRACK: " track "\n"
          (mapconcat (lambda (p) (format ":%s: %s\n" (car p) (cadr p)))
                     (seq-partition props 2) "")
          ":STYLE:    habit\n"
          ":END:\n"))

(defconst habits-test--rituals
  (concat (habits-test--habit "Read" "id-read" "amount" "HABIT_TARGET" "20 pages")
          (habits-test--habit "Coffee" "id-coffee" "amount" "HABIT_LIMIT" "2 cups")
          (habits-test--habit "Medicine" "id-med" "tick" "HABIT_FREQ" "2/1")
          (habits-test--habit "Weight" "id-weight" "metric" "HABIT_UNIT" "kg")
          (habits-test--habit "No sugar" "id-sugar" "avoid")
          (habits-test--habit "Floss" "id-floss" "tick")))

(defmacro habits-test--with-files (&rest body)
  "Run BODY with a temp rituals.org and log dir; `rituals' is its buffer."
  (declare (indent 0))
  `(let* ((dir (make-temp-file "habits-test-" t))
          (my/habits-log-dir (file-name-as-directory dir))
          (my/rituals-file (expand-file-name "rituals.org" dir))
          (my/habit-ask-value t))
     (with-temp-file my/rituals-file (insert habits-test--rituals))
     (let ((rituals (find-file-noselect my/rituals-file)))
       (unwind-protect (progn ,@body)
         (dolist (b (buffer-list))
           (when (and (buffer-file-name b)
                      (string-prefix-p dir (buffer-file-name b)))
             (with-current-buffer b (set-buffer-modified-p nil))
             (kill-buffer b)))
         (delete-directory dir t)))))

(defun habits-test--def (title)
  (seq-find (lambda (d) (equal (plist-get d :title) title)) (my/habit--definitions)))

(defun habits-test--status (title)
  (my/habit--status (habits-test--def title)
                    (my/habit-events-between (current-time) (current-time))
                    (current-time)))

(defun habits-test--done (rituals title &optional value)
  "Mark TITLE done in RITUALS, with VALUE as the phone bridge would pass it."
  (with-current-buffer rituals
    (goto-char (point-min))
    (re-search-forward (concat "^\\* TODO " (regexp-quote title)))
    (let ((my/habit-value value))
      (org-todo "DONE"))))

(ert-deftest habits-quantity-parses-number-and-unit ()
  (should (equal (my/habit--quantity "20 pages") '(20 . "pages")))
  (should (equal (my/habit--quantity "2.5") '(2.5 . "")))
  (should-not (my/habit--quantity "pages")))

(ert-deftest habits-done-writes-value-with-unit ()
  (habits-test--with-files
    (habits-test--done rituals "Read" "24")
    (let ((ev (car (my/habit-events-between (current-time) (current-time)))))
      (should (equal (plist-get ev :id) "id-read"))
      (should (string-match-p "=24 pages=" (plist-get ev :rest)))
      (should (= (my/habit--event-value ev) 24)))))

(ert-deftest habits-batch-never-prompts-for-value ()
  (habits-test--with-files
    (habits-test--done rituals "Read")
    (let ((ev (car (my/habit-events-between (current-time) (current-time)))))
      (should-not (string-match-p "=" (plist-get ev :rest))))))

(ert-deftest habits-amount-target-sums-the-day ()
  (habits-test--with-files
    (habits-test--done rituals "Read" "12")
    (should (eq (habits-test--status "Read") 'pending))
    (my/habit-add (habits-test--def "Read") "10")
    (should (eq (habits-test--status "Read") 'done))
    (should (equal (my/habit--progress
                    (habits-test--def "Read")
                    (my/habit-events-between (current-time) (current-time)))
                   "22/20 pages"))))

(ert-deftest habits-amount-limit-is-missed-when-passed ()
  (habits-test--with-files
    (let ((coffee (habits-test--def "Coffee")))
      (my/habit-add coffee "1")
      (should (eq (habits-test--status "Coffee") 'pending))
      (my/habit-add coffee "2")
      (should (eq (habits-test--status "Coffee") 'missed)))))

(ert-deftest habits-twice-a-day-needs-two-events ()
  (habits-test--with-files
    (habits-test--done rituals "Medicine")
    (should (eq (habits-test--status "Medicine") 'pending))
    (my/habit-add (habits-test--def "Medicine"))
    (should (eq (habits-test--status "Medicine") 'done))))

(ert-deftest habits-metric-is-never-missed ()
  (habits-test--with-files
    (should-not (habits-test--status "Weight"))
    (habits-test--done rituals "Weight" "71.4")
    (should (eq (habits-test--status "Weight") 'done))
    (should (string-match-p "=71.4 kg="
                            (plist-get (car (my/habit-events-between
                                             (current-time) (current-time)))
                                       :rest)))))

(ert-deftest habits-tick-and-avoid-work-as-before ()
  (habits-test--with-files
    (should (eq (habits-test--status "Floss") 'pending))
    (habits-test--done rituals "Floss")
    (habits-test--done rituals "No sugar")
    (should (eq (habits-test--status "Floss") 'done))
    (should (eq (habits-test--status "No sugar") 'done))))

(ert-deftest habits-pause-skips-due-habits-without-events ()
  (habits-test--with-files
    (habits-test--done rituals "Floss")
    (let ((tomorrow (time-add (current-time) 86400))
          (n (length (my/habit--live-definitions (my/habit--iso nil)))))
      (should (= (my/habits-pause (current-time) tomorrow "travel") n))
      (should (eq (habits-test--status "Floss") 'done))
      (should (eq (habits-test--status "Read") 'skip))
      ;; nothing goes to the log but Floss's done event
      (should (= (length (my/habit-events-between (current-time) (current-time))) 1))
      ;; the same pause again changes nothing
      (should (= (my/habits-pause (current-time) tomorrow) 0)))))

(ert-deftest habits-pause-one-habit-hides-it-and-resume-ends-it ()
  (habits-test--with-files
    (let ((yesterday (time-subtract (current-time) 86400))
          (read (habits-test--def "Read")))
      (should (= (my/habits-pause yesterday nil nil read) 1))
      (should (eq (habits-test--status "Read") 'skip))
      (should-not (eq (habits-test--status "Floss") 'skip))
      (with-current-buffer rituals
        (goto-char (point-min))
        (re-search-forward "^\\* TODO Read")
        (should (my/habit-agenda-skip-paused))
        (re-search-forward "^\\* TODO Floss")
        (should-not (my/habit-agenda-skip-paused)))
      ;; resuming today keeps yesterday paused, so it stays skip, not missed
      (should (= (my/habits-resume read) 1))
      (should (equal (plist-get (habits-test--def "Read") :paused)
                     (concat (my/habit--iso yesterday) ".." (my/habit--iso yesterday))))
      (should (eq (habits-test--status "Read") 'pending))
      (should (eq (my/habit--status (habits-test--def "Read") nil yesterday) 'skip)))))

(ert-deftest habits-pause-several-habits-at-once ()
  (habits-test--with-files
    (should (= (my/habits-pause (current-time) nil nil
                                (list (habits-test--def "Read") (habits-test--def "Floss")))
               2))
    (should (eq (habits-test--status "Read") 'skip))
    (should (eq (habits-test--status "Floss") 'skip))
    (should-not (plist-get (habits-test--def "No sugar") :paused))))

(ert-deftest habits-paused-ranges ()
  (let ((p "2026-12-20..2027-01-05 2027-03-01.."))
    (should (my/habit--paused-p p "2026-12-20"))
    (should (my/habit--paused-p p "2027-01-05"))
    (should-not (my/habit--paused-p p "2027-01-06"))
    (should-not (my/habit--paused-p p "2026-12-19"))
    (should (my/habit--paused-p p "2030-01-01"))
    (should-not (my/habit--paused-p nil "2026-12-20"))))

(ert-deftest habits-pause-skips-a-weekly-habit-only-on-its-day ()
  (let* ((today (format-time-string "%Y-%m-%d %a"))
         (habits-test--rituals
          (concat "* TODO Weekly review\n"
                  "SCHEDULED: <" today " ++1w>\n"
                  ":PROPERTIES:\n:ID:       id-week\n:HABIT_TRACK: tick\n"
                  ":HABIT_FREQ: 1/7\n:STYLE:    habit\n:END:\n")))
    (habits-test--with-files
      (should (= (my/habits-pause (current-time) (time-add (current-time) (* 3 86400))) 1))
      (should (eq (habits-test--status "Weekly review") 'skip))
      (should-not (my/habit--status (habits-test--def "Weekly review") nil
                                    (time-add (current-time) 86400))))))

(ert-deftest habits-weekly-without-days-waits-from-its-scheduled-date ()
  (let* ((now (current-time))
         (yesterday (time-subtract now 86400))
         (def (lambda (date) (list :id "id-week" :freq "1/7" :track "tick"
                                   :scheduled (format "<%s ++1w>" date)))))
    ;; overdue: pending today, nothing on the days before (never missed)
    (let ((d (funcall def (format-time-string "%F" (time-subtract now (* 3 86400))))))
      (should (eq (my/habit--status-by-events d nil now) 'pending))
      (should-not (my/habit--status-by-events d nil yesterday)))
    ;; scheduled later: not due yet
    (should-not (my/habit--status-by-events
                 (funcall def (format-time-string "%F" (time-add now (* 2 86400)))) nil now))
    ;; done today: done
    (should (eq (my/habit--status-by-events
                 (funcall def (format-time-string "%F" now))
                 (list (list :id "id-week" :kind "done")) now)
                'done))))

(ert-deftest habits-week-narrows-days-to-the-last-or-the-other-sundays ()
  (let ((weekly '(:days "Sun" :week "not-last"))
        (monthly '(:days "Sun" :week "last"))
        (nov22 (org-time-string-to-time "2026-11-22"))
        (nov29 (org-time-string-to-time "2026-11-29"))
        (nov30 (org-time-string-to-time "2026-11-30")))
    (should (eq (my/habit--due-p weekly nov22) t))
    (should-not (my/habit--due-p weekly nov29))
    (should-not (my/habit--due-p monthly nov22))
    (should (eq (my/habit--due-p monthly nov29) t))
    (should-not (my/habit--due-p monthly nov30))
    (should (eq (my/habit--due-p '(:days "Sun") nov29) t))))

(defun habits-test--repeat (days week scheduled today)
  "SCHEDULED line after marking a DAYS/WEEK habit at SCHEDULED done on TODAY."
  (let ((now (org-time-string-to-time today)))
    (cl-letf (((symbol-function 'current-time) (lambda () now))
              ((symbol-function 'org-today) (lambda () (time-to-days now))))
      (with-temp-buffer
        (org-mode)
        (insert "* TODO Review\nSCHEDULED: " scheduled "\n:PROPERTIES:\n"
                (if days (format ":HABIT_DAYS: %s\n" days) "")
                (if week (format ":HABIT_WEEK: %s\n" week) "")
                ":STYLE:    habit\n:END:\n")
        (goto-char (point-min))
        (let ((org-after-todo-state-change-hook
               (remq 'my/habit--log-state-change org-after-todo-state-change-hook))
              (org-log-repeat nil))
          (org-todo "DONE"))
        (goto-char (point-min))
        (forward-line 1)
        (buffer-substring-no-properties (line-beginning-position) (line-end-position))))))

(ert-deftest habits-repeat-keeps-scheduled-on-the-habits-days ()
  ;; monthly on the last Sunday: on time, late, early, and into the next year
  (should (equal (habits-test--repeat "Sun" "last" "<2026-11-29 Sun ++1m>" "2026-11-29")
                 "SCHEDULED: <2026-12-27 Sun ++1m>"))
  (should (equal (habits-test--repeat "Sun" "last" "<2026-11-29 Sun ++1m>" "2026-12-01")
                 "SCHEDULED: <2026-12-27 Sun ++1m>"))
  (should (equal (habits-test--repeat "Sun" "last" "<2026-11-29 Sun ++1m>" "2026-11-25")
                 "SCHEDULED: <2026-12-27 Sun ++1m>"))
  (should (equal (habits-test--repeat "Sun" "last" "<2026-12-27 Sun ++1m>" "2026-12-27")
                 "SCHEDULED: <2027-01-31 Sun ++1m>"))
  ;; weekly skips the last Sunday and keeps its time
  (should (equal (habits-test--repeat "Sun" "not-last" "<2026-11-22 Sun 09:00 ++1w>" "2026-11-22")
                 "SCHEDULED: <2026-12-06 Sun 09:00 ++1w>"))
  ;; several weekdays: the next of them
  (should (equal (habits-test--repeat "Mon Tue Wed" nil "<2026-11-17 Tue .+1d>" "2026-11-17")
                 "SCHEDULED: <2026-11-18 Wed .+1d>"))
  ;; no HABIT_DAYS: Org's repeater alone
  (should (equal (habits-test--repeat nil nil "<2026-11-29 Sun ++1m>" "2026-11-29")
                 "SCHEDULED: <2026-12-29 Tue ++1m>")))

(ert-deftest habits-not-active-before-created ()
  (let ((def '(:created "[2026-11-17 Tue 13:17]" :window "05:30-07:00")))
    (should-not (my/habit--active-p def "2026-11-16"))
    (should-not (my/habit--active-p def "2026-11-17"))
    (should (my/habit--active-p def "2026-11-18"))
    (should (my/habit--active-p '(:created "[2026-11-17 Tue 13:17]") "2026-11-17"))
    (should (my/habit--active-p '(:created "[2025-11-19 Wed]") "2026-11-17"))))

(ert-deftest habits-period-limit-counts-the-week ()
  (let ((habits-test--rituals
         (concat "* Coffee\n:PROPERTIES:\n:ID:       id-cof\n:HABIT_TRACK: amount\n"
                 ":HABIT_LIMIT: 1\n:HABIT_PERIOD: week\n:STYLE:    habit\n:END:\n"
                 "* Movie\n:PROPERTIES:\n:ID:       id-mov\n:HABIT_TRACK: amount\n"
                 ":HABIT_LIMIT: 1\n:HABIT_PERIOD: month\n:STYLE:    habit\n:END:\n")))
    (habits-test--with-files
      (let ((cof (habits-test--def "Coffee"))
            (mov (habits-test--def "Movie")))
        ;; nothing logged: not due, and a pause does not make it skip
        (should-not (habits-test--status "Coffee"))
        (my/habits-pause (current-time) (current-time) nil cof)
        (should-not (habits-test--status "Coffee"))
        (my/habits-resume cof)
        (my/habit-add cof nil)                ; no value counts as 1
        (should (eq (habits-test--status "Coffee") 'done))
        (should (equal (my/habit--progress cof nil) "1 of max 1 this week"))
        (my/habit-add cof "1")
        (should (eq (habits-test--status "Coffee") 'missed))
        (my/habit-add mov nil)
        (should (equal (my/habit--progress mov nil) "1 of max 1 this month"))
        (should (equal (plist-get (seq-find (lambda (h) (equal (plist-get h :id) "id-cof"))
                                            (my/habit-summary (my/habit--iso nil) 1))
                                  :period)
                       "week"))))))

(ert-deftest habits-sum-of-adds-other-habits-over-the-week ()
  (let ((habits-test--rituals
         (concat (habits-test--habit "Run" "id-run" "amount" "HABIT_UNIT" "km")
                 (habits-test--habit "Long run" "id-long" "amount"
                                     "HABIT_TARGET" "15 km" "HABIT_FREQ" "1/7")
                 "* Weekly distance\n:PROPERTIES:\n:ID:       id-dist\n"
                 ":HABIT_TRACK: amount\n:HABIT_TARGET: 30 km\n:HABIT_PERIOD: week\n"
                 ":HABIT_SUM_OF: id-run id-long\n:STYLE:    habit\n:END:\n")))
    (habits-test--with-files
      (habits-test--done rituals "Run" "8")
      (should (eq (habits-test--status "Run") 'done))
      (should (eq (habits-test--status "Weekly distance") 'done))
      (should (equal (my/habit--progress (habits-test--def "Weekly distance") nil)
                     "8/30 km this week"))
      ;; a run marked without its distance adds nothing, not 1 km
      (my/habit-add (habits-test--def "Run") nil)
      (should (equal (my/habit--progress (habits-test--def "Weekly distance") nil)
                     "8/30 km this week"))
      (my/habit-add (habits-test--def "Long run") "12")
      ;; 12 km is not a long run: still waiting, as it is scheduled today
      (should (eq (habits-test--status "Long run") 'pending))
      (my/habit-add (habits-test--def "Long run") "4")
      (should (eq (habits-test--status "Long run") 'done))
      (should (equal (my/habit--progress (habits-test--def "Weekly distance") nil)
                     "24/30 km this week")))))

(ert-deftest habits-clock-habit-counts-tagged-clock-lines ()
  (let* ((today (format-time-string "%Y-%m-%d %a"))
         (work-file (make-temp-file "habits-work-" nil ".org"
                                    (concat "* Flask request path :deep:\n"
                                            ":LOGBOOK:\n"
                                            "CLOCK: [" today " 09:00]--[" today " 10:30] =>  1:30\n"
                                            ":END:\n"
                                            "* Email :admin:\n"
                                            ":LOGBOOK:\n"
                                            "CLOCK: [" today " 11:00]--[" today " 11:20] =>  0:20\n"
                                            ":END:\n")))
         (my/habit-measure-files-function (lambda () (list work-file)))
         (habits-test--rituals
          (concat "* Deep work\n:PROPERTIES:\n:ID:       id-deep\n:HABIT_TRACK: clock\n"
                  ":HABIT_CLOCK_TAG: deep\n:HABIT_TARGET: 2\n:STYLE:    habit\n:END:\n")))
    (unwind-protect
        (habits-test--with-files
          (let ((events (my/habit-events-between (current-time) (current-time))))
            (should (= (length events) 1))
            (should (plist-get (car events) :auto))
            (should (eq (habits-test--status "Deep work") 'pending))
            (should (equal (my/habit--progress (habits-test--def "Deep work") events)
                           "1/2 · 1:30"))
            ;; made-up events are not written to the log
            (should-not (file-exists-p (my/habits-log-file)))))
      (when (get-file-buffer work-file) (kill-buffer (get-file-buffer work-file)))
      (delete-file work-file))))

(ert-deftest habits-period-bounds ()
  (let ((def '(:period "week")))
    (should (equal (my/habit--period-bounds def (org-time-string-to-time "2026-11-19"))
                   '("2026-11-16" . "2026-11-22"))))
  (should (equal (my/habit--period-bounds '(:period "month")
                                          (org-time-string-to-time "2026-02-10"))
                 '("2026-02-01" . "2026-02-28"))))

(ert-deftest habits-summary-has-status-progress-and-history ()
  (habits-test--with-files
    (habits-test--done rituals "Read" "12")
    (habits-test--done rituals "Floss")
    (let* ((today (my/habit--iso nil))
           (summary (my/habit-summary today 3))
           (read (seq-find (lambda (h) (equal (plist-get h :id) "id-read")) summary))
           (floss (seq-find (lambda (h) (equal (plist-get h :id) "id-floss")) summary)))
      (should (= (length summary) 6))
      (should (equal (plist-get read :title) "Read"))
      (should (equal (plist-get read :unit) "pages"))
      (should (eq (plist-get read :status) 'pending))
      (should (equal (plist-get read :progress) "12/20 pages"))
      (should (= (plist-get read :count) 1))
      (should (= (length (plist-get read :history)) 3))
      (should (equal (car (car (last (plist-get read :history)))) today))
      ;; yesterday and the day before were missed: the streak is today alone
      (should (= (plist-get floss :streak) 1))
      (should (= (plist-get read :streak) 0)))))

(provide 'habits-test)
;;; habits-test.el ends here
