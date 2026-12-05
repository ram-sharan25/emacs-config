;;; journal-test.el --- Tests for the journal day and the Journal habit's words -*- lexical-binding: t; -*-

;; Run: cd ~/.emacs.d && /Applications/Emacs.app/Contents/MacOS/Emacs -Q --batch \
;;        -L modules/personal -l tests/journal-test.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'org)
(require 'org-habit)
(require 'journal)

(defconst journal-test--rituals
  (concat "* TODO Journal\n"
          "SCHEDULED: <" (format-time-string "%Y-%m-%d %a") " .+1d>\n"
          ":PROPERTIES:\n"
          ":ID:       " my/journal-habit-id "\n"
          ":HABIT_TRACK: amount\n"
          ":HABIT_UNIT: words\n"
          ":STYLE:    habit\n"
          ":END:\n"))

(defmacro journal-test--with-files (&rest body)
  "Run BODY with a temp rituals.org and log dir."
  (declare (indent 0))
  `(let* ((dir (make-temp-file "journal-test-" t))
          (my/habits-log-dir (file-name-as-directory dir))
          (my/rituals-file (expand-file-name "rituals.org" dir)))
     (with-temp-file my/rituals-file (insert journal-test--rituals))
     (unwind-protect (progn ,@body)
       (dolist (b (buffer-list))
         (when (and (buffer-file-name b)
                    (string-prefix-p dir (buffer-file-name b)))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory dir t))))

(defun journal-test--time (h m)
  "Today at H:M."
  (let ((d (decode-time)))
    (encode-time 0 m h (nth 3 d) (nth 4 d) (nth 5 d))))

(ert-deftest journal-day-starts-at-four ()
  (let ((yesterday (format-time-string "%F" (time-subtract (journal-test--time 12 0) 86400)))
        (today (format-time-string "%F" (journal-test--time 12 0))))
    (should (equal (format-time-string "%F" (my/journal-day (journal-test--time 0 30))) yesterday))
    (should (equal (format-time-string "%F" (my/journal-day (journal-test--time 3 59))) yesterday))
    (should (equal (format-time-string "%F" (my/journal-day (journal-test--time 4 0))) today))
    (should (equal (format-time-string "%F %H:%M" (my/journal-event-time (journal-test--time 0 30)))
                   (concat yesterday " 23:59")))
    (should (equal (my/journal-event-time (journal-test--time 21 15))
                   (journal-test--time 21 15)))))

(ert-deftest journal-counts-only-written-words ()
  (should (= (my/journal-count-words
              (concat "** 11:40 PM:\n:PROPERTIES:\n:AREA: Personal\n:END:\n"
                      ":LOGBOOK:\n:END:\n- src: [[file:x.org][some link here]]\n"
                      "- Today I walked by the river.\n  It was cold.\n"))
             9)))

(ert-deftest journal-first-entry-marks-done-later-entries-add ()
  (journal-test--with-files
    (my/journal-log-words 120 (journal-test--time 21 0))
    (my/journal-log-words 30 (journal-test--time 22 0))
    (let* ((day (journal-test--time 12 0))
           (events (my/habit-events-between day day))
           (def (seq-find (lambda (d) (equal (plist-get d :id) my/journal-habit-id))
                          (my/habit--definitions))))
      (should (= (length events) 2))
      (should (= (my/habit--day-total def events) 150))
      (should (eq (my/habit--status def events day) 'done))
      (should (equal (my/habit--progress def events) "150 words")))
    ;; the first entry advanced the repeater once, the second did not
    (with-current-buffer (find-file-noselect my/rituals-file)
      (goto-char (point-min))
      (should (re-search-forward
               (format-time-string "SCHEDULED: <%Y-%m-%d"
                                   (time-add (current-time) 86400))
               nil t)))))

(ert-deftest journal-zero-words-logs-nothing ()
  (journal-test--with-files
    (my/journal-log-words 0)
    (should-not (my/habit-events-between (current-time) (current-time)))))
