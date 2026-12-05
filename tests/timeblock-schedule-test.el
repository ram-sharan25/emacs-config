;;; timeblock-schedule-test.el --- Tests for the one-prompt timeblock s -*- lexical-binding: t; -*-

;; Run: cd ~/.emacs.d && /Applications/Emacs.app/Contents/MacOS/Emacs -Q --batch \
;;        -L modules/personal -L modules/git-modules/org-timeblock \
;;        -L <compat dir> -l tests/timeblock-schedule-test.el \
;;        -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'org)
(require 'org-timeblock)
(require 'timeblock-schedule)

(defun tbs-test--hm (h m) (+ (* h 60) m))

(ert-deftest tbs-parse-ranges ()
  (should (equal (rsr/timeblock-parse-time-input "10-11")
                 (cons (tbs-test--hm 10 0) (tbs-test--hm 11 0))))
  (should (equal (rsr/timeblock-parse-time-input "10:00-11:00")
                 (cons (tbs-test--hm 10 0) (tbs-test--hm 11 0))))
  (should (equal (rsr/timeblock-parse-time-input "10:00 - 11:30")
                 (cons (tbs-test--hm 10 0) (tbs-test--hm 11 30))))
  (should (equal (rsr/timeblock-parse-time-input "1000-1100")
                 (cons (tbs-test--hm 10 0) (tbs-test--hm 11 0))))
  (should (equal (rsr/timeblock-parse-time-input "2pm-3:30pm")
                 (cons (tbs-test--hm 14 0) (tbs-test--hm 15 30))))
  (should (equal (rsr/timeblock-parse-time-input "12pm-1pm")
                 (cons (tbs-test--hm 12 0) (tbs-test--hm 13 0)))))

(ert-deftest tbs-parse-end-before-start-means-afternoon ()
  (should (equal (rsr/timeblock-parse-time-input "11-1")
                 (cons (tbs-test--hm 11 0) (tbs-test--hm 13 0)))))

(ert-deftest tbs-parse-durations ()
  (should (equal (rsr/timeblock-parse-time-input "10+1h")
                 (cons (tbs-test--hm 10 0) (tbs-test--hm 11 0))))
  (should (equal (rsr/timeblock-parse-time-input "10:30+45m")
                 (cons (tbs-test--hm 10 30) (tbs-test--hm 11 15))))
  (should (equal (rsr/timeblock-parse-time-input "9+1h30")
                 (cons (tbs-test--hm 9 0) (tbs-test--hm 10 30))))
  (should (equal (rsr/timeblock-parse-time-input "9+1:30")
                 (cons (tbs-test--hm 9 0) (tbs-test--hm 10 30))))
  (should (equal (rsr/timeblock-parse-time-input "9+90")
                 (cons (tbs-test--hm 9 0) (tbs-test--hm 10 30)))))

(ert-deftest tbs-parse-start-only ()
  (should (equal (rsr/timeblock-parse-time-input "14:30")
                 (cons (tbs-test--hm 14 30) nil)))
  (should (equal (rsr/timeblock-parse-time-input "930")
                 (cons (tbs-test--hm 9 30) nil)))
  (should (equal (rsr/timeblock-parse-time-input "2pm")
                 (cons (tbs-test--hm 14 0) nil))))

(ert-deftest tbs-parse-rejects-nonsense ()
  (dolist (bad '("" "abc" "25" "10:75" "10-" "10+" "13pm" "22-21" "23+2h"))
    (should-error (rsr/timeblock-parse-time-input bad) :type 'user-error)))

(defun tbs-test--schedule (content input)
  "Run the s command on the timestamp in CONTENT with INPUT, return the text."
  (with-temp-buffer
    (org-mode)
    (insert content)
    (goto-char (point-min))
    (re-search-forward "SCHEDULED: ")
    (let ((marker (point-marker)))
      (cl-letf (((symbol-function 'org-timeblock-selected-block-marker)
                 (lambda () marker))
                ((symbol-function 'org-timeblock-redraw-buffers) #'ignore)
                ((symbol-function 'read-string) (lambda (&rest _) input))
                (org-log-reschedule nil))
        (rsr/timeblock-schedule)))
    (buffer-string)))

(ert-deftest tbs-schedule-writes-a-range-on-the-same-day ()
  (should (string-match-p
           "SCHEDULED: <2026-11-30 Mon 10:00-11:00>"
           (tbs-test--schedule
            "* TODO Datastory\nSCHEDULED: <2026-11-30 Mon 10:50>\n" "10-11"))))

(ert-deftest tbs-schedule-sets-a-time-on-a-date-only-task ()
  (should (string-match-p
           "SCHEDULED: <2026-11-30 Mon 14:00-15:30>"
           (tbs-test--schedule
            "* TODO Write\nSCHEDULED: <2026-11-30 Mon>\n" "2pm+1h30"))))

(ert-deftest tbs-schedule-start-only-keeps-length-and-repeater ()
  (should (string-match-p
           "SCHEDULED: <2026-11-30 Mon 12:30-13:30 \\.\\+1d>"
           (tbs-test--schedule
            "* TODO Lunch\nSCHEDULED: <2026-11-30 Mon 12:00-13:00 .+1d>\n" "12:30"))))

(ert-deftest tbs-keys-are-bound ()
  (should (eq (keymap-lookup org-timeblock-mode-map "s") #'rsr/timeblock-schedule))
  (should (eq (keymap-lookup org-timeblock-list-mode-map "s") #'rsr/timeblock-schedule)))

(provide 'timeblock-schedule-test)
;;; timeblock-schedule-test.el ends here
