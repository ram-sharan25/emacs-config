;;; activity-capture-test.el --- Tests for C-c c t -*- lexical-binding: t; -*-

;; Run: cd ~/.emacs.d && /Applications/Emacs.app/Contents/MacOS/Emacs -Q --batch \
;;        -L modules/personal -l tests/activity-capture-test.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(require 'org)
(require 'org-clock)
(require 'activity-capture)

(defmacro activity-test--with-hub (hub-content &rest body)
  "Run BODY with a throwaway Areas/Craft/Craft.org holding HUB-CONTENT.
`hub' is bound to the hub's path, `agenda-opened' to whether the agenda
opened.  `org-agenda' is stubbed out; the clock is stopped afterwards."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "activity-test" t))
          (my/areas-dir (file-name-as-directory dir))
          (my/area-names '("Craft" "Impact"))
          (hub (expand-file-name "Craft/Craft.org" dir))
          (org-capture-templates (list my/activity-capture-template))
          (org-todo-keywords '((sequence "TODO" "IN-PROGRESS" "|" "DONE")))
          (agenda-opened nil))
     (make-directory (file-name-directory hub))
     (with-temp-file hub (insert ,hub-content))
     (cl-letf (((symbol-function 'org-agenda) (lambda (&rest _) (setq agenda-opened t))))
       (unwind-protect (progn ,@body)
         (when (org-clocking-p) (org-clock-out nil t))
         (dolist (b (buffer-list))
           (when (and (buffer-file-name b) (string-prefix-p dir (buffer-file-name b)))
             (with-current-buffer b (set-buffer-modified-p nil))
             (kill-buffer b)))
         (delete-directory dir t)))))

(defun activity-test--capture (area title)
  "Run C-c c t, answering AREA at the Area prompt and TITLE for the activity."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (prompt &rest _) (if (string-prefix-p "Area" prompt) area title))))
    (org-capture nil "a")))

(defun activity-test--hub-text (hub)
  (with-current-buffer (find-file-noselect hub) (buffer-string)))

(ert-deftest activity-capture-files-under-tasks-with-clock ()
  (activity-test--with-hub "* About\n* Tasks [0/1]\n** TODO old\n* Notes\n"
    (activity-test--capture "Craft" "Write docs")
    (should (org-clocking-p))
    (should (equal (org-with-point-at org-clock-marker (org-get-heading t t t t))
                   "Write docs"))
    (should (string-match-p
             "\\* Tasks \\[0/2\\]\n\\*\\* TODO old\n\n\\*\\* IN-PROGRESS Write docs\n"
             (activity-test--hub-text hub)))
    (should (org-with-point-at org-clock-marker (org-entry-get nil "ACTIVITY_TYPE")))
    (should agenda-opened)
    (org-clock-out)
    (should-not (org-clocking-p))))

(ert-deftest activity-capture-adds-tasks-heading-when-missing ()
  (activity-test--with-hub "* About\n"
    (activity-test--capture "Craft" "Write docs")
    (should (string-match-p "^\\* Tasks\n+\\*\\* IN-PROGRESS Write docs$"
                            (activity-test--hub-text hub)))))

(ert-deftest activity-capture-cancel-at-area-changes-nothing ()
  (activity-test--with-hub "* Tasks\n"
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (signal 'quit nil))))
      (should (eq 'quit (condition-case nil (org-capture nil "a") (quit 'quit)))))
    (should-not (org-clocking-p))
    (should-not agenda-opened)
    (should-not (seq-some (lambda (b) (string-prefix-p "CAPTURE-" (buffer-name b)))
                          (buffer-list)))
    (should (equal (activity-test--hub-text hub) "* Tasks\n"))))

(ert-deftest activity-capture-cancel-keeps-running-clock ()
  (activity-test--with-hub "* Tasks\n** TODO Running task\n"
    (with-current-buffer (find-file-noselect hub)
      (goto-char (point-min))
      (re-search-forward "Running task")
      (org-clock-in))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (signal 'quit nil))))
      (condition-case nil (org-capture nil "a") (quit nil)))
    (should (org-clocking-p))
    (should (equal (org-with-point-at org-clock-marker (org-get-heading t t t t))
                   "Running task"))
    (org-clock-out)
    (should-not (org-clocking-p))))

(ert-deftest activity-capture-clocking-old-activity-does-not-prompt ()
  (activity-test--with-hub "* Tasks\n** IN-PROGRESS Old activity\n:PROPERTIES:\n:ACTIVITY_TYPE: t\n:END:\n"
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (error "Clock-in must not prompt"))))
      (with-current-buffer (find-file-noselect hub)
        (goto-char (point-min))
        (re-search-forward "Old activity")
        (org-clock-in)))
    (should (org-clocking-p))))

;;; activity-capture-test.el ends here
