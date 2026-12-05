;;; gtd-flow-test.el --- Tests for the task flow -*- lexical-binding: t; -*-

;; Run: cd ~/.emacs.d && /Applications/Emacs.app/Contents/MacOS/Emacs -Q --batch \
;;        -L modules/personal -l tests/gtd-flow-test.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'org)
(require 'org-agenda)
(require 'gtd-flow)

(defconst gtd-flow-test--keywords
  '((sequence "TODO(t)" "NEXT(n)" "IN-PROGRESS(p)" "HOLD(h)" "WAITING(w)" "DELAYED(f)"
              "|" "DONE(d)" "CANCELED(c)")))

(defmacro gtd-flow-test--with-org (content &rest body)
  "Run BODY in an Org temp buffer holding CONTENT, point at start."
  (declare (indent 1))
  `(let ((org-todo-keywords gtd-flow-test--keywords))
     (with-temp-buffer
       (insert ,content)
       (org-mode)
       (goto-char (point-min))
       ,@body)))

(defun gtd-flow-test--stamp (days-ago)
  "An inactive timestamp DAYS-AGO days before today."
  (format-time-string "[%Y-%m-%d %a %H:%M]"
                      (time-subtract (current-time) (days-to-time days-ago))))

(defun gtd-flow-test--task (keyword title days-ago)
  "A task with a CREATED property DAYS-AGO days old."
  (format "** %s %s\n:PROPERTIES:\n:CREATED: %s\n:END:\n"
          keyword title (gtd-flow-test--stamp days-ago)))

(ert-deftest gtd-flow-old-todo-is-stale ()
  (gtd-flow-test--with-org (gtd-flow-test--task "TODO" "Old" 120)
    (should (<= 119 (my/task-last-activity-days) 121))
    (should (my/task-stale-p))))

(ert-deftest gtd-flow-recent-todo-is-not-stale ()
  (gtd-flow-test--with-org (gtd-flow-test--task "TODO" "Fresh" 10)
    (should-not (my/task-stale-p))))

(ert-deftest gtd-flow-undated-todo-is-not-stale ()
  (gtd-flow-test--with-org "** TODO No dates\nsome text\n"
    (should-not (my/task-last-activity-days))
    (should-not (my/task-stale-p))))

(ert-deftest gtd-flow-only-todo-goes-stale ()
  (dolist (kw '("NEXT" "IN-PROGRESS" "HOLD" "WAITING" "DELAYED"))
    (gtd-flow-test--with-org (gtd-flow-test--task kw "Old" 120)
      (should-not (my/task-stale-p)))))

(ert-deftest gtd-flow-recent-clock-keeps-an-old-task-fresh ()
  (gtd-flow-test--with-org
      (concat (gtd-flow-test--task "TODO" "Old but worked on" 200)
              ":LOGBOOK:\nCLOCK: " (gtd-flow-test--stamp 5) "\n:END:\n")
    (should (<= 4 (my/task-last-activity-days) 6))
    (should-not (my/task-stale-p))))

(ert-deftest gtd-flow-activity-stops-at-the-next-heading ()
  (gtd-flow-test--with-org
      (concat (gtd-flow-test--task "TODO" "Old parent" 200)
              (gtd-flow-test--task "TODO" "Fresh sibling" 3))
    (should (my/task-stale-p))))

(ert-deftest gtd-flow-paused-file-is-seen-from-its-tasks ()
  (gtd-flow-test--with-org
      (concat "#+TITLE: Parked\n#+PROPERTY: AREA Craft\n#+PROPERTY: PROJECT_STATUS paused\n"
              "* Tasks\n" (gtd-flow-test--task "TODO" "One" 3))
    (should (my/project-file-paused-p))
    (re-search-forward "^\\*\\* TODO One")
    (should (my/project-paused-p))
    (should (my/agenda-skip-paused-or-stale))))

(ert-deftest gtd-flow-active-file-is-not-paused ()
  (gtd-flow-test--with-org
      (concat "#+TITLE: Live\n#+PROPERTY: AREA Craft\n* Tasks\n"
              (gtd-flow-test--task "TODO" "One" 3))
    (should-not (my/project-file-paused-p))
    (re-search-forward "^\\*\\* TODO One")
    (should-not (my/project-paused-p))
    (should-not (my/agenda-skip-paused-or-stale))
    (should (my/agenda-skip-unless-stale))))

(ert-deftest gtd-flow-stale-block-keeps-stale-of-active-projects-only ()
  (gtd-flow-test--with-org
      (concat "#+TITLE: Live\n* Tasks\n" (gtd-flow-test--task "TODO" "Old" 120))
    (re-search-forward "^\\*\\* TODO Old")
    (should-not (my/agenda-skip-unless-stale))
    (should (my/agenda-skip-paused-or-stale)))
  (gtd-flow-test--with-org
      (concat "#+TITLE: Parked\n#+PROPERTY: PROJECT_STATUS paused\n* Tasks\n"
              (gtd-flow-test--task "TODO" "Old" 120))
    (re-search-forward "^\\*\\* TODO Old")
    (should (my/agenda-skip-unless-stale))))

(ert-deftest gtd-flow-toggle-paused-adds-and-removes-one-line ()
  (let ((content (concat "#+TITLE: Live\n#+PROPERTY: AREA Craft\n#+FILETAGS: :build:\n\n"
                         "* Outcome\nx\n* Tasks\n" (gtd-flow-test--task "TODO" "One" 3))))
    (gtd-flow-test--with-org content
      (my/project-toggle-paused)
      (should (my/project-file-paused-p))
      (should (string-match-p
               "\\`#\\+TITLE: Live\n#\\+PROPERTY: AREA Craft\n#\\+PROPERTY: PROJECT_STATUS paused\n#\\+FILETAGS"
               (buffer-string)))
      (re-search-forward "^\\*\\* TODO One")
      (should (my/project-paused-p))
      (my/project-toggle-paused)
      (should (equal content (buffer-string))))))

(ert-deftest gtd-flow-new-task-gets-created ()
  (gtd-flow-test--with-org "* Plain heading\n"
    (org-todo "TODO")
    (should (org-entry-get nil "CREATED"))))

(ert-deftest gtd-flow-created-is-never-overwritten ()
  (gtd-flow-test--with-org "* Plain heading\n:PROPERTIES:\n:CREATED: [2025-01-01 Wed 10:00]\n:END:\n"
    (org-todo "TODO")
    (org-todo "NEXT")
    (should (equal (org-entry-get nil "CREATED") "[2025-01-01 Wed 10:00]"))))

(ert-deftest gtd-flow-state-changes-of-a-task-add-no-created ()
  (gtd-flow-test--with-org "* TODO Old task without a date\n"
    (org-todo "NEXT")
    (should-not (org-entry-get nil "CREATED"))))

(ert-deftest gtd-flow-next-on-an-uncarved-task-does-not-block ()
  (gtd-flow-test--with-org "* TODO Rough idea\n"
    (org-todo "NEXT")
    (should (equal (org-get-todo-state) "NEXT"))))

(provide 'gtd-flow-test)
;;; gtd-flow-test.el ends here
