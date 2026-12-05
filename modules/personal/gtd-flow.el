;;; gtd-flow.el --- Backlog, this week, stale and paused: the task flow -*- lexical-binding: t; -*-

;;; Commentary:
;; The week's flow, on top of the keywords in gtd-config.el:
;;   TODO         backlog: exists, not promised
;;   NEXT         promised for this week; carved (OUTCOME, NEEDS, Effort)
;;   IN-PROGRESS  the sitting being clocked now
;; A project file is paused by one line, "#+PROPERTY: PROJECT_STATUS paused";
;; its tasks stay where they are and leave the backlog views.  A backlog TODO
;; with no timestamp newer than `my/stale-days' is stale: it leaves the
;; backlog views and shows only in the weekly review, to be kept, moved to
;; someday or canceled.  Nothing here moves or rewrites a task by itself.
;;
;; Loads with only `org' (no other package), so the tests run in emacs -Q.
;; Tests: tests/gtd-flow-test.el

;;; Code:

(require 'org)
(require 'org-agenda)
(require 'seq)

(defconst my/project-status-property "PROJECT_STATUS"
  "File property that holds a project's status; only \"paused\" has a meaning.")

(defconst my/stale-days 90
  "A backlog TODO with no timestamp newer than this many days is stale.")

(defconst my/carve-properties '("OUTCOME" "NEEDS" "Effort")
  "What a task needs before it is NEXT (README.org of Brain, \"Sittings\").")

;;; Paused projects

(defun my/project-paused-p ()
  "Non-nil when the entry at point is in a paused project file."
  (equal (org-entry-get nil my/project-status-property t) "paused"))

(defun my/project-file-paused-p ()
  "Non-nil when the current buffer has the paused line."
  (org-with-wide-buffer
   (goto-char (point-min))
   (let ((case-fold-search t))
     (re-search-forward
      (format "^#\\+PROPERTY:[ \t]+%s[ \t]+paused[ \t]*$" my/project-status-property)
      nil t))))

(defun my/project-toggle-paused ()
  "Pause or resume the project file in the current buffer.
Adds or removes the \"#+PROPERTY: PROJECT_STATUS paused\" line; no task changes."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not an Org buffer"))
  (let ((line (format "#+PROPERTY: %s paused" my/project-status-property))
        paused)
    (org-with-wide-buffer
     (goto-char (point-min))
     (let ((case-fold-search t))
       (if (my/project-file-paused-p)
           (progn
             (re-search-forward
              (format "^#\\+PROPERTY:[ \t]+%s[ \t]+paused[ \t]*\n" my/project-status-property))
             (replace-match ""))
         (setq paused t)
         ;; after the last #+PROPERTY/#+TITLE line of the header, before the first heading
         (let ((limit (save-excursion (or (re-search-forward "^\\*+ " nil t) (point-max))))
               (pos nil))
           (while (re-search-forward "^#\\+\\(?:PROPERTY\\|TITLE\\):.*\n" limit t)
             (setq pos (point)))
           (goto-char (or pos (point-min)))
           (insert line "\n")))))
    (org-set-regexps-and-options)
    (message "Project %s" (if paused "paused" "resumed"))))

;;; Stale tasks

(defun my/task-last-activity-days ()
  "Days since the newest timestamp of the entry at point, or nil when it has none.
Reads the entry's own text up to the next heading: CREATED, CLOCK lines,
state changes, SCHEDULED and DEADLINE all count."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (or (outline-next-heading) (point-max))))
          (newest nil))
      (while (re-search-forward "[[<]\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)" end t)
        (let ((day (org-time-string-to-absolute (match-string 1))))
          (when (or (null newest) (> day newest))
            (setq newest day))))
      (and newest (- (org-today) newest)))))

(defun my/task-stale-p ()
  "Non-nil when the entry at point is a TODO untouched for `my/stale-days'."
  (and (equal (org-get-todo-state) "TODO")
       (let ((days (my/task-last-activity-days)))
         (and days (> days my/stale-days)))))

;;; Agenda skip functions

(defun my/agenda--skip-entry ()
  "The position an agenda skip function returns to skip the entry at point."
  (save-excursion (or (outline-next-heading) (point-max))))

(defun my/agenda-skip-paused-or-stale ()
  "Skip tasks of paused projects and stale TODOs: what is not live backlog."
  (when (or (my/project-paused-p) (my/task-stale-p))
    (my/agenda--skip-entry)))

(defun my/agenda-skip-unless-stale ()
  "Keep only stale TODOs of projects that are not paused."
  (unless (and (my/task-stale-p) (not (my/project-paused-p)))
    (my/agenda--skip-entry)))

;;; NEXT is carved; a hand-made task gets its CREATED

(defun my/next-carve-check ()
  "Say what a task that just became NEXT still lacks; never blocks."
  (when (equal org-state "NEXT")
    (when-let ((missing (seq-remove (lambda (p) (org-entry-get nil p))
                                    my/carve-properties)))
      (let ((text (format "NEXT without %s: carve it before the sitting"
                          (mapconcat #'identity missing ", "))))
        (run-with-idle-timer 0 nil #'message "%s" text)))))

(defun my/stamp-created-on-new-task ()
  "Give a heading that just became a task a CREATED property, if it has none.
Capture templates write their own; this covers tasks made by hand, so
every task can be aged by `my/task-stale-p'."
  (when (and (member org-last-state '(nil ""))
             (member org-state org-not-done-keywords)
             (not (org-entry-get nil "CREATED")))
    (org-entry-put nil "CREATED" (format-time-string "[%Y-%m-%d %a %H:%M]"))))

(add-hook 'org-after-todo-state-change-hook #'my/next-carve-check)
(add-hook 'org-after-todo-state-change-hook #'my/stamp-created-on-new-task)

(provide 'gtd-flow)
;;; gtd-flow.el ends here
