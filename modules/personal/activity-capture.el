;;; activity-capture.el --- C-c c t: an activity filed under an Area -*- lexical-binding: t; -*-

;;; Commentary:
;; An activity is captured straight under the Tasks heading of the Area hub
;; you pick, with its clock running, and today's agenda opens (D8: no clock
;; log).  The Area is asked in the capture target, before Org inserts the
;; entry or starts the clock, so C-g there changes nothing.
;;
;; Loads with only `org' (no other package), so the tests run in emacs -Q.
;; Tests: tests/activity-capture-test.el

;;; Code:

(require 'org-capture)
(require 'org-agenda)
(require 'paths)

(defun my/activity-capture-target ()
  "Capture target for an activity: the Tasks heading of an Area's hub.
Asks for the Area (one of `my/area-names') before Org inserts the entry
or starts its clock, so C-g here leaves the inbox and any running clock
untouched.  A hub without a Tasks heading gets one at its end."
  (let* ((area (completing-read "Area: " my/area-names nil t))
         ;; Areas/<Area>/<Area>.org, as `my/area-hub-file' in gtd-config.el.
         (hub (expand-file-name (concat area "/" area ".org") my/areas-dir)))
    (set-buffer (org-capture-target-buffer hub))
    (widen)
    (goto-char (point-min))
    (unless (re-search-forward "^\\*+ Tasks\\b" nil t)
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert "* Tasks\n")
      (forward-line -1))
    (beginning-of-line)))

(defun my/activity-open-agenda ()
  "Open today's agenda once an activity capture is filed."
  (unless org-note-abort
    (org-agenda nil "a")))

(defconst my/activity-capture-template
  '("a" "Activity" entry
    (function my/activity-capture-target)
    "* IN-PROGRESS %^{Activity}\n:PROPERTIES:\n:CREATED: %U\n:ACTIVITY_TYPE: t\n:END:"
    :clock-in t :clock-keep t :immediate-finish t :empty-lines 1
    :after-finalize my/activity-open-agenda)
  "The `org-capture-templates' entry behind C-c c t.")

(provide 'activity-capture)
;;; activity-capture.el ends here
