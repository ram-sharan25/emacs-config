;;; brain-roam-ids-test.el --- IDs recorded from files changed elsewhere -*- lexical-binding: t; -*-

;; Run: cd ~/.emacs.d && /Applications/Emacs.app/Contents/MacOS/Emacs -Q --batch \
;;        -L modules/personal -l tests/brain-roam-ids-test.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'org)
(require 'org-id)
(require 'brain-roam-ids)

(defmacro brain-roam-ids-test--with-brain (&rest body)
  "Run BODY with a temp brain as the scan root and a fresh ID table; `root' is the brain."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "brain-ids-" t)))
          (my/org-id-scan-root root)
          (org-id-track-globally t)
          (org-id-locations-file (expand-file-name ".org-id-locations" root))
          (org-id-locations (make-hash-table :test #'equal))
          (org-id-files nil))
     (unwind-protect (progn ,@body)
       (dolist (b (buffer-list))
         (when (and (buffer-file-name b) (string-prefix-p root (buffer-file-name b)))
           (kill-buffer b)))
       (delete-directory root t))))

(defun brain-roam-ids-test--write (root rel text)
  (let ((f (expand-file-name rel root)))
    (make-directory (file-name-directory f) t)
    (with-temp-file f (insert text))
    f))

(ert-deftest brain-roam-ids-opening-a-file-records-its-ids ()
  (brain-roam-ids-test--with-brain
    (puthash "OLD-ID" "~/elsewhere.org" org-id-locations)
    (let ((f (brain-roam-ids-test--write root "gtd/inbox.org"
                                         "* TODO A\n:PROPERTIES:\n:ID:       aaaa-1111\n:END:\n* B\n  :PROPERTIES:\n  :ID: bbbb-2222\n  :END:\n")))
      (find-file-noselect f)
      (should (equal (gethash "aaaa-1111" org-id-locations) (abbreviate-file-name f)))
      (should (equal (gethash "bbbb-2222" org-id-locations) (abbreviate-file-name f)))
      ;; added to the table, never rebuilt
      (should (equal (gethash "OLD-ID" org-id-locations) "~/elsewhere.org")))))

(ert-deftest brain-roam-ids-a-reread-after-sync-records-the-new-id ()
  (brain-roam-ids-test--with-brain
    (let* ((f (brain-roam-ids-test--write root "gtd/fleeting_notes.org" "* Old note\n:PROPERTIES:\n:ID: cccc-3333\n:END:\n"))
           (buf (find-file-noselect f)))
      (should-not (gethash "dddd-4444" org-id-locations))
      ;; Syncthing brings a note the phone made
      (with-temp-file f (insert "* Old note\n:PROPERTIES:\n:ID: cccc-3333\n:END:\n* From the phone\n:PROPERTIES:\n:ID: dddd-4444\n:END:\n"))
      (with-current-buffer buf (revert-buffer t t t))
      (should (equal (gethash "dddd-4444" org-id-locations) (abbreviate-file-name f))))))

(ert-deftest brain-roam-ids-files-outside-or-excluded-are-left-alone ()
  (brain-roam-ids-test--with-brain
    (let ((out (make-temp-file "not-brain-" nil ".org" "* X\n:PROPERTIES:\n:ID: eeee-5555\n:END:\n"))
          (ex (brain-roam-ids-test--write root "output/report.org" "* Y\n:PROPERTIES:\n:ID: ffff-6666\n:END:\n")))
      (unwind-protect
          (progn
            (find-file-noselect out)
            (find-file-noselect ex)
            (should-not (gethash "eeee-5555" org-id-locations))
            (should-not (gethash "ffff-6666" org-id-locations)))
        (kill-buffer (get-file-buffer out))
        (delete-file out)))))

;;; brain-roam-ids-test.el ends here
