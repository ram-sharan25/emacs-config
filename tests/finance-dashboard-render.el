;;; finance-dashboard-render.el --- Run every block of a copy of dashboard.org -*- lexical-binding: t; -*-

;; Run: FINANCE_DIR=<a finance folder> DASHBOARD_OUT=<file.org> \
;;      /Applications/Emacs.app/Contents/MacOS/Emacs -Q --batch -l tests/finance-dashboard-render.el
;; Copies FINANCE_DIR/dashboard.org beside a temporary copy of the ledger,
;; runs all its blocks, and writes the result to DASHBOARD_OUT.  The folder
;; given is only read.  Exits non-zero if a block fails or prints nothing.

(require 'org)
(require 'ob-shell)

(setq org-confirm-babel-evaluate nil)
(add-to-list 'exec-path "/opt/homebrew/bin")
(setenv "PATH" (concat "/opt/homebrew/bin:" (getenv "PATH")))

(let* ((src (file-name-as-directory (or (getenv "FINANCE_DIR") (error "Set FINANCE_DIR"))))
       (out (or (getenv "DASHBOARD_OUT") (error "Set DASHBOARD_OUT")))
       (tmp (file-name-as-directory (make-temp-file "finance-dashboard-" t)))
       (status 1))
  (unwind-protect
      (progn
        (dolist (f (directory-files src t "\\.\\(journal\\|org\\)\\'"))
          (copy-file f tmp))
        (with-current-buffer (find-file-noselect (expand-file-name "dashboard.org" tmp))
          (org-babel-execute-buffer)
          (let ((empty 0) (blocks 0))
            (org-babel-map-src-blocks nil
              (setq blocks (1+ blocks))
              (let ((r (org-babel-where-is-src-block-result)))
                (unless (and r (save-excursion
                                 (goto-char r) (forward-line 1)
                                 (looking-at-p "^\\(: \\|#\\+begin_example\\|\\[\\[file:\\)")))
                  (setq empty (1+ empty)))))
            (write-region (point-min) (point-max) out)
            (message "Rendered %d blocks, %d without output, to %s" blocks empty out)
            (setq status (if (zerop empty) 0 1)))))
    (delete-directory tmp t))
  (kill-emacs status))
