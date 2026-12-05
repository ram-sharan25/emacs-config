;;; finance-demo.el --- Walk through finance.el on a throwaway ledger -*- lexical-binding: t; -*-

;; Run: cd ~/.emacs.d && /Applications/Emacs.app/Contents/MacOS/Emacs -Q --batch \
;;        -L modules/personal -l tests/finance-demo.el
;; Builds a temporary ledger from tests/finance-fixtures/ (never the real
;; Brain), then: adds an entry, shows a refused one being undone, imports the
;; three sample CSVs with a phone bill already in the ledger, imports them
;; again, and lists duplicates.  Prints each step's result.

(require 'cl-lib)
(when-let ((dir (car (file-expand-wildcards
                      (expand-file-name "elpa/ledger-mode-*" user-emacs-directory)))))
  (add-to-list 'load-path dir))
(require 'finance)

(defun finance-demo--step (title)
  (princ (format "\n==== %s\n" title)))

(defun finance-demo--file (file)
  (with-temp-buffer
    (insert-file-contents (expand-file-name file my/finance-dir))
    (buffer-string)))

(let* ((fixtures (expand-file-name "finance-fixtures/" (file-name-directory load-file-name)))
       ;; the real rules, read before `my/finance-dir' is rebound below
       (rules (expand-file-name "rules/" my/finance-dir))
       (my/finance-dir (file-name-as-directory (make-temp-file "finance-demo-" t)))
       (csvs (mapcar (lambda (f) (expand-file-name f fixtures))
                     '("chase-checking.csv" "chase-card.csv" "discover.csv"))))
  (unwind-protect
      (cl-letf (((symbol-function 'system-name) (lambda () "essc-rimal26-m")))
        (copy-file (expand-file-name "finance.journal" fixtures) my/finance-dir)
        (copy-directory rules (expand-file-name "rules" my/finance-dir))
        (dolist (d '("mac" "air"))
          (write-region (format "; %s journal\n" d) nil (expand-file-name (concat d ".journal") my/finance-dir)))
        (write-region (concat "; phone journal: a Costco bill split on the phone\n"
                              "2026-11-15 Costco  ; id:7f3c2a90-0000-4000-8000-00000000c057, source:phone, kind:bill\n"
                              "    ; note: eggs on me\n"
                              "    expenses:groceries                 $40.12\n"
                              "    assets:splitwise                   $78.55\n"
                              "    liabilities:card:chase           $-118.67\n")
                      nil (expand-file-name "phone.journal" my/finance-dir))
        (make-directory (expand-file-name "matched" my/finance-dir))

        (finance-demo--step (format "Device for host %s: %s; writes %s" (system-name) (my/finance-device)
                                    (file-name-nondirectory (my/finance-journal))))
        (princ (format "Device for host ghar: %S\n"
                       (condition-case err (my/finance-device "ghar") (user-error (cadr err)))))

        (finance-demo--step "Payee completion candidates (phone bill + hledger payees)")
        (dolist (p (my/finance-payees))
          (princ (format "%S\n" p)))

        (finance-demo--step "my/finance-add-entry: Shell, $42.10, transport, Discover, with a note")
        (princ (my/finance-add-entry (list :date "2026-11-16" :payee "Shell" :cents 4210
                                           :account "expenses:transport"
                                           :paid-from "liabilities:card:discover"
                                           :kind "expense" :note "full tank, road trip")))

        (finance-demo--step "my/finance-add-entry with an undeclared account: refused and undone")
        (let ((before (finance-demo--file "mac.journal")))
          (princ (format "error: %s\n"
                         (condition-case err
                             (my/finance-add-entry (list :date "2026-11-16" :payee "Typo" :cents 100
                                                         :account "expenses:grocerie"
                                                         :paid-from "assets:cash" :kind "expense"))
                           (user-error (cadr err)))))
          (princ (format "mac.journal unchanged: %s\n" (equal before (finance-demo--file "mac.journal")))))

        (finance-demo--step "my/finance-import (dry run) of checking, Chase card and Discover CSVs")
        (my/finance-import csvs t)
        (princ (with-current-buffer "*Finance import*" (buffer-string)))
        (princ (format "mac.journal unchanged by dry run: %s\n"
                       (not (string-match-p "source:import" (finance-demo--file "mac.journal")))))

        (finance-demo--step "my/finance-import: the same three CSVs for real")
        (my/finance-import csvs)
        (princ (with-current-buffer "*Finance import*" (buffer-string)))

        (finance-demo--step "matched/mac.csv")
        (princ (finance-demo--file "matched/mac.csv"))

        (finance-demo--step "mac.journal after the import (first entries)")
        (let ((text (finance-demo--file "mac.journal")))
          (princ (substring text 0 (min 2200 (length text)))))
        (princ "...\n")

        (finance-demo--step "my/finance-import again: everything skipped, nothing written")
        (let ((before (finance-demo--file "mac.journal")))
          (my/finance-import csvs)
          (princ (with-current-buffer "*Finance import*"
                   (buffer-substring (point-min) (save-excursion (goto-char (point-min))
                                                                 (forward-line 8) (point)))))
          (princ (format "mac.journal unchanged: %s\n" (equal before (finance-demo--file "mac.journal")))))

        (finance-demo--step "hledger check accounts on the whole ledger")
        (princ (format "%S\n" (my/finance--hledger "check" "accounts")))

        (finance-demo--step "my/finance-duplicates after the phone and this Mac both record a $30 Discover charge on 2026-11-12")
        (write-region (concat "\n2026-11-12 Shell  ; id:dup-phone, source:phone, kind:expense\n"
                              "    expenses:transport  $30.00\n    liabilities:card:discover  $-30.00\n")
                      nil (expand-file-name "phone.journal" my/finance-dir) t)
        (my/finance-add-entry (list :date "2026-11-12" :payee "Shell gas" :cents 3000
                                    :account "expenses:transport"
                                    :paid-from "liabilities:card:discover" :kind "expense"))
        (my/finance-duplicates)
        (princ (with-current-buffer "*Finance duplicates*" (buffer-string)))

        (finance-demo--step "my/finance-budget (report buffer)")
        (princ (with-current-buffer (my/finance--report "budget" '("balance" "--budget" "-p" "2026-11" "^expenses"))
                 (buffer-string)))
        (finance-demo--step "my/finance-balances (report buffer)")
        (princ (with-current-buffer (my/finance-balances) (buffer-string))))
    (delete-directory my/finance-dir t)))
