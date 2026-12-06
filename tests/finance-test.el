;;; finance-test.el --- Tests for finance.el -*- lexical-binding: t; -*-

;; Run: cd ~/.emacs.d && /Applications/Emacs.app/Contents/MacOS/Emacs -Q --batch \
;;        -L modules/personal -l tests/finance-test.el -f ert-run-tests-batch-and-exit
;; Every test works in a temporary copy of tests/finance-fixtures/finance.journal;
;; the real Brain ledger is never touched.  Plan: ~/Stillness/Agent_Stuffs/Plans/hledger-finance/

(require 'ert)
(require 'cl-lib)
;; Use the installed ledger-mode, as the config does, without package-initialize.
(when-let ((dir (car (file-expand-wildcards
                      (expand-file-name "elpa/ledger-mode-*" user-emacs-directory)))))
  (add-to-list 'load-path dir))
(require 'finance)

(defconst finance-test--fixtures
  (expand-file-name "finance-fixtures/" (file-name-directory (or load-file-name buffer-file-name))))

(defconst finance-test--rules
  (or (getenv "FINANCE_RULES_DIR")
      (expand-file-name "rules/" (default-value 'my/finance-dir)))
  "The real import rules, copied into each test ledger (read, never written).")

(defmacro finance-test--with-ledger (host &rest body)
  "Run BODY with a fresh temporary ledger as `my/finance-dir', on HOST.
Binds `dir' to the ledger directory."
  (declare (indent 1))
  `(let* ((dir (file-name-as-directory (make-temp-file "finance-test-" t)))
          (my/finance-dir dir))
     (unwind-protect
         (cl-letf (((symbol-function 'system-name) (lambda () ,host)))
           (copy-file (expand-file-name "finance.journal" finance-test--fixtures) dir)
           (dolist (d '("mac" "air" "phone"))
             (with-temp-file (expand-file-name (concat d ".journal") dir)
               (insert "; " d " journal (test)\n")))
           (make-directory (expand-file-name "matched" dir))
           (copy-directory finance-test--rules (expand-file-name "rules" dir))
           ,@body)
       (delete-directory dir t))))

(defun finance-test--read (file)
  "Contents of FILE in the test ledger."
  (with-temp-buffer
    (insert-file-contents-literally (expand-file-name file my/finance-dir))
    (buffer-string)))

(defun finance-test--write (file text)
  (with-temp-file (expand-file-name file my/finance-dir) (insert text)))

(defun finance-test--entry (&rest overrides)
  (append overrides
          (list :date "2026-11-16" :payee "Shell" :cents 4210
                :account "expenses:transport" :paid-from "liabilities:card:discover"
                :kind "expense")))

(defconst finance-test--phone
  (concat "2026-11-10 Costco  ; id:c1, source:phone, kind:bill\n"
          "    expenses:groceries        $40.12\n"
          "    assets:splitwise          $78.55\n"
          "    liabilities:card:chase  $-118.67\n\n"
          "2026-11-12 Shell  ; id:s1, source:phone, kind:expense\n"
          "    expenses:transport        $30.00\n"
          "    liabilities:card:discover  $-30.00\n\n"
          "2026-11-14 Costco  ; id:c2, source:phone, kind:expense\n"
          "    expenses:groceries        $12.00\n"
          "    liabilities:card:chase  $-12.00\n\n"
          "2026-11-15 Shell  ; id:s2, source:phone, kind:expense\n"
          "    expenses:transport        $45.50\n"
          "    assets:cash               $-45.50\n\n"
          "2026-11-16 Spotify  ; id:sp, source:phone, kind:expense\n"
          "    expenses:subscriptions:spotify  $3.00\n"
          "    liabilities:card:chase  $-3.00\n"))

;;; Device

(ert-deftest finance-device-from-host ()
  (should (equal (my/finance-device "essc-rimal26-m") "mac"))
  (should (equal (my/finance-device "essc-rimal26-m.local") "mac"))
  (should (equal (my/finance-device "still_ness-air") "air"))
  (should-error (my/finance-device "ghar") :type 'user-error)
  (should-error (my/finance-device "phone") :type 'user-error))

(ert-deftest finance-journal-is-this-devices ()
  (finance-test--with-ledger "still_ness-air"
    (should (equal (my/finance-journal) (expand-file-name "air.journal" dir))))
  (finance-test--with-ledger "essc-rimal26-m"
    (should (equal (my/finance-journal) (expand-file-name "mac.journal" dir)))))

(ert-deftest finance-dir-is-under-brain-trackers ()
  (should (equal (default-value 'my/finance-dir)
                 (expand-file-name "Trackers/finance/" my/brain-dir))))

(ert-deftest finance-refuses-to-write-on-unknown-host ()
  (finance-test--with-ledger "ghar"
    (let ((before (mapcar #'finance-test--read '("mac.journal" "air.journal" "phone.journal"))))
      (should-error (my/finance-add-entry (finance-test--entry)) :type 'user-error)
      (should-error (my/finance-run-import (list (expand-file-name "discover.csv" finance-test--fixtures)))
                    :type 'user-error)
      (should (equal before (mapcar #'finance-test--read '("mac.journal" "air.journal" "phone.journal")))))))

;;; Entry text

(ert-deftest finance-entry-text-format ()
  (should (equal (my/finance-entry-text
                  (finance-test--entry :id "7f3c2a90-0000-4000-8000-000000000001" :source "mac"))
                 (concat "2026-11-16 Shell  ; id:7f3c2a90-0000-4000-8000-000000000001, source:mac, kind:expense\n"
                         ;; amounts end at column 52, as the import script writes them
                         "    expenses:transport                        $42.10\n"
                         "    liabilities:card:discover                $-42.10\n"))))

(ert-deftest finance-entry-text-note-and-receipt ()
  (let ((text (my/finance-entry-text
               (finance-test--entry :id "abc" :source "air" :kind "purchase"
                                    :note "new tyres, front\n and back"
                                    :receipt "receipts/2026/11/2026-11-16-shell-abc.jpg"
                                    :cents 123456 :account "expenses:car"))))
    (should (equal (split-string text "\n" t)
                   '("2026-11-16 Shell  ; id:abc, source:air, kind:purchase, receipt:receipts/2026/11/2026-11-16-shell-abc.jpg"
                     "    ; note: new tyres, front and back"
                     "    expenses:car                            $1234.56"
                     "    liabilities:card:discover              $-1234.56")))))

(ert-deftest finance-entry-text-cleans-payee ()
  (should (string-prefix-p "2026-11-16 A,B/C  ;"
                           (my/finance-entry-text (finance-test--entry :payee " A;B|C\n" :id "x" :source "mac"))))
  (should (string-prefix-p "2026-11-16 Unknown  ;"
                           (my/finance-entry-text (finance-test--entry :payee "" :id "x" :source "mac")))))

(ert-deftest finance-parse-amount ()
  (should (= (my/finance--parse-amount "42.1") 4210))
  (should (= (my/finance--parse-amount "$1,042.10") 104210))
  (should (= (my/finance--parse-amount "7") 700))
  (should (= (my/finance--parse-amount "0.05") 5))
  (dolist (bad '("" "abc" "-5" "0" "0.00" "1.234" "1e3"
                 ;; a comma as decimal mark must never multiply the amount (review 2026-11-17)
                 "12,50" "1,2,3" ",5" "1,00.00" "12,5"))
    (should-error (my/finance--parse-amount bad) :type 'user-error))
  (should (= (my/finance--parse-amount "1,234,567.89") 123456789)))

(ert-deftest finance-entry-text-note-cannot-form-tags ()
  "A note like \"kind:opening\" must not become a tag hledger reads (review 2026-11-17)."
  (let ((text (my/finance-entry-text
               (finance-test--entry :id "abc" :source "mac" :note "x, kind:opening, id:zzz"))))
    (should (string-match-p "^    ; note: x, kind :opening, id :zzz$" text))))

(ert-deftest finance-entry-text-payee-cannot-set-status-or-code ()
  (dolist (p '("* Shell" "! Shell" "*Shell"))
    (should (string-prefix-p "2026-11-16 Shell  ;"
                             (my/finance-entry-text (finance-test--entry :payee p :id "x" :source "mac")))))
  (should (string-prefix-p "2026-11-16 123) Code  ;"
                           (my/finance-entry-text (finance-test--entry :payee "(123) Code" :id "x" :source "mac")))))

(ert-deftest finance-money ()
  (should (equal (my/finance--money 4210) "42.10"))
  (should (equal (my/finance--money -5) "-0.05"))
  (should (equal (my/finance--money 0) "0.00")))

(ert-deftest finance-uuid-is-v4 ()
  (let ((ids (cl-loop repeat 50 collect (my/finance--uuid))))
    (dolist (id ids)
      (should (string-match-p "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}\\'" id)))
    (should (= (length (delete-dups ids)) 50))))

;;; Adding

(ert-deftest finance-add-entry-writes-device-journal-and-checks ()
  (finance-test--with-ledger "essc-rimal26-m"
    (let ((text (my/finance-add-entry (finance-test--entry))))
      (should (string-match "\\`2026-11-16 Shell  ; id:\\([-0-9a-f]\\{36\\}\\), source:mac, kind:expense\n" text))
      (should (equal (finance-test--read "mac.journal") (concat "; mac journal (test)\n\n" text)))
      (should (equal (finance-test--read "air.journal") "; air journal (test)\n"))
      (let ((e (car (last (my/finance-entries)))))
        (should (equal (plist-get e :payee) "Shell"))
        (should (equal (plist-get e :amount) 4210))
        (should (equal (plist-get e :file) "mac.journal")))
      (my/finance-add-entry (finance-test--entry :payee "Second"))
      (should (string-match-p "\n\n2026-11-16 Second  ; id:" (finance-test--read "mac.journal")))
      (should (eq 0 (car (my/finance--hledger "check" "accounts")))))))

(ert-deftest finance-add-entry-appends-after-missing-newline ()
  (finance-test--with-ledger "essc-rimal26-m"
    (finance-test--write "mac.journal" "; no newline at end")
    (my/finance-add-entry (finance-test--entry))
    (should (string-prefix-p "; no newline at end\n\n2026-11-16 Shell" (finance-test--read "mac.journal")))))

(ert-deftest finance-add-entry-undoes-on-failed-check ()
  (finance-test--with-ledger "essc-rimal26-m"
    (let ((before (finance-test--read "mac.journal")))
      (let ((err (should-error (my/finance-add-entry (finance-test--entry :account "expenses:not-declared"))
                               :type 'user-error)))
        (should (string-match-p "check failed" (cadr err)))
        (should (string-match-p "expenses:not-declared" (cadr err))))
      (should (equal (finance-test--read "mac.journal") before)))))

(ert-deftest finance-add-entry-undo-removes-receipt ()
  (finance-test--with-ledger "essc-rimal26-m"
    (let ((src (make-temp-file "receipt-" nil ".pdf" "pdf bytes"))
          (my/finance-magick nil))
      (unwind-protect
          (progn
            (should-error (my/finance-add-entry (finance-test--entry :account "expenses:nope") src))
            (should-not (directory-files-recursively (expand-file-name "receipts" dir) ".")))
        (delete-file src)))))

(ert-deftest finance-add-entry-refuses-broken-ledger ()
  (finance-test--with-ledger "essc-rimal26-m"
    (finance-test--write "phone.journal" "2026-11-01 broken\n    expenses:misc  $1\n    assets:cash  $2\n")
    (let ((before (finance-test--read "mac.journal")))
      (should-error (my/finance-add-entry (finance-test--entry)) :type 'user-error)
      (should (equal (finance-test--read "mac.journal") before)))))

(ert-deftest finance-add-entry-refuses-modified-buffer ()
  (finance-test--with-ledger "essc-rimal26-m"
    (let ((buf (find-file-noselect (expand-file-name "mac.journal" dir))))
      (unwind-protect
          (progn
            (with-current-buffer buf (goto-char (point-max)) (insert "unsaved"))
            (should-error (my/finance-add-entry (finance-test--entry)) :type 'user-error)
            (with-current-buffer buf (set-buffer-modified-p nil) (revert-buffer t t t))
            (my/finance-add-entry (finance-test--entry))
            ;; the open buffer shows the new entry
            (with-current-buffer buf (should (string-match-p "2026-11-16 Shell" (buffer-string)))))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf)))))

(ert-deftest finance-add-entry-with-receipt-links-it ()
  (finance-test--with-ledger "still_ness-air"
    (let ((src (make-temp-file "receipt-" nil ".pdf" "pdf bytes"))
          (my/finance-magick nil))
      (unwind-protect
          (let* ((text (my/finance-add-entry (finance-test--entry :id "0badc0de-1111-4111-8111-111111111111"
                                                                  :payee "Best Buy!" :kind "purchase")
                                             src))
                 (rel "receipts/2026/11/2026-11-16-best-buy-0badc0de.pdf"))
            (should (string-match-p (concat ", receipt:" (regexp-quote rel) "\n") text))
            (should (equal (finance-test--read rel) "pdf bytes"))
            (should (string-match-p "source:air, kind:purchase" (finance-test--read "air.journal"))))
        (delete-file src)))))

(ert-deftest finance-receipt-shrunk-below-600kb ()
  (skip-unless my/finance-magick)
  (finance-test--with-ledger "essc-rimal26-m"
    (let ((src (make-temp-file "big-" nil ".png")))
      (unwind-protect
          (progn
            ;; random noise compresses badly: a multi-megabyte PNG
            (should (eq 0 (call-process my/finance-magick nil nil nil
                                        "-size" "3000x3000" "xc:" "+noise" "Random" src)))
            (should (> (file-attribute-size (file-attributes src)) (* 2 1024 1024)))
            (let* ((rel (my/finance-store-receipt src "2026-11-16" "Costco" "7f3c2a90-aaaa"))
                   (dest (expand-file-name rel dir)))
              (should (equal rel "receipts/2026/11/2026-11-16-costco-7f3c2a90.jpg"))
              (should (< (file-attribute-size (file-attributes dest)) (* 600 1024)))
              (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert-file-contents-literally dest nil 0 3)
                (should (equal (buffer-string) "\xff\xd8\xff")))))  ; JPEG magic
        (delete-file src)))))

;;; Completion

(ert-deftest finance-payee-candidates-and-prefill ()
  (finance-test--with-ledger "essc-rimal26-m"
    (finance-test--write "phone.journal" finance-test--phone)
    (finance-test--write "mac.journal"
                         (concat "payee Dentist\n\n"
                                 "2026-11-03 BANK THING  ; id:i1, source:import, kind:import, bank:discover, bankref:0000000000000000\n"
                                 "    expenses:misc  $1.00\n    liabilities:card:discover  $-1.00\n"))
    (let ((payees (my/finance-payees)))
      ;; two Costco and two Shell (Shell more recent), then Spotify; imports
      ;; are not counted, so those names (and a declared payee with no entry)
      ;; come last, alphabetically; the opening balances entry is left out
      (should (equal (mapcar (lambda (p) (plist-get p :name)) payees)
                     '("Shell" "Costco" "Spotify" "BANK THING" "Dentist")))
      (let ((shell (car payees)) (costco (cadr payees)))
        (should (equal (plist-get shell :count) 2))
        (should (equal (plist-get shell :paid-from) "assets:cash"))   ; last entry's
        (should (equal (plist-get shell :amount) "45.50"))
        (should (equal (plist-get shell :account) "expenses:transport"))
        ;; the split bill's total paid and its largest expense
        (should (equal (plist-get costco :amount) "12.00"))
        (should (equal (plist-get costco :paid-from) "liabilities:card:chase"))))))

(ert-deftest finance-entry-summary-of-split-bill ()
  (finance-test--with-ledger "essc-rimal26-m"
    (finance-test--write "phone.journal" finance-test--phone)
    (let ((bill (seq-find (lambda (e) (equal (plist-get e :id) "c1")) (my/finance-entries))))
      (should (equal (plist-get bill :amount) 11867))
      (should (equal (plist-get bill :paid-from) "liabilities:card:chase"))
      (should (equal (plist-get bill :account) "expenses:groceries"))
      (should (equal (plist-get bill :kind) "bill"))
      (should (equal (plist-get bill :file) "phone.journal")))))

(ert-deftest finance-account-candidates ()
  (finance-test--with-ledger "essc-rimal26-m"
    (let ((expenses (my/finance-accounts "expenses:")))
      (should (member "expenses:groceries" expenses))
      (should (member "expenses:subscriptions:onedrive" expenses))
      (should (= (length expenses) 18))
      (should-not (seq-remove (lambda (a) (string-prefix-p "expenses:" a)) expenses)))
    (dolist (a my/finance-paid-from-accounts)
      (should (member a (my/finance-accounts))))))

(ert-deftest finance-add-command-uses-prompts-and-prefill ()
  (finance-test--with-ledger "essc-rimal26-m"
    (finance-test--write "phone.journal" finance-test--phone)
    (require 'org)
    (let ((answers nil))
      ;; Payee Shell: amount, category and paid-from default to its last entry.
      (cl-letf (((symbol-function 'org-read-date) (lambda (&rest _) "2026-11-17"))
                ((symbol-function 'completing-read)
                 (lambda (prompt _coll &rest args)
                   (push prompt answers)
                   (if (string-prefix-p "Payee" prompt) "Shell" (nth 4 args))))
                ((symbol-function 'read-string)
                 (lambda (prompt &optional _i _h default &rest _)
                   (push prompt answers)
                   (if (string-prefix-p "Note" prompt) "fill up" default)))
                ((symbol-function 'read-file-name) (lambda (&rest _) "")))
        (my/finance-add))
      (should (member "Amount (default 45.50): " answers))
      (let ((text (finance-test--read "mac.journal")))
        (should (string-match-p "2026-11-17 Shell  ; id:[-0-9a-f]+, source:mac, kind:expense\n    ; note: fill up\n" text))
        (should (string-match-p "expenses:transport +\\$45\\.50\n" text))
        (should (string-match-p "assets:cash +\\$-45\\.50\n" text))))))

;;; Duplicates

(ert-deftest finance-duplicates-follow-contract ()
  (finance-test--with-ledger "essc-rimal26-m"
    (finance-test--write "phone.journal" finance-test--phone)
    ;; same date, paid-from and amount as phone's Shell s1, other file: reported
    (my/finance-add-entry (finance-test--entry :date "2026-11-12" :cents 3000 :payee "Shell gas"))
    ;; same as phone's Costco c2 but a different card: not reported
    (my/finance-add-entry (finance-test--entry :date "2026-11-14" :cents 1200 :paid-from "assets:cash"))
    ;; an import that looks the same as Spotify: not reported
    (write-region (concat "\n2026-11-16 SPOTIFY  ; id:i2, source:import, kind:import, bank:chase-card, bankref:1111111111111111\n"
                          "    expenses:subscriptions:spotify  $3.00\n    liabilities:card:chase  $-3.00\n")
                  nil (expand-file-name "mac.journal" dir) t 'silent)
    ;; two entries in the same file: not reported
    (my/finance-add-entry (finance-test--entry :date "2026-11-20" :payee "A"))
    (my/finance-add-entry (finance-test--entry :date "2026-11-20" :payee "B"))
    (let ((pairs (my/finance-duplicate-pairs (my/finance-entries))))
      (should (= (length pairs) 1))
      (should (equal (sort (mapcar (lambda (e) (plist-get e :payee)) (car pairs)) #'string<)
                     '("Shell" "Shell gas")))
      (should (equal (sort (mapcar (lambda (e) (plist-get e :file)) (car pairs)) #'string<)
                     '("mac.journal" "phone.journal"))))
    (should (= 1 (length (my/finance-duplicates))))
    (should (string-match-p "1 possible duplicate" (with-current-buffer "*Finance duplicates*" (buffer-string))))))

;;; Import from Emacs

(ert-deftest finance-import-runs-script-and-shows-summary ()
  (finance-test--with-ledger "essc-rimal26-m"
    (finance-test--write "phone.journal" finance-test--phone)
    (let* ((my/finance-import-script (expand-file-name "../../scripts/finance-import.py" finance-test--fixtures))
           (csv (expand-file-name "chase-card.csv" finance-test--fixtures))
           (buf (find-file-noselect (expand-file-name "mac.journal" dir))))
      (unwind-protect
          (progn
            ;; dry run first: nothing written
            (let ((s (my/finance-import (list csv) t)))
              (should (eq (alist-get 'dry_run s) t))
              (should (equal (finance-test--read "mac.journal") "; mac journal (test)\n")))
            (should (string-match-p "DRY RUN" (with-current-buffer "*Finance import*" (buffer-string))))
            (let* ((s (my/finance-import (list csv)))
                   (totals (alist-get 'totals s)))
              (should (equal (alist-get 'rows totals) 9))
              ;; phone's Spotify (11-16) is the card's SPOTIFY row (11-12): matched
              (should (equal (alist-get 'added totals) 8))
              (should (equal (alist-get 'matched totals) 1))
              (should (equal (alist-get 'transfers totals) 1)))
            (with-current-buffer "*Finance import*"
              (should (string-match-p "^Added (8)" (buffer-string)))
              (should (string-match-p "^Matched .*(1)\n  2026-11-12 +-3.00  SPOTIFY USA +-> 2026-11-16 Spotify (phone.journal)"
                                      (buffer-string)))
              (should (string-match-p "COSTCO WHSE #0123 +expenses:groceries" (buffer-string)))
              (should (string-match-p "Payment Thank You-Mobile +assets:bank:chase-checking  (transfer)"
                                      (buffer-string))))
            ;; the open journal buffer was revisited
            (with-current-buffer buf
              (should (string-match-p "source:import, kind:import, bank:chase-card" (buffer-string))))
            ;; again: everything skipped
            (should (equal (alist-get 'skipped (alist-get 'totals (my/finance-import (list csv)))) 9)))
        (kill-buffer buf)))))

(ert-deftest finance-import-refuses-modified-journal-before-writing ()
  (finance-test--with-ledger "essc-rimal26-m"
    (let* ((my/finance-import-script (expand-file-name "../../scripts/finance-import.py" finance-test--fixtures))
           (csv (expand-file-name "discover.csv" finance-test--fixtures))
           (before (finance-test--read "mac.journal"))
           (buf (find-file-noselect (expand-file-name "mac.journal" dir))))
      (unwind-protect
          (progn
            (with-current-buffer buf (goto-char (point-max)) (insert "; unsaved edit\n"))
            ;; A dry run leaves the modified buffer alone.
            (my/finance-import (list csv) t)
            (should-error (my/finance-import (list csv)) :type 'user-error)
            (should (equal before (finance-test--read "mac.journal")))
            (should-not (directory-files (expand-file-name "matched" dir) nil "\\.csv\\'"))
            (with-current-buffer buf
              (should (buffer-modified-p))
              (should (string-match-p "unsaved edit" (buffer-string)))))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf)))))

(ert-deftest finance-import-error-is-a-user-error ()
  (finance-test--with-ledger "essc-rimal26-m"
    (let ((my/finance-import-script (expand-file-name "../../scripts/finance-import.py" finance-test--fixtures))
          (before (finance-test--read "mac.journal")))
      (let ((err (should-error (my/finance-run-import
                                (list (expand-file-name "malformed-chase-card.csv" finance-test--fixtures)))
                               :type 'user-error)))
        (should (string-match-p "malformed-chase-card.csv: hledger could not read it" (cadr err))))
      (should (equal (finance-test--read "mac.journal") before)))))

(ert-deftest finance-csv-candidates-newest-first ()
  (let ((d (make-temp-file "csvs-" t)))
    (unwind-protect
        (progn
          (dolist (f '("old.csv" "new.csv" "notes.txt"))
            (write-region "" nil (expand-file-name f d)))
          (set-file-times (expand-file-name "old.csv" d) (encode-time '(0 0 0 1 1 2026)))
          (should (equal (mapcar #'file-name-nondirectory (my/finance--csv-candidates d))
                         '("new.csv" "old.csv"))))
      (delete-directory d t))))

;;; Reports

(ert-deftest finance-reports-run-hledger ()
  (finance-test--with-ledger "essc-rimal26-m"
    (finance-test--write "phone.journal" finance-test--phone)
    (with-current-buffer (my/finance-balances)
      (should (derived-mode-p 'my/finance-report-mode))
      (should (string-match-p "liabilities:card:chase" (buffer-string)))
      (should (string-match-p "assets:splitwise" (buffer-string))))
    (with-current-buffer (my/finance-budget)
      (should (string-match-p "--budget -p thismonth" (buffer-string))))
    (with-current-buffer (my/finance-register "expenses:groceries")
      (should (string-match-p "Costco" (buffer-string)))
      (should-not (string-match-p "Shell" (buffer-string))))))

(ert-deftest finance-budget-shows-caps ()
  (finance-test--with-ledger "essc-rimal26-m"
    (finance-test--write "phone.journal" finance-test--phone)
    (let ((out (my/finance--hledger-ok "balance" "--budget" "-p" "2026-11" "^expenses")))
      (should (string-match-p "expenses:groceries.*\\$52\\.12.*\\$250" out)))))

(ert-deftest finance-dashboard-opens-file ()
  (let ((my/finance-dir (file-name-as-directory (make-temp-file "fin-" t))))
    (unwind-protect
        (progn
          (my/finance-dashboard)
          (should (equal buffer-file-name (expand-file-name "dashboard.org" my/finance-dir)))
          (kill-buffer))
      (delete-directory my/finance-dir t))))

(ert-deftest finance-ledger-mode-for-journals ()
  (should (equal (cdr (assoc "\\.journal\\'" auto-mode-alist)) 'ledger-mode)))

(ert-deftest finance-ledger-mode-report-uses-hledger-on-whole-ledger ()
  (finance-test--with-ledger "essc-rimal26-m"
    (finance-test--write "phone.journal" finance-test--phone)
    (let ((buf (find-file-noselect (expand-file-name "mac.journal" dir))))
      (unwind-protect
          (with-current-buffer buf
            (should (derived-mode-p 'ledger-mode))
            (should (equal ledger-master-file (expand-file-name "finance.journal" dir)))
            (should (equal ledger-binary-path my/finance-hledger))
            (ledger-report "balances" nil)
            ;; mac.journal is empty: the phone's cards show only if the report
            ;; ran on finance.journal (chase: opening -200 + phone -133.67)
            (with-current-buffer ledger-report-buffer-name
              (should (string-match-p "liabilities:card:discover" (buffer-string)))
              (should (string-match-p "\\$-333\\.67 +liabilities:card:chase" (buffer-string)))))
        (kill-buffer buf)
        (when (get-buffer ledger-report-buffer-name) (kill-buffer ledger-report-buffer-name))))))

(provide 'finance-test)
;;; finance-test.el ends here
