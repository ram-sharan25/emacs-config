;;; finance.el --- hledger finance ledger: entries, imports, reports -*- lexical-binding: t; -*-

;;; Commentary:
;; The ledger is Brain/Trackers/finance/finance.journal, which includes one
;; journal per writer: mac.journal, air.journal (these laptops) and
;; phone.journal (the server).  Emacs writes only this device's journal.
;;
;;   my/finance-add         add an expense or purchase, with completion
;;   my/finance-import      import bank CSVs (scripts/finance-import.py)
;;   my/finance-budget      this month against the caps
;;   my/finance-balances    cards, bank, cash, Splitwise
;;   my/finance-register    postings matching a query
;;   my/finance-duplicates  same date, paid-from and amount in two files
;;   my/finance-dashboard   open dashboard.org (Org Babel + gnuplot)
;;
;; Entry format, tags and import rules: the contract in
;; ~/Stillness/Agent_Stuffs/Plans/hledger-finance/artifacts/contract.org

;;; Code:

(require 'paths)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'org)

;;; Files and device

(defvar my/finance-dir (expand-file-name "finance/" my/trackers-dir)
  "Brain/Trackers/finance/: the ledger, rules, receipts, matched rows.")

(defvar my/finance-hledger
  (or (executable-find "hledger") "/opt/homebrew/bin/hledger")
  "The hledger binary.")

(defvar my/finance-python (or (executable-find "python3") "python3")
  "Python 3 used to run `my/finance-import-script'.")

(defvar my/finance-magick (executable-find "magick")
  "ImageMagick's magick binary for shrinking receipts, or nil to copy as is.")

(defconst my/finance-import-script
  (expand-file-name "scripts/finance-import.py" user-emacs-directory)
  "Matches bank CSV rows to entries and appends the rest; prints JSON.")

(defvar my/finance-csv-dir "~/Downloads/"
  "Where `my/finance-import' looks for bank CSVs.")

(defvar my/finance-devices
  '(("essc-rimal26-m" . "mac")
    ("still_ness-air" . "air"))
  "Host name to device name.  Each device writes only <device>.journal.")

(defconst my/finance-paid-from-accounts
  '("liabilities:card:chase" "liabilities:card:discover"
    "assets:bank:chase-checking" "assets:cash" "assets:splitwise")
  "Accounts money leaves from; splitwise means a housemate paid and I owe.")

(defconst my/finance-receipt-max-bytes (* 600 1024)
  "Receipts are shrunk below this size.")

(defun my/finance-device (&optional host)
  "Return this device's name (mac or air) for HOST, default `system-name'.
Signal an error on any other host, so nothing writes another device's file."
  (let* ((host (car (split-string (or host (system-name)) "\\.")))
         (device (cdr (assoc host my/finance-devices))))
    (or device
        (user-error "Finance: unknown host %s; add it to `my/finance-devices'" host))))

(defun my/finance-journal ()
  "Return this device's journal file."
  (expand-file-name (concat (my/finance-device) ".journal") my/finance-dir))

(defun my/finance-main-journal ()
  "Return finance.journal, which includes every device's journal."
  (expand-file-name "finance.journal" my/finance-dir))

;;; ledger-mode, with hledger as the binary

(defun my/finance--ledger-setup ()
  "Point ledger-mode's reports at finance.journal for files in the ledger."
  (when (and buffer-file-name
             (file-in-directory-p buffer-file-name my/finance-dir))
    (setq-local ledger-master-file (my/finance-main-journal))))

(use-package ledger-mode
  :mode ("\\.journal\\'" . ledger-mode)
  :hook (ledger-mode . my/finance--ledger-setup)
  :custom
  (ledger-binary-path my/finance-hledger)
  (ledger-mode-should-check-version nil)
  (ledger-default-date-format "%Y-%m-%d")
  (ledger-report-auto-width nil)
  (ledger-report-links-in-register nil)
  (ledger-report-use-native-highlighting nil)
  ;; Commands hledger understands; %(ledger-file) is the master file above.
  (ledger-reports
   '(("budget" "%(binary) -f %(ledger-file) balance --budget -p thismonth ^expenses")
     ("balances" "%(binary) -f %(ledger-file) balance ^assets ^liabilities")
     ("expenses" "%(binary) -f %(ledger-file) balance ^expenses -M -b '5 months ago'")
     ("register" "%(binary) -f %(ledger-file) register")
     ("account" "%(binary) -f %(ledger-file) register %(account)")
     ("payee" "%(binary) -f %(ledger-file) register payee:%(payee)"))))

;;; hledger

(defun my/finance--hledger (&rest args)
  "Run hledger on finance.journal with ARGS; return (EXIT-CODE . OUTPUT)."
  (with-temp-buffer
    (let ((code (apply #'call-process my/finance-hledger nil t nil
                       "-f" (my/finance-main-journal) args)))
      (cons code (string-trim-right (buffer-string))))))

(defun my/finance--hledger-ok (&rest args)
  "Run hledger with ARGS; return its output or signal its error."
  (pcase-let ((`(,code . ,out) (apply #'my/finance--hledger args)))
    (unless (eq code 0)
      (user-error "hledger %s failed:\n%s" (string-join args " ") out))
    out))

(defun my/finance--cents (amounts)
  "Sum the dollar AMOUNTS (hledger JSON) in integer cents."
  (let ((total 0))
    (dolist (a amounts total)
      (let-alist a
        (setq total (+ total (round (* .aquantity.decimalMantissa 100)
                                    (expt 10 .aquantity.decimalPlaces))))))))

(defun my/finance--money (cents)
  "Format CENTS as an amount without the dollar sign, e.g. 4210 -> \"42.10\"."
  (format "%s%d.%02d" (if (< cents 0) "-" "") (/ (abs cents) 100) (% (abs cents) 100)))

(defun my/finance--entry (txn)
  "Summarise hledger JSON transaction TXN as a plist.
:paid-from is the paid-from account with the most negative posting and
:amount (cents, positive) what left it; :account is the largest expense."
  (let-alist txn
    (let* ((tags (mapcar (lambda (tg) (cons (car tg) (cadr tg))) .ttags))
           (postings (mapcar (lambda (p)
                               (let-alist p (cons .paccount (my/finance--cents .pamount))))
                             .tpostings))
           (from (car (sort (seq-filter (lambda (p) (and (member (car p) my/finance-paid-from-accounts)
                                                        (< (cdr p) 0)))
                                        postings)
                            (lambda (a b) (< (cdr a) (cdr b))))))
           (expense (car (sort (seq-filter (lambda (p) (and (string-prefix-p "expenses:" (car p))
                                                           (> (cdr p) 0)))
                                           postings)
                               (lambda (a b) (> (cdr a) (cdr b)))))))
      (list :date .tdate :payee .tdescription
            :id (alist-get "id" tags nil nil #'equal)
            :kind (alist-get "kind" tags nil nil #'equal)
            :source (alist-get "source" tags nil nil #'equal)
            :file (file-name-nondirectory (alist-get 'sourceName (car .tsourcepos)))
            :account (car expense)
            :paid-from (car from)
            :amount (and from (- (cdr from)))
            :postings postings))))

(defun my/finance-entries ()
  "Return every transaction in the ledger as `my/finance--entry' plists, in order."
  (mapcar #'my/finance--entry
          (json-parse-string (my/finance--hledger-ok "print" "-O" "json")
                             :object-type 'alist :array-type 'list :null-object nil)))

(defun my/finance-accounts (&optional prefix)
  "Return the declared accounts, only those under PREFIX when given."
  (seq-filter (lambda (a) (or (null prefix) (string-prefix-p prefix a)))
              (split-string (my/finance--hledger-ok "accounts" "--declared") "\n" t)))

;;; Completion

(defun my/finance-payees (&optional entries)
  "Return payee plists for completion, most used then most recent first.
Each has :name :count and, from the payee's last entry, :account :paid-from
:amount.  ENTRIES default to `my/finance-entries'.  Imports and transfers
are not counted, so their bank-style names come last, alphabetically, with
the names only `hledger payees' knows; opening balances are left out."
  (let ((table (make-hash-table :test #'equal))
        (order 0)
        openings)
    (dolist (e (or entries (my/finance-entries)))
      (let* ((name (plist-get e :payee))
             (old (gethash name table)))
        (when (equal (plist-get e :kind) "opening")
          (push name openings))
        (unless (or (string-empty-p name)
                    (member (plist-get e :kind) '("opening" "import" "transfer")))
          (puthash name
                   (list :name name
                         :count (1+ (or (plist-get old :count) 0))
                         :recent (list (plist-get e :date) (cl-incf order))
                         :account (or (plist-get e :account) (plist-get old :account))
                         :paid-from (or (plist-get e :paid-from) (plist-get old :paid-from))
                         :amount (if (plist-get e :amount)
                                     (my/finance--money (plist-get e :amount))
                                   (plist-get old :amount)))
                   table))))
    (dolist (name (split-string (my/finance--hledger-ok "payees") "\n" t))
      (unless (or (gethash name table) (member name openings))
        (puthash name (list :name name :count 0 :recent (list "" 0)) table)))
    (sort (hash-table-values table)
          (lambda (a b)
            (let ((ca (plist-get a :count)) (cb (plist-get b :count)))
              (cond
               ((/= ca cb) (> ca cb))
               ((zerop ca) (string< (plist-get a :name) (plist-get b :name)))
               (t
                (let ((ra (plist-get a :recent)) (rb (plist-get b :recent)))
                  (or (string> (car ra) (car rb))
                      (and (string= (car ra) (car rb)) (> (cadr ra) (cadr rb))))))))))))

;;; Entries

(defun my/finance--uuid ()
  "Return a random (version 4) UUID string."
  (let ((b (mapcar (lambda (_) (random 256)) (make-list 16 0))))
    (setf (nth 6 b) (logior #x40 (logand (nth 6 b) #x0f))
          (nth 8 b) (logior #x80 (logand (nth 8 b) #x3f)))
    (apply #'format "%02x%02x%02x%02x-%02x%02x-%02x%02x-%02x%02x-%02x%02x%02x%02x%02x%02x" b)))

(defun my/finance--clean (s)
  "S on one line, safe in a journal header (; starts a comment, | splits payees)."
  (string-trim (replace-regexp-in-string
                "[ \t\n\r]+" " "
                (replace-regexp-in-string "|" "/" (replace-regexp-in-string ";" "," (or s ""))))))

(defun my/finance--payee (s)
  "S cleaned for the payee position: no leading * ! or ( (hledger's status and code)."
  (string-trim-left (my/finance--clean s) "[*!( ]+"))

(defun my/finance--untag (s)
  "Free text S for a comment, with no \"name:\" that hledger would read as a tag."
  (replace-regexp-in-string "\\([^ \t]\\):" "\\1 :" s))

(defun my/finance--parse-amount (s)
  "Return amount string S (\"42.1\", \"$1,042.10\") as positive cents, or signal.
Commas only between thousands: \"12,50\" is refused, never read as 1250."
  (let ((raw (string-trim (replace-regexp-in-string "\\`\\$" "" (string-trim (or s ""))))))
    (when (and (string-match-p "," raw)
               (not (string-match-p "\\`[0-9]\\{1,3\\}\\(,[0-9]\\{3\\}\\)+\\(\\.[0-9]+\\)?\\'" raw)))
      (user-error "Finance: amount %S: use a dot for cents, commas only between thousands" s)))
  (let ((clean (replace-regexp-in-string "[$, ]" "" (or s ""))))
    (unless (string-match-p "\\`[0-9]+\\(\\.[0-9]\\{1,2\\}\\)?\\'" clean)
      (user-error "Finance: amount %S is not a positive number with at most two decimals" s))
    (let* ((parts (split-string clean "\\."))
           (cents (+ (* 100 (string-to-number (car parts)))
                     (string-to-number (substring (concat (or (cadr parts) "") "00") 0 2)))))
      (when (zerop cents)
        (user-error "Finance: amount must be more than zero"))
      cents)))

(defun my/finance--posting (account amount)
  "Return a posting line for ACCOUNT and AMOUNT (a string like \"-42.10\")."
  (let ((money (concat "$" amount)))
    (concat "    " (string-pad account (max 36 (+ 2 (length account))))
            (string-pad money 12 nil t))))

(defun my/finance-entry-text (entry)
  "Return the journal text for ENTRY, a plist.
Keys: :date :payee :cents (positive) :account :paid-from :id :source :kind,
optional :note and :receipt (path relative to `my/finance-dir')."
  (let ((amount (my/finance--money (plist-get entry :cents)))
        (note (my/finance--untag (my/finance--clean (plist-get entry :note))))
        (payee (my/finance--payee (plist-get entry :payee))))
    (concat (plist-get entry :date) " " (if (string-empty-p payee) "Unknown" payee)
            "  ; id:" (plist-get entry :id)
            ", source:" (plist-get entry :source)
            ", kind:" (plist-get entry :kind)
            (if-let ((r (plist-get entry :receipt))) (concat ", receipt:" r) "")
            "\n"
            (if (string-empty-p note) "" (concat "    ; note: " note "\n"))
            (my/finance--posting (plist-get entry :account) amount) "\n"
            (my/finance--posting (plist-get entry :paid-from) (concat "-" amount)) "\n")))

(defun my/finance--slug (s)
  "Return S as a short file-name slug."
  (let ((slug (string-trim (replace-regexp-in-string "[^a-z0-9]+" "-" (downcase (or s ""))) "-+" "-+")))
    (if (string-empty-p slug) "receipt" (truncate-string-to-width slug 30))))

(defun my/finance-store-receipt (file date payee id)
  "Copy receipt FILE into receipts/YYYY/MM/<date>-<slug>-<id8>.<ext>.
Images are shrunk below `my/finance-receipt-max-bytes' as JPEG when
`my/finance-magick' is set.  Return the path relative to `my/finance-dir'."
  (let* ((ext (downcase (or (file-name-extension file) "")))
         (image (member ext '("jpg" "jpeg" "png" "heic" "heif" "webp" "tif" "tiff")))
         (shrink (and image my/finance-magick))
         (rel (format "receipts/%s/%s/%s-%s-%s.%s"
                      (substring date 0 4) (substring date 5 7) date
                      (my/finance--slug payee) (substring id 0 8)
                      (if shrink "jpg" ext)))
         (dest (expand-file-name rel my/finance-dir)))
    (make-directory (file-name-directory dest) t)
    (if (not shrink)
        (copy-file file dest)
      (catch 'small
        (dolist (step '((2400 85) (2000 80) (1600 72) (1280 65) (1024 55) (800 45)))
          (unless (eq 0 (call-process my/finance-magick nil nil nil
                                      (expand-file-name file) "-auto-orient" "-strip"
                                      "-resize" (format "%dx%d>" (car step) (car step))
                                      "-quality" (number-to-string (cadr step)) dest))
            (user-error "Finance: ImageMagick could not read %s" file))
          (when (< (file-attribute-size (file-attributes dest)) my/finance-receipt-max-bytes)
            (throw 'small t)))))
    (when (>= (file-attribute-size (file-attributes dest)) my/finance-receipt-max-bytes)
      (message "Finance: receipt %s is over 600 KB (no ImageMagick to shrink it)" rel))
    rel))

(defun my/finance-add-entry (entry &optional receipt-file)
  "Append ENTRY (see `my/finance-entry-text') to this device's journal.
:id, :source and :date are filled in when missing; RECEIPT-FILE, if given,
is stored first and linked.  Run `hledger check accounts' and undo the
insert (and the receipt copy) if it fails.  Return the text written."
  (let* ((journal (my/finance-journal))
         (entry (copy-sequence entry))
         (buffer (find-buffer-visiting journal)))
    (unless (file-exists-p journal)
      (user-error "Finance: %s does not exist" journal))
    (when (and buffer (buffer-modified-p buffer))
      (user-error "Finance: save or revert %s first" (buffer-name buffer)))
    (pcase-let ((`(,code . ,out) (my/finance--hledger "check" "accounts")))
      (unless (eq code 0)
        (user-error "Finance: the ledger already fails hledger check; fix it first:\n%s" out)))
    (dolist (default `((:id . ,(my/finance--uuid))
                       (:source . ,(my/finance-device))
                       (:date . ,(format-time-string "%Y-%m-%d"))))
      (unless (plist-get entry (car default))
        (setq entry (plist-put entry (car default) (cdr default)))))
    (when receipt-file
      (setq entry (plist-put entry :receipt
                             (my/finance-store-receipt receipt-file (plist-get entry :date)
                                                       (plist-get entry :payee) (plist-get entry :id)))))
    (let* ((text (my/finance-entry-text entry))
           (old (with-temp-buffer
                  (insert-file-contents-literally journal)
                  (buffer-string)))
           (sep (if (or (string-empty-p old) (string-suffix-p "\n" old)) "\n" "\n\n")))
      (write-region (concat sep text) nil journal t 'silent)
      (pcase-let ((`(,code . ,out) (my/finance--hledger "check" "accounts")))
        (unless (eq code 0)
          (let ((coding-system-for-write 'no-conversion))
            (write-region old nil journal nil 'silent))
          (when-let ((r (plist-get entry :receipt)))
            (delete-file (expand-file-name r my/finance-dir)))
          (user-error "Finance: hledger check failed, entry not added:\n%s" out)))
      (when buffer
        (with-current-buffer buffer (revert-buffer t t t)))
      text)))

(defun my/finance--read-receipt ()
  "Ask for an optional receipt file; return it or nil."
  (let ((f (read-file-name "Receipt file (RET for none): " "~/Downloads/" "" nil)))
    (unless (or (string-empty-p f) (file-directory-p f))
      (unless (file-readable-p f) (user-error "Finance: cannot read %s" f))
      f)))

(defun my/finance-add (&optional ask-kind)
  "Add an expense or purchase to this device's journal.
Asks date, payee (completion prefills the payee's last category, paid-from
and amount), amount, category, paid from, an optional note and an optional
receipt.  The kind is purchase with a receipt, expense without; with prefix
argument ASK-KIND, choose expense, purchase or manual."
  (interactive "P")
  (my/finance-device)
  (let* ((payees (my/finance-payees))
         (date (org-read-date nil nil nil "Date: "))
         (payee (completing-read "Payee: " (mapcar (lambda (p) (plist-get p :name)) payees)))
         (last (seq-find (lambda (p) (equal (plist-get p :name) payee)) payees))
         (cents (my/finance--parse-amount
                 (read-string (format-prompt "Amount" (plist-get last :amount))
                              nil nil (plist-get last :amount))))
         (account (completing-read (format-prompt "Category" (plist-get last :account))
                                   (my/finance-accounts "expenses:") nil t nil nil
                                   (plist-get last :account)))
         (paid-from (completing-read (format-prompt "Paid from" (or (plist-get last :paid-from)
                                                                    (car my/finance-paid-from-accounts)))
                                     my/finance-paid-from-accounts nil t nil nil
                                     (or (plist-get last :paid-from)
                                         (car my/finance-paid-from-accounts))))
         (note (read-string "Note (optional): "))
         (receipt (my/finance--read-receipt))
         (kind (if ask-kind
                   (completing-read "Kind: " '("expense" "purchase" "manual") nil t nil nil
                                    (if receipt "purchase" "expense"))
                 (if receipt "purchase" "expense")))
         (text (my/finance-add-entry (list :date date :payee payee :cents cents
                                           :account account :paid-from paid-from
                                           :note note :kind kind)
                                     receipt)))
    (message "Added to %s:\n%s" (file-name-nondirectory (my/finance-journal)) text)))

;;; Import

(defun my/finance-run-import (files &optional dry-run)
  "Run the import script on CSV FILES; return its JSON summary as an alist.
With DRY-RUN nothing is written.  Signal the script's error message."
  (unless (file-exists-p my/finance-import-script)
    (user-error "Finance: %s is missing" my/finance-import-script))
  (let* ((device (my/finance-device))
         (args (append (list my/finance-import-script "--dir" (expand-file-name my/finance-dir)
                             "--device" device "--hledger" my/finance-hledger)
                       (and dry-run '("--dry-run"))
                       (mapcar #'expand-file-name files)))
         (stderr (make-temp-file "finance-import-"))
         (out (unwind-protect
                  (with-temp-buffer
                    (apply #'call-process my/finance-python nil (list t stderr) nil args)
                    (concat (buffer-string)
                            (with-temp-buffer (insert-file-contents stderr) (buffer-string))))
                (delete-file stderr)))
         (json (condition-case nil
                   (json-parse-string out :object-type 'alist :array-type 'list
                                      :null-object nil :false-object nil)
                 (error (user-error "Finance: import script failed:\n%s" out)))))
    (when-let ((err (alist-get 'error json)))
      (user-error "Finance import: %s" err))
    json))

(defun my/finance--csv-candidates (dir)
  "Return the CSV files in DIR, newest first."
  (mapcar #'car
          (sort (directory-files-and-attributes dir t "\\.csv\\'" t)
                (lambda (a b) (time-less-p (file-attribute-modification-time (cdr b))
                                           (file-attribute-modification-time (cdr a)))))))

(defun my/finance--insert-rows (title rows fmt)
  "Insert section TITLE with ROWS, each formatted by function FMT."
  (insert (propertize (format "%s (%d)\n" title (length rows)) 'face 'bold))
  (dolist (r rows) (insert "  " (funcall fmt r) "\n"))
  (insert "\n"))

(defun my/finance-import-summary (summary)
  "Show the import SUMMARY (from `my/finance-run-import') in a buffer."
  (with-current-buffer (get-buffer-create "*Finance import*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (let-alist summary
        (insert (propertize (format "%sImport into %s\n\n" (if .dry_run "DRY RUN (nothing written): " "")
                                    (abbreviate-file-name .journal))
                            'face 'bold))
        (insert "Amounts are as the bank shows them on its account: negative is money out\n"
                "of checking or more owed on a card.  Transfers: entries added as\n"
                "kind:transfer (card payments, cash).\n\n")
        (insert (format "%-26s %-15s %5s %6s %8s %8s %10s\n"
                        "File" "Bank" "Rows" "Added" "Matched" "Skipped" "Transfers"))
        (dolist (f (append .files (list (cons '(file . "Total") (cons '(bank . "") .totals)))))
          (let-alist f
            (insert (format "%-26s %-15s %5d %6d %8d %8d %10d\n"
                            (truncate-string-to-width .file 26) .bank
                            .rows .added .matched .skipped .transfers))))
        (insert "\n")
        (my/finance--insert-rows
         "Added" .added
         (lambda (r) (let-alist r (format "%s %10s  %-30s %s%s" .date .amount
                                         (truncate-string-to-width .payee 30) .account
                                         (if (equal .kind "transfer") "  (transfer)" "")))))
        (my/finance--insert-rows
         "Matched (already in the ledger; recorded in matched/)" .matched
         (lambda (r) (let-alist r (format "%s %10s  %-30s -> %s %s (%s)%s" .date .amount
                                         (truncate-string-to-width .payee 30)
                                         .entry_date .entry_payee .entry_file
                                         (if (equal .entry_kind "transfer") "  other side of a transfer" "")))))
        (my/finance--insert-rows
         "Skipped (imported or matched before)" .skipped
         (lambda (r) (let-alist r (format "%s %10s  %s" .date .amount .payee))))
        (when .warnings
          (my/finance--insert-rows "Warnings" .warnings #'identity)))
      (goto-char (point-min))
      (special-mode))
    (display-buffer (current-buffer))))

(defun my/finance-import (files &optional dry-run)
  "Import bank CSV FILES into this device's journal.
Prompts for one or more CSVs in `my/finance-csv-dir' (newest first).  With
a prefix argument, DRY-RUN: show what would happen and write nothing."
  (interactive
   (let* ((dir (expand-file-name my/finance-csv-dir))
          (csvs (my/finance--csv-candidates dir)))
     (list (mapcar (lambda (f) (expand-file-name f dir))
                   (completing-read-multiple
                    (format-prompt "CSV files (comma-separated)" (and csvs (file-name-nondirectory (car csvs))))
                    (mapcar #'file-name-nondirectory csvs) nil t nil nil
                    (and csvs (file-name-nondirectory (car csvs)))))
           current-prefix-arg)))
  (unless files (user-error "Finance: no CSV chosen"))
  (unless dry-run
    (when-let ((buffer (find-buffer-visiting (my/finance-journal))))
      (when (buffer-modified-p buffer)
        (user-error "Finance: save or revert %s first" (buffer-name buffer)))))
  (let ((summary (my/finance-run-import files dry-run)))
    (unless dry-run
      (when-let ((buffer (find-buffer-visiting (my/finance-journal))))
        (with-current-buffer buffer (revert-buffer t t t))))
    (my/finance-import-summary summary)
    summary))

;;; Reports

(defun my/finance-duplicate-pairs (entries)
  "Return pairs (A B) of ENTRIES that may be the same spending entered twice.
Per the contract: different journal files, same date, same paid-from account
and amount, and neither an import."
  (let (pairs)
    (while entries
      (let ((a (pop entries)))
        (dolist (b entries)
          (when (and (plist-get a :paid-from)
                     (not (equal (plist-get a :file) (plist-get b :file)))
                     (equal (plist-get a :date) (plist-get b :date))
                     (equal (plist-get a :paid-from) (plist-get b :paid-from))
                     (equal (plist-get a :amount) (plist-get b :amount))
                     (not (member "import" (list (plist-get a :source) (plist-get b :source)))))
            (push (list a b) pairs)))))
    (nreverse pairs)))

(define-derived-mode my/finance-report-mode special-mode "Finance"
  "Output of an hledger report; g runs it again.")

(defun my/finance--report (name args)
  "Show hledger ARGS on finance.journal in buffer *Finance NAME*."
  (let ((buffer (get-buffer-create (format "*Finance %s*" name))))
    (with-current-buffer buffer
      (my/finance-report-mode)
      (setq-local revert-buffer-function (lambda (&rest _) (my/finance--report name args)))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "hledger " (string-join args " ") "\n\n" (apply #'my/finance--hledger-ok args) "\n")
        (goto-char (point-min))))
    (display-buffer buffer)
    buffer))

(defun my/finance-budget ()
  "This month's spending against the caps."
  (interactive)
  (my/finance--report "budget" '("balance" "--budget" "-p" "thismonth" "^expenses")))

(defun my/finance-balances ()
  "Balances of the bank, cash, cards and Splitwise."
  (interactive)
  (my/finance--report "balances" '("balance" "^assets" "^liabilities")))

(defun my/finance-register (query)
  "Register of postings matching hledger QUERY (all when empty)."
  (interactive (list (read-string "hledger query (RET for all): ")))
  (my/finance--report "register" (cons "register" (split-string-and-unquote query))))

(defun my/finance-duplicates ()
  "List possible duplicates: same date, paid-from and amount in two journals."
  (interactive)
  (let ((pairs (my/finance-duplicate-pairs (my/finance-entries))))
    (if (null pairs)
        (message "Finance: no possible duplicates")
      (with-current-buffer (get-buffer-create "*Finance duplicates*")
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (format "%d possible duplicate(s): same date, paid from and amount in two files.\n"
                          (length pairs))
                  "Nothing was changed; correct one in your own device's journal.\n\n")
          (dolist (p pairs)
            (dolist (e p)
              (insert (format "  %s %10s  %-14s %-28s %s\n" (plist-get e :date)
                              (my/finance--money (plist-get e :amount)) (plist-get e :file)
                              (truncate-string-to-width (plist-get e :payee) 28)
                              (plist-get e :paid-from))))
            (insert "\n"))
          (goto-char (point-min))
          (special-mode))
        (display-buffer (current-buffer))))
    pairs))

(defun my/finance-dashboard ()
  "Open dashboard.org (Org Babel reports and charts; C-c C-v b runs them)."
  (interactive)
  (find-file (expand-file-name "dashboard.org" my/finance-dir)))

(provide 'finance)
;;; finance.el ends here
