;;; ghostel-org-links-test.el --- Tests for Org links in ghostel -*- lexical-binding: t; -*-

;; Run in a sandboxed Emacs (no init file, packages read-only from elpa):
;;   cd ~/.emacs.d && /Applications/Emacs.app/Contents/MacOS/Emacs -Q --batch \
;;     -l tests/ghostel-org-links-test.el -f ert-run-tests-batch-and-exit
;;
;; The "contract" tests fail loudly when a ghostel update renames or
;; changes an internal that ghostel-org-links.el advises or calls.

(require 'package)
(setq package-user-dir (expand-file-name "~/.emacs.d/elpa")
      package-archives nil)
(package-initialize)
(require 'ert)
(require 'org-id)
(require 'ghostel)
(add-to-list 'load-path (expand-file-name "modules/personal"
                                          (file-name-directory
                                           (directory-file-name
                                            (file-name-directory
                                             (or load-file-name buffer-file-name))))))
(require 'ghostel-org-links)

(defmacro gol-test--with-output (text &rest body)
  "Run BODY in a buffer showing terminal output TEXT, scanned once.
The cursor sits on an empty last line, as at an agent's input box."
  (declare (indent 1))
  `(with-temp-buffer
     (setq default-directory (expand-file-name "~/.emacs.d/"))
     (insert ,text "\n\n")
     (goto-char (point-max))
     (let ((ghostel--cursor-char-pos (point-max)))
       (ghostel--detect-urls)
       ,@body)))

(defun gol-test--target (s)
  "The link target (help-echo) on the first occurrence of S, or nil."
  (save-excursion
    (goto-char (point-min))
    (when (search-forward s nil t)
      (get-text-property (match-beginning 0) 'help-echo))))

(defun gol-test--covers-p (s)
  "Non-nil when every character of the first S carries the same link."
  (save-excursion
    (goto-char (point-min))
    (when (search-forward s nil t)
      (let ((id (get-text-property (match-beginning 0) 'ghostel-link-id)))
        (and id (= (next-single-property-change (match-beginning 0) 'ghostel-link-id
                                                nil (match-end 0))
                   (match-end 0)))))))

;;;; Contract with ghostel: fails loudly when ghostel changes

(ert-deftest gol-contract-internals-exist ()
  "Every ghostel internal used here still exists."
  (should-not (rsr/ghostel-org-links-missing)))

(ert-deftest gol-contract-advices-installed ()
  "Loading after ghostel installs both advices."
  (should (advice-member-p #'rsr/ghostel-org-links--after-detect 'ghostel--detect-urls))
  (should (advice-member-p #'rsr/ghostel-org-links-open 'ghostel--open-link)))

(ert-deftest gol-contract-detect-returns-bounds ()
  "`ghostel--detect-urls' still returns (BEGIN . END); the scan relies on it."
  (with-temp-buffer
    (insert "hello\n\n")
    (let* ((ghostel--cursor-char-pos (point-max))
           (r (ghostel--detect-urls)))
      (should (consp r))
      (should (integerp (car r)))
      (should (integerp (cdr r))))))

(ert-deftest gol-contract-ghostel-links-use-help-echo-and-link-map ()
  "Ghostel still marks links with help-echo and `ghostel-link-map'.
Navigation, eldoc and clicks find links that way, ours included."
  (gol-test--with-output "see https://example.com/x now"
    (goto-char (point-min))
    (search-forward "https")
    (should (equal (get-text-property (point) 'help-echo) "https://example.com/x"))
    (should (eq (get-text-property (point) 'keymap) ghostel-link-map))))

(ert-deftest gol-contract-open-goes-through-open-link ()
  "Clicking and RET still open through `ghostel--open-link'."
  (let (opened)
    (cl-letf (((symbol-function 'rsr/ghostel-org-links-open)
               (lambda (url) (setq opened url) t)))
      (gol-test--with-output "commit d36f133 here"
        (goto-char (point-min))
        (search-forward "d36f")
        (ghostel-open-link-at-point)))
    (should (equal opened "[[rsr-commit:d36f133]]"))))

(ert-deftest gol-contract-wrap-helpers ()
  "The soft-wrap helpers still map offsets and fragments the same way."
  (with-temp-buffer
    (insert "abc def\n")
    (let* ((joined (ghostel--wrap-joined-region (point-min) (point-max) 50)))
      (should (stringp (car joined)))
      (should (= (ghostel--wrap-offset-to-pos 4 (cdr joined)) 5))
      (should (equal (ghostel--wrap-fragments 5 8) '((5 . 8)))))))

;;;; What gets linked

(ert-deftest gol-bracket-links ()
  (gol-test--with-output "the [[id:444F6DF4-0310][Journal habit]] entry"
    (should (equal (gol-test--target "[[id:") "[[id:444F6DF4-0310]]"))
    (should (gol-test--covers-p "[[id:444F6DF4-0310][Journal habit]]"))))

(ert-deftest gol-bracket-link-wins-over-ghostel-path-and-url ()
  (gol-test--with-output "a [[file:modules/personal/journal.el::42][journal]] b [[https://example.com/a][site]]"
    (should (equal (gol-test--target "[[file:") "[[file:modules/personal/journal.el::42]]"))
    (should (gol-test--covers-p "[[file:modules/personal/journal.el::42][journal]]"))
    (should (equal (gol-test--target "[[https") "[[https://example.com/a]]"))))

(ert-deftest gol-plain-safe-types ()
  (gol-test--with-output "see id:444F6DF4-0310, help:my/journal-day and man:ls."
    (should (equal (gol-test--target "id:444") "[[id:444F6DF4-0310]]"))
    (should (equal (gol-test--target "help:") "[[help:my/journal-day]]"))
    (should (equal (gol-test--target "man:ls") "[[man:ls]]"))
    ;; trailing punctuation stays out
    (should (gol-test--covers-p "man:ls"))))

(ert-deftest gol-code-running-links-never-linked ()
  (gol-test--with-output "[[elisp:(delete-file \"x\")][click]] and [[shell:rm -rf x]]"
    (should-not (gol-test--target "[[elisp"))
    (should-not (gol-test--target "[[shell")))
  (should-error (rsr/ghostel-org-links-open "[[elisp:(message \"hi\")]]")
                :type 'user-error))

(ert-deftest gol-commits ()
  (gol-test--with-output "fixed in d36f133 and ae92995ffff0; deadbeef stays text"
    (should (equal (gol-test--target "d36f133") "[[rsr-commit:d36f133]]"))
    (should (equal (gol-test--target "ae92995ffff0") "[[rsr-commit:ae92995ffff0]]"))
    ;; no digit: an English hex word, not a hash
    (should-not (gol-test--target "deadbeef"))))

(ert-deftest gol-commit-lookalikes-left-alone ()
  (gol-test--with-output "uuid 444f6df4-0310-4f5a-bdc0-cc31ad29a7c9 colour #dc8cc3 1234567 a/b1c2d3e4f5"
    (should-not (gol-test--target "444f6df4"))
    (should-not (gol-test--target "dc8cc3"))
    (should-not (gol-test--target "1234567"))
    (should-not (gol-test--target "b1c2d3e4f5"))))

(ert-deftest gol-hash-inside-url-belongs-to-the-url ()
  (gol-test--with-output "https://github.com/a/b/commit/d36f133abc"
    (should (equal (gol-test--target "d36f133") "https://github.com/a/b/commit/d36f133abc"))))

(ert-deftest gol-pulls ()
  (gol-test--with-output "see #123, (#7) and PR #45. not a&#123; or x#9"
    (should (equal (gol-test--target "#123") "[[rsr-pull:123]]"))
    (should (equal (gol-test--target "#7") "[[rsr-pull:7]]"))
    (should (equal (gol-test--target "#45") "[[rsr-pull:45]]"))
    (should-not (gol-test--target "&#123"))
    (should-not (gol-test--target "x#9"))))

(ert-deftest gol-linear-only-for-listed-teams ()
  (gol-test--with-output "ENG-12 and UTF-8 and SHA-256"
    (should-not (gol-test--target "ENG-12")))
  (let ((rsr/ghostel-org-link-linear-teams '("ENG")))
    (gol-test--with-output "ENG-12 and UTF-8 and SHA-256"
      (should (equal (gol-test--target "ENG-12") "[[https://linear.app/issue/ENG-12]]"))
      (should-not (gol-test--target "UTF-8"))
      (should-not (gol-test--target "SHA-256")))))

(ert-deftest gol-ghostel-own-links-untouched ()
  (gol-test--with-output "modules/personal/journal.el:12 and https://example.com"
    (should (string-prefix-p "fileref:" (gol-test--target "modules/personal")))
    (should (equal (gol-test--target "https") "https://example.com"))))

(ert-deftest gol-cursor-line-and-prompt-skipped ()
  (with-temp-buffer
    (insert "done d36f133\ntyping d36f134")
    (let ((ghostel--cursor-char-pos (point-max)))
      (ghostel--detect-urls))
    (should (gol-test--target "d36f133"))
    (should-not (gol-test--target "d36f134"))))

(ert-deftest gol-stale-link-dropped-when-text-changes ()
  (gol-test--with-output "commit d36f133 here"
    (should (gol-test--target "d36f133"))
    (goto-char (point-min))
    (search-forward "d36f133")
    (let ((inhibit-read-only t))
      (replace-match "nothing" t t))
    (goto-char (point-max))
    (let ((ghostel--cursor-char-pos (point-max)))
      (ghostel--detect-urls))
    (should-not (text-property-not-all (point-min) (point-max) 'ghostel-link-id nil))))

(ert-deftest gol-rescan-keeps-the-same-link ()
  (gol-test--with-output "commit d36f133 here"
    (let ((id (save-excursion (goto-char (point-min)) (search-forward "d36f")
                              (get-text-property (point) 'ghostel-link-id))))
      (let ((ghostel--cursor-char-pos (point-max)))
        (ghostel--detect-urls))
      (should (equal id (save-excursion (goto-char (point-min)) (search-forward "d36f")
                                        (get-text-property (point) 'ghostel-link-id)))))))

(ert-deftest gol-switch-off ()
  (let ((rsr/ghostel-org-links nil))
    (gol-test--with-output "commit d36f133 [[id:x][y]]"
      (should-not (gol-test--target "d36f133"))
      (should-not (gol-test--target "[[id")))))

;;;; Opening

(ert-deftest gol-open-dispatch ()
  ;; Loaded first, or the opener's own `require' would undo the mocks.
  (require 'org)
  (require 'forge nil t)
  (require 'magit)
  (let (calls)
    (cl-letf (((symbol-function 'magit-show-commit) (lambda (h) (push (list 'commit h) calls)))
              ((symbol-function 'rsr/ghostel-org-links--open-pull) (lambda (n &optional _repo) (push (list 'pull n) calls)))
              ((symbol-function 'org-link-open-from-string)
               (lambda (s) (push (list 'org s (cdr (assq 'file org-link-frame-setup))) calls)))
              ((symbol-function 'forge-visit-topic-from-url) (lambda (u) (push (list 'forge u) calls))))
      (should (rsr/ghostel-org-links-open "[[rsr-commit:d36f133]]"))
      (should (rsr/ghostel-org-links-open "[[rsr-pull:12]]"))
      (should (rsr/ghostel-org-links-open "[[id:ABC]]"))
      (should (rsr/ghostel-org-links-open "https://github.com/a/b/pull/3"))
      ;; ghostel's own kinds are not ours
      (should-not (rsr/ghostel-org-links-open "fileref:/tmp/x:1"))
      (should-not (rsr/ghostel-org-links-open "https://example.com")))
    (should (equal (reverse calls)
                   '((commit "d36f133") (pull 12)
                     (org "[[id:ABC]]" find-file-other-window)
                     (forge "https://github.com/a/b/pull/3"))))))

(ert-deftest gol-open-real-id-link ()
  "An id link opens the heading through org-id, in another window."
  (let* ((dir (make-temp-file "gol-" t))
         (file (expand-file-name "a.org" dir))
         (org-id-locations-file (expand-file-name "ids" dir))
         (org-id-locations nil)
         (org-id-track-globally t))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "* Target\n:PROPERTIES:\n:ID: GOL-TEST-ID\n:END:\n"))
          (org-id-add-location "GOL-TEST-ID" file)
          (rsr/ghostel-org-links-open "[[id:GOL-TEST-ID]]")
          (should (equal (buffer-file-name) file))
          (should (looking-at-p "\\* Target")))
      (when-let ((b (get-file-buffer file))) (kill-buffer b))
      (delete-directory dir t))))

(ert-deftest gol-hex-after-hash-is-not-a-commit ()
  (gol-test--with-output "colour #1a2b3c4d and anchor #abc1234"
    (should-not (gol-test--target "1a2b3c4d"))
    (should-not (gol-test--target "abc1234"))))

(ert-deftest gol-cap-per-scan ()
  "A dump with more references than the cap links only up to the cap."
  (let ((rsr/ghostel-org-links-max-per-scan 5))
    (gol-test--with-output (mapconcat (lambda (i) (format "c%d d36f1%02d" i i))
                                      (number-sequence 1 20) "\n")
      (let ((n 0) (pos (point-min)))
        (while (setq pos (text-property-not-all pos (point-max) 'ghostel-link-id nil))
          (cl-incf n)
          (setq pos (next-single-property-change pos 'ghostel-link-id nil (point-max))))
        (should (= n 5))))))

(ert-deftest gol-qualified-pulls ()
  (gol-test--with-output "see dakra/ghostel#760 and #12"
    (should (equal (gol-test--target "dakra/ghostel#760") "[[rsr-pull:dakra/ghostel#760]]"))
    (should (gol-test--covers-p "dakra/ghostel#760"))
    (should (equal (gol-test--target "#12") "[[rsr-pull:12]]"))))

(ert-deftest gol-qualified-pull-placeholders-not-linked ()
  ;; The exact text that opened github.com/owner/repo/issues/760.
  (gol-test--with-output "#760 is not ...; write owner/repo#760 for another one"
    (should-not (gol-test--target "owner/repo#760")))
  (gol-test--with-output "user/repo#1 org/project#12 foo/bar#3 OWNER/REPO#4 you/your-repo#5"
    (dolist (s '("user/repo#1" "org/project#12" "foo/bar#3" "OWNER/REPO#4" "you/your-repo#5"))
      (should-not (gol-test--target s)))))

(ert-deftest gol-qualified-pull-paths-and-urls-not-linked ()
  (let ((dir (make-temp-file "gol-" t)))
    (unwind-protect
        (with-temp-buffer
          (make-directory (expand-file-name "docs" dir))
          (write-region "" nil (expand-file-name "docs/guide.md" dir))
          (setq default-directory (file-name-as-directory dir))
          (insert "see docs/guide.md#12, src/x.el#L40 and example.com/page#12\n\n")
          (let ((ghostel--cursor-char-pos (point-max)))
            (ghostel--detect-urls))
          (should-not (get-text-property 5 'help-echo))           ; docs/guide.md#12
          (should-not (gol-test--target "x.el#L40"))
          (should-not (gol-test--target "example.com/page#12"))
          (should-not (gol-test--target "page#12")))
      (delete-directory dir t))))

(ert-deftest gol-qualified-pull-real-repo-linked ()
  (gol-test--with-output "see dakra/ghostel#760, magit/forge#12 and vercel/next.js#3"
    (should (equal (gol-test--target "dakra/ghostel#760") "[[rsr-pull:dakra/ghostel#760]]"))
    (should (equal (gol-test--target "magit/forge#12") "[[rsr-pull:magit/forge#12]]"))
    (should (equal (gol-test--target "vercel/next.js#3") "[[rsr-pull:vercel/next.js#3]]"))))

(defmacro gol-test--open-pull (link gh-exit)
  "Open LINK with forge knowing nothing and gh exiting GH-EXIT.
Return (BROWSED . GH-CALLS)."
  `(let (browsed calls)
     (cl-letf (((symbol-function 'forge-get-repository) (lambda (&rest _) nil))
               ((symbol-function 'executable-find) (lambda (&rest _) "/usr/bin/gh"))
               ((symbol-function 'call-process)
                (lambda (&rest args) (push args calls) ,gh-exit))
               ((symbol-function 'browse-url) (lambda (u &rest _) (setq browsed u))))
       (condition-case err
           (rsr/ghostel-org-links-open ,link)
         (user-error (setq browsed (list 'error (cadr err))))))
     (cons browsed (nreverse calls))))

(ert-deftest gol-open-qualified-pull-checks-repo-then-opens ()
  (let ((r (gol-test--open-pull "[[rsr-pull:dakra/ghostel#760]]" 0)))
    (should (equal (car r) "https://github.com/dakra/ghostel/issues/760"))
    (should (equal (car (cdr r)) '("gh" nil nil nil "api" "repos/dakra/ghostel" "--silent")))))

(ert-deftest gol-open-qualified-pull-missing-repo-opens-nothing ()
  ;; A typo, a GitLab group, or a placeholder that slipped through.
  (dolist (link '("[[rsr-pull:real-owner/typo-repo#5]]" "[[rsr-pull:gitlab-group/infra#5]]"))
    (let ((r (gol-test--open-pull link 1)))
      (should (eq (car-safe (car r)) 'error))
      (should (string-match-p "is not a GitHub repository" (cadr (car r)))))))

(ert-deftest gol-open-unknown-plain-pull-says-so ()
  (cl-letf (((symbol-function 'forge-get-repository) (lambda (&rest _) nil))
            ((symbol-function 'call-process) (lambda (&rest _) 1)))
    (should-error (rsr/ghostel-org-links-open "[[rsr-pull:760]]") :type 'user-error)))

(ert-deftest gol-same-links-under-ghostel-syntax-table ()
  "Ghostel's syntax table makes . - _ # / word characters; links must not change."
  (let ((table (with-temp-buffer (ghostel-mode) (syntax-table)))
        (text "fixed in d36f133. Earlier ae92995ffff0, see #12, dakra/ghostel#760, help:my/x."))
    (should (eq (with-syntax-table table (char-syntax ?.)) ?w)) ; the case this test is for
    (cl-flet ((links ()
                (with-temp-buffer
                  (when table (set-syntax-table table))
                  (insert text "\n\n")
                  (let ((ghostel--cursor-char-pos (point-max))) (ghostel--detect-urls))
                  (let (l (p (point-min)))
                    (while (setq p (text-property-not-all p (point-max) 'ghostel-link-id nil))
                      (push (get-text-property p 'help-echo) l)
                      (setq p (next-single-property-change p 'ghostel-link-id nil (point-max))))
                    (nreverse l)))))
      (let ((in-ghostel (links)))
        (setq table nil)
        (should (equal in-ghostel (links)))
        (should (member "[[rsr-commit:d36f133]]" in-ghostel))))))
