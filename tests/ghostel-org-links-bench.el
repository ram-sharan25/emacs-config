;;; ghostel-org-links-bench.el --- What ghostel-org-links costs per redraw -*- lexical-binding: t; -*-

;; Run in a sandboxed Emacs (no init file, packages read-only from elpa):
;;   cd ~/.emacs.d && /Applications/Emacs.app/Contents/MacOS/Emacs -Q --batch \
;;     -l tests/ghostel-org-links-bench.el [-- REAL-OUTPUT-FILE]
;;
;; Times ghostel's link pass (`ghostel--detect-urls') with and without the
;; advice, on the same text, so the difference is exactly what the advice
;; adds.  Sizes follow what ghostel hands one pass: ~2 KB when an agent's
;; reply streams in, ~10 KB for a full screen repaint, 100 KB for the most
;; ghostel scans in one tick (`ghostel--link-detection-chunk').
;;
;; Corpora: "agent" is agent-style prose dense with references (a link on
;; most lines, far more than a real reply), "real" is a file of real terminal
;; output given on the command line, "adversarial" is built to make regexps
;; backtrack: hex soup, # soup, unclosed [[ and long unbroken lines.

(require 'package)
(setq package-user-dir (expand-file-name "~/.emacs.d/elpa")
      package-archives nil)
(package-initialize)
(require 'ghostel)
(add-to-list 'load-path (expand-file-name "modules/personal"
                                          (file-name-directory
                                           (directory-file-name
                                            (file-name-directory load-file-name)))))
(require 'ghostel-org-links)
(require 'cl-lib)

(defconst bench-sizes '(2000 10000 100000))

(defun bench--rand-hex (n)
  (apply #'string (cl-loop repeat n collect (aref "0123456789abcdef" (random 16)))))

(defun bench--agent-line (i)
  (pcase (% i 8)
    (0 (format "Changed `modules/personal/journal.el:%d` so the day starts at 4 am." (+ 10 i)))
    (1 (format "See [[id:%s-0310-4F5A-BDC0-CC31AD29A7C9][Journal habit]] and help:my/journal-day."
               (upcase (bench--rand-hex 8))))
    (2 (format "Committed as %s (#%d); the earlier fix was %s." (bench--rand-hex 7) (random 400)
               (bench--rand-hex 12)))
    (3 "The scan reuses the lines ghostel just scanned, so nothing is read twice.")
    (4 (format "  (let ((x %d)) (when (> x 3) (message \"ok %%s\" x)))" i))
    (5 (format "Docs: https://github.com/dakra/ghostel/pull/%d and [[file:tests/journal-test.el::%d][the test]]."
               (random 900) i))
    (6 "- Ran 22 tests, 22 results as expected, 0 unexpected.")
    (7 (format "UTF-8, SHA-256 and ENG-%d stay plain unless the team is listed." i))))

(defun bench--agent-text (size)
  (with-temp-buffer
    (let ((i 0))
      (while (< (buffer-size) size)
        (insert (bench--agent-line i) "\n")
        (cl-incf i)))
    (buffer-substring-no-properties 1 (1+ size))))

(defun bench--adversarial-text (size)
  (with-temp-buffer
    (let ((i 0))
      (while (< (buffer-size) size)
        (insert (pcase (% i 4)
                  (0 (bench--rand-hex 400))                     ; one 400-char hex run
                  (1 (make-string 300 ?#))
                  (2 (apply #'concat (make-list 60 "[[id:x ")))  ; never closed
                  (3 (apply #'concat (make-list 80 "#1a2b3c4d "))))
                (if (= (% i 3) 0) "" "\n"))                    ; some very long lines
        (cl-incf i)))
    (buffer-substring-no-properties 1 (1+ size))))

(defun bench--file-text (file size)
  (with-temp-buffer
    (insert-file-contents file)
    (while (< (buffer-size) size)               ; repeat a short file
      (goto-char (point-max))
      (insert-file-contents file))
    (buffer-substring-no-properties 1 (1+ size))))

(defun bench--scan (text rescan)
  "Seconds for one ghostel link pass over TEXT; RESCAN times a second pass."
  (with-temp-buffer
    (setq default-directory (expand-file-name "~/.emacs.d/"))
    (insert text "\n\n")
    (let ((ghostel--cursor-char-pos (point-max)))
      (when rescan (ghostel--detect-urls))
      (garbage-collect)
      (let ((t0 (float-time)))
        (ghostel--detect-urls)
        (- (float-time) t0)))))

(defun bench--stats (xs)
  (let* ((s (sort (copy-sequence xs) #'<))
         (n (length s)))
    (list (nth (/ n 2) s) (nth (min (1- n) (floor (* 0.95 n))) s) (car (last s)))))

(defun bench--run (name text runs)
  (let (rows)
    (dolist (rescan '(nil t))
      (let ((off (progn (rsr/ghostel-org-links-uninstall)
                        (cl-loop repeat runs collect (bench--scan text rescan))))
            (on (progn (rsr/ghostel-org-links-install)
                       (cl-loop repeat runs collect (bench--scan text rescan)))))
        (let ((row (list name (length text) (if rescan "rescan" "fresh")
                         (bench--stats off) (bench--stats on))))
          (bench--row row)
          (push row rows))))
    (nreverse rows)))

(defun bench--ms (s) (* 1000.0 s))

(defun bench--header ()
  (princ (format "%-12s %7s %-6s | %9s %9s | %9s %9s %9s | %9s %6s\n"
                 "corpus" "bytes" "pass" "off med" "off p95" "on med" "on p95" "on max"
                 "added" "added%"))
  (princ (make-string 112 ?-))
  (princ "\n"))

(defun bench--row (r)
  "Print result row R as soon as it is measured."
  (pcase-let ((`(,name ,bytes ,pass (,omed ,op95 ,_) (,nmed ,np95 ,nmax)) r))
    (princ (format "%-12s %7d %-6s | %7.3fms %7.3fms | %7.3fms %7.3fms %7.3fms | %7.3fms %5.0f%%\n"
                   name bytes pass (bench--ms omed) (bench--ms op95)
                   (bench--ms nmed) (bench--ms np95) (bench--ms nmax)
                   (bench--ms (- nmed omed))
                   (if (> omed 0) (* 100 (/ (- nmed omed) omed)) 0)))))

(let* ((args (member "--" command-line-args))
       (real (cadr args))
       (rows nil))
  (random "ghostel-org-links-bench")          ; same text every run
  (princ (format "Emacs %s, ghostel %s, %s\n\n" emacs-version
                 (package-desc-version (cadr (assq 'ghostel package-alist)))
                 (format-time-string "%F %T")))
  (bench--header)
  (dolist (size bench-sizes)
    (let ((runs (if (>= size 100000) 15 40)))
      (setq rows (append rows (bench--run "agent" (bench--agent-text size) runs)))
      (when real
        (setq rows (append rows (bench--run "real" (bench--file-text real size) runs))))
      (setq rows (append rows (bench--run "adversarial" (bench--adversarial-text size) runs)))))
  ;; How many links the agent corpus gets, so the cost is per something real.
  (with-temp-buffer
    (insert (bench--agent-text 10000) "\n\n")
    (let ((ghostel--cursor-char-pos (point-max)))
      (ghostel--detect-urls))
    (let ((ours 0) (theirs 0) (pos (point-min)))
      (while (setq pos (text-property-not-all pos (point-max) 'ghostel-link-id nil))
        (let ((stop (next-single-property-change pos 'ghostel-link-id nil (point-max))))
          (if (eq (car-safe (get-text-property pos 'ghostel-link-id)) 'rsr-org)
              (cl-incf ours) (cl-incf theirs))
          (setq pos stop)))
      (princ (format "\nagent 10 KB: %d lines, %d links added by this file, %d by ghostel\n"
                     (count-lines (point-min) (point-max)) ours theirs)))))
