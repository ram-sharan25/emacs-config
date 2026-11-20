;;; ghostel-org-links-e2e.el --- A real ghostel terminal, with and without the links -*- lexical-binding: t; -*-

;; Run in a sandboxed Emacs (no init file, packages read-only from elpa):
;;   cd ~/.emacs.d && /Applications/Emacs.app/Contents/MacOS/Emacs -Q --batch \
;;     -l tests/ghostel-org-links-e2e.el -- FILE [CHUNK-BYTES] [PAUSE-MS]
;;
;; Starts a real ghostel terminal (libghostty, a pty, the renderer, the
;; debounced link queue) and streams FILE into it CHUNK-BYTES at a time with
;; PAUSE-MS between chunks, the way an agent's reply arrives.  Once with the
;; advice off and once on, it reports the time Emacs spent in ghostel's link
;; pass, in this file's scan alone, and in redraws, against the wall time.

(require 'package)
(setq package-user-dir (expand-file-name "~/.emacs.d/elpa")
      package-archives nil)
(package-initialize)
(require 'ghostel)
(require 'cl-lib)
(add-to-list 'load-path (expand-file-name "modules/personal"
                                          (file-name-directory
                                           (directory-file-name
                                            (file-name-directory load-file-name)))))
(require 'ghostel-org-links)

(defvar e2e--times nil "Alist of (NAME . list of seconds).")

(defun e2e--timer (name)
  (lambda (f &rest args)
    (let ((t0 (float-time)))
      (prog1 (apply f args)
        (push (- (float-time) t0) (alist-get name e2e--times))))))

(defun e2e--total (name) (apply #'+ (alist-get name e2e--times)))
(defun e2e--max (name) (if (alist-get name e2e--times) (apply #'max (alist-get name e2e--times)) 0))

(defun e2e--run (file chunk pause links)
  (setq e2e--times nil)
  (if links (rsr/ghostel-org-links-install) (rsr/ghostel-org-links-uninstall))
  (let* ((ghostel-kill-buffer-on-exit nil)
         (buf (generate-new-buffer "*e2e*"))
         (stream (format "perl -e 'open F, shift; binmode STDOUT; $|=1; while (read F, $b, %d) { print $b; select undef, undef, undef, %f } sleep 1' %s"
                         chunk (/ pause 1000.0) (shell-quote-argument file)))
         (t0 (float-time)))
    (set-window-buffer (selected-window) buf)
    (let ((default-directory (expand-file-name "~/.emacs.d/")))
      (ghostel-exec buf "/bin/sh" (list "-c" stream)))
    (let ((proc (buffer-local-value 'ghostel--process buf)))
      (while (and (process-live-p proc) (< (- (float-time) t0) 300))
        (accept-process-output proc 0.02)
        (sit-for 0)))
    ;; Let the queued link pass drain.
    (let ((t1 (float-time)))
      (while (and (buffer-local-value 'ghostel--plain-link-detection-timer buf)
                  (< (- (float-time) t1) 10))
        (accept-process-output nil 0.05)))
    (let ((wall (- (float-time) t0))
          (ours 0) (theirs 0))
      (with-current-buffer buf
        (let ((pos (point-min)))
          (while (setq pos (text-property-not-all pos (point-max) 'ghostel-link-id nil))
            (if (eq (car-safe (get-text-property pos 'ghostel-link-id)) 'rsr-org)
                (cl-incf ours) (cl-incf theirs))
            (setq pos (next-single-property-change pos 'ghostel-link-id nil (point-max))))))
      (prog1 (list :links links :wall wall
                   :scans (length (alist-get 'detect e2e--times))
                   :detect (e2e--total 'detect) :detect-max (e2e--max 'detect)
                   :ours (e2e--total 'ours) :ours-max (e2e--max 'ours)
                   :redraw (e2e--total 'redraw)
                   :bytes (buffer-size buf) :our-links ours :ghostel-links theirs)
        (kill-buffer buf)))))

(advice-add 'ghostel--detect-urls :around (e2e--timer 'detect) '((depth . 100)))
(advice-add 'rsr/ghostel-org-links-scan :around (e2e--timer 'ours))
(advice-add 'ghostel--redraw-now :around (e2e--timer 'redraw))

(let* ((args (cdr (member "--" command-line-args)))
       (file (expand-file-name (nth 0 args)))
       (chunk (string-to-number (or (nth 1 args) "2000")))
       (pause (string-to-number (or (nth 2 args) "20"))))
  (princ (format "%s: %d bytes, %d-byte chunks every %d ms\n"
                 (file-name-nondirectory file)
                 (file-attribute-size (file-attributes file)) chunk pause))
  (dolist (links '(nil t))
    (let ((r (e2e--run file chunk pause links)))
      (princ (format "  links %-3s wall %6.2fs | redraw %7.1fms | link pass %6.1fms in %d scans (max %5.2fms) | this file %6.1fms (max %5.2fms) = %.2f%% of wall | links: %d ours, %d ghostel\n"
                     (if links "on" "off") (plist-get r :wall)
                     (* 1000 (plist-get r :redraw))
                     (* 1000 (plist-get r :detect)) (plist-get r :scans)
                     (* 1000 (plist-get r :detect-max))
                     (* 1000 (plist-get r :ours)) (* 1000 (plist-get r :ours-max))
                     (* 100 (/ (plist-get r :ours) (plist-get r :wall)))
                     (plist-get r :our-links) (plist-get r :ghostel-links))))))
