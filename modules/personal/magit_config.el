;;; magit_config.el --- Git interface via magit -*- lexical-binding: t; -*-

;;; Code:

(use-package magit
  :ensure t
  :defer t
  :custom
  (magit-diff-hide-trailing-cr-characters t)
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  :custom
  (magit-diff-refine-hunk t)   ;; highlight changed words within a hunk
  ;; Scanned, not listed: any repo under these shows up on its own.
  (magit-repository-directories my/project-search-dirs))
;; C-x g, C-c M-g and C-x M-g come from magit's own global bindings.

;; ediff — `e' on a conflicted file in magit-status opens a VS Code-style
;; 3-way merge: ours | theirs on top, the merged result below.
(use-package ediff
  :ensure nil
  :custom
  (ediff-window-setup-function #'ediff-setup-windows-plain) ; no separate control frame
  (ediff-split-window-function #'split-window-horizontally)
  (ediff-show-ancestor nil)             ; bottom shows only the merged result
  :hook
  (ediff-keymap-setup . (lambda () (keymap-set ediff-mode-map "d" #'rsr/ediff-copy-both-to-C))))

(defun rsr/ediff-copy-both-to-C ()
  "Put A's region then B's into the merge buffer, without ediff's markers.
`+' does the same but wraps them in `ediff-combination-pattern' lines."
  (interactive)
  (let ((n ediff-current-difference))
    (ediff-copy-diff n nil 'C nil
                     (concat (ediff-get-region-contents n 'A ediff-control-buffer)
                             (ediff-get-region-contents n 'B ediff-control-buffer)))))

;; forge — GitHub issues and PRs inside magit (N in a magit buffer)
;; The token lives in `my/secrets-file' as `my/github-token', not in
;; authinfo.  gcal.el usually loads that file at startup; otherwise decrypt it
;; on the first GitHub request.  Other hosts still fall through to auth-source.
(use-package forge
  :ensure t
  :after magit
  :config
  (defun rsr/ghub-token-from-secrets (host _username _package &rest _)
    (when (member host '("api.github.com" "github.com"))
      (unless (boundp 'my/github-token)
        (my/load-secrets))
      my/github-token))
  (advice-add 'ghub--token :before-until #'rsr/ghub-token-from-secrets))

;; orgit / orgit-forge — C-c l in a magit or forge buffer stores an org link to
;; the repo, commit, log, file or PR/issue; following it reopens that buffer.
;; Their autoloads register the link types once org and magit are loaded.
(use-package orgit
  :ensure t
  :defer t)

(use-package orgit-forge
  :ensure t
  :defer t
  :config
  ;; orgit-forge only links topics selected by the region.  Also link the one
  ;; at point, and keep the repo's status link from competing with it (org
  ;; would otherwise prompt for which of the two to store).
  (advice-add 'orgit-topic-store :before-until #'rsr/orgit-topic-store-at-point)
  (advice-add 'orgit-status-store :before-while #'rsr/magit-no-topic-at-point))

(defun rsr/magit-topic-at-point ()
  "Return the PR or issue at point in a magit buffer, without a region."
  (when-let* (((derived-mode-p 'magit-mode))
              ((not (region-active-p)))
              (section (magit-current-section))
              ((memq (oref section type) '(issue pullreq))))
    (oref section value)))

(defun rsr/magit-no-topic-at-point ()
  "Return non-nil unless point is on a PR or issue."
  (not (rsr/magit-topic-at-point)))

(defun rsr/orgit-topic-store-at-point ()
  "Store a link to the PR or issue at point, if any."
  (when-let ((topic (rsr/magit-topic-at-point)))
    (orgit-topic-store-1 topic)
    t))

;; code-review — a PR's diff with its review threads inline, to read and answer
;; reviews.  Forge stores none of them (only the PR's conversation comments).
;; MELPA's build is from 2022 and fails on GitHub's current API, hence the
;; maintained fork.  Its GitHub token comes from the ghub advice above.
;; N v r (forge's menu) on a PR line or in a PR buffer.
(use-package code-review
  :ensure nil                           ; installed from the fork below, not MELPA
  :init
  (unless (package-installed-p 'code-review)
    (package-vc-install "https://github.com/doomelpa/code-review"))
  (with-eval-after-load 'forge
    (transient-append-suffix 'forge-dispatch "v p"
      '("v r" "review pull-request" code-review-forge-pr-at-point)))
  :defer t
  :config
  ;; ghub moved the `ghub-graphql' it calls into a file it no longer loads.
  (require 'ghub-legacy)
  (advice-add 'code-review--trigger-hooks :after #'rsr/code-review-decorate))

(defface rsr/code-review-comment
  '((t :background "#2b2a20" :extend t))
  "Block behind each review comment, a warm tint against the navy diff.")

(defun rsr/code-review-decorate (buff-name &rest _)
  "Colour the diff lines in BUFF-NAME and set its comments off as blocks.
Magit now paints a hunk only when one of its own commands shows it, which
code-review's buffer never goes through, so its +/- lines stayed plain.
Paint directly: code-review marks a parent section hidden while showing
it, and magit's own updater skips hunks under a hidden parent."
  (with-current-buffer buff-name
    (remove-overlays (point-min) (point-max) 'rsr/code-review-comment t)
    (with-silent-modifications
      (save-excursion
        (magit-map-sections
         (lambda (section)
           (cond
            ((and (magit-hunk-section-p section) (not (oref section painted)))
             (goto-char (oref section start))
             (magit-section-paint section nil))
            ((or (object-of-class-p section 'code-review-base-comment-section)
                 (object-of-class-p section 'code-review-comment-section))
             (let ((ov (make-overlay (oref section start) (oref section end))))
               (overlay-put ov 'rsr/code-review-comment t)
               (overlay-put ov 'face 'rsr/code-review-comment)
               ;; Below hl-line (-50), so the cursor line still shows.
               (overlay-put ov 'priority -60))))))))))

;; diff-hl — show git changes in fringe while editing (like VS Code git gutter)
(use-package diff-hl
  :ensure t
  :hook
  (prog-mode    . diff-hl-mode)
  (org-mode     . diff-hl-mode)
  (dired-mode   . diff-hl-dired-mode)
  :config
  (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh))

;; git-messenger — show last commit that touched the current line (on demand)
(use-package git-messenger
  :ensure t
  :defer t
  :custom
  (git-messenger:show-detail t)     ;; include full commit message, not just summary
  (git-messenger:use-magit-popup t)) ;; press 's' in popup to open full magit show
;; C-x v p (git-messenger README), in keymaps.el.

(provide 'magit_config)
;;; magit_config.el ends here
