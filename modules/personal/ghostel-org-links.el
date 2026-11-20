;;; ghostel-org-links.el --- Org links, commits and PRs as links in ghostel -*- lexical-binding: t; -*-

;; Agents in ghostel terminals write references as Org links; this makes
;; them clickable the way ghostel already makes URLs and file:line clickable.
;;
;;   [[id:UUID][desc]], [[file:a/b.el::42]]   Org's own link machinery
;;   id:UUID, help:my/fn, info:..., man:...   plain Org links of safe types
;;   d36f133                                  commit, in magit
;;   #123, owner/repo#123, github URLs        pull request or issue, in forge
;;   LIN-123                                  Linear issue (teams you list)
;;
;; Ghostel has no hook for extra link kinds, so two advices hang off its
;; internals.  `ghostel--detect-urls' (:after) scans the same changed lines
;; ghostel just scanned; `ghostel--open-link' (:before-until) opens what this
;; file linked, since RET, mouse clicks, embark and eldoc all go through it.
;; tests/ghostel-org-links-test.el fails loudly if either internal changes.
;;
;; Cost: only the lines ghostel rescans (debounced, changed rows only), plain
;; regexp searches, no disk or git access until a link is opened.  See
;; tests/ghostel-org-links-bench.el for the numbers.
;;
;; The links carry their own `ghostel-link-id' (not ghostel's), so ghostel
;; treats them like OSC 8 links: it never overwrites or strips them.  This
;; file strips its own when their text is gone.

(require 'cl-lib)
(require 'subr-x)

(declare-function ghostel--wrap-joined-region "ghostel-links")
(declare-function ghostel--wrap-offset-to-pos "ghostel-links")
(declare-function ghostel--wrap-fragments "ghostel-links")
(declare-function ghostel--soft-wrap-line-beginning "ghostel-links")
(declare-function ghostel--soft-wrap-line-end "ghostel-links")
(declare-function org-link-open-from-string "org")
(declare-function magit-show-commit "magit-diff")
(declare-function forge-get-pullreq "forge-pullreq")
(declare-function forge-get-issue "forge-issue")
(declare-function forge-get-repository "forge-repo")
(declare-function forge-get-topic "forge-topic")
(declare-function forge-topic-setup-buffer "forge-topic")
(declare-function forge-visit-topic-from-url "forge-commands")
(defvar ghostel-link-map)
(defvar ghostel--soft-wrap-row-limit)
(defvar ghostel--cursor-char-pos)
(defvar ghostel--inhibit-active-line-skip)
(defvar org-link-frame-setup)

(defgroup rsr/ghostel-org-links nil
  "Org links, commits and pull requests as links in ghostel."
  :group 'ghostel)

(defcustom rsr/ghostel-org-links t
  "Non-nil makes Org links, commits and PRs in ghostel output clickable."
  :type 'boolean)

(defcustom rsr/ghostel-org-link-types
  '("id" "file" "help" "info" "man" "mailto" "doi" "orgit" "orgit-rev" "orgit-log")
  "Org link types linked when written plainly, as in id:UUID.
Bracket links [[TYPE:...]] are linked for any type but these never:
`rsr/ghostel-org-link-unsafe-types'."
  :type '(repeat string))

(defconst rsr/ghostel-org-link-unsafe-types '("elisp" "shell")
  "Link types that run code; an agent's output must not be one click from that.")

(defcustom rsr/ghostel-org-link-commits t
  "Non-nil links commit hashes (7 to 40 hex digits, letters and digits mixed)."
  :type 'boolean)

(defcustom rsr/ghostel-org-link-pulls t
  "Non-nil links #123 and opens GitHub pull and issue URLs in forge."
  :type 'boolean)

(defcustom rsr/ghostel-org-link-linear-teams nil
  "Linear team keys whose issue ids (KEY-123) are linked, such as (\"ENG\").
Empty means none: KEY-123 alone also matches UTF-8 and SHA-256."
  :type '(repeat string))

(defcustom rsr/ghostel-org-links-max-per-scan 1000
  "Most links one scan adds; the rest of that scan's text stays plain.
Each link costs about 8 microseconds.  Agent prose has about ten per KB;
a scan holding more than this is a hex dump or a log, and linking all of
it would stall a redraw (14,000 links in a 100 KB chunk took 113 ms)."
  :type 'integer)

(defcustom rsr/ghostel-org-link-linear-url "https://linear.app/issue/%s"
  "Format for a Linear issue's URL; %s is the issue id."
  :type 'string)

;;;; Patterns

(defconst rsr/ghostel-org-links--bracket-re
  "\\[\\[\\([^][\n]+\\)\\]\\(?:\\[[^][\n]*\\]\\)?\\]"
  "An Org bracket link; group 1 is the target.")

;; Each pattern starts with something literal (#, /, a word start) and the
;; boundaries around a match are checked in Lisp afterwards.  A leading
;; \(?:^\|[^...]\) group defeats the regexp engine's skip-ahead, so it tries
;; every character: the owner/repo#N pattern took 3.3 ms per 100 KB that way
;; while finding nothing, 0.12 ms this way.

(defconst rsr/ghostel-org-links--commit-re "\\<[0-9a-f]\\{7,40\\}\\>"
  "A commit hash candidate.")

(defconst rsr/ghostel-org-links--pull-re "#\\([0-9]\\{1,6\\}\\)"
  "A #123 candidate; group 1 is the number.")

(defconst rsr/ghostel-org-links--repo-pull-re "/\\([[:alnum:]_.-]+\\)#\\([0-9]\\{1,6\\}\\)"
  "The /repo#123 half of owner/repo#123; group 1 the repository, 2 the number.
The owner before the slash is read back in Lisp: only what GitHub allows
(ASCII letters, digits, inner hyphens), so example.com/page#12 is not one.
A plain #123 means the terminal's own repository, which is wrong when an
agent talks about another project, so the qualified form matters.")

(defun rsr/ghostel-org-links--wordish-p (text i chars)
  "Non-nil when TEXT has a letter, a digit or one of CHARS (a string) at I.
Nil outside TEXT, so a match at either end of it passes."
  (and (>= i 0) (< i (length text))
       (let ((c (aref text i)))
         (or (memq (get-char-code-property c 'general-category) '(Lu Ll Lt Lm Lo Nd))
             (seq-contains-p chars c)))))

(defun rsr/ghostel-org-links--owner-start (text slash)
  "Start of the GitHub owner name ending just before SLASH in TEXT, or nil."
  (let ((i slash))
    (while (and (> i 0) (< (- slash i) 39)
                (let ((c (aref text (1- i))))
                  (or (<= ?a c ?z) (<= ?A c ?Z) (<= ?0 c ?9) (eq c ?-))))
      (setq i (1- i)))
    (and (< i slash)
         (not (eq (aref text i) ?-))
         (not (eq (aref text (1- slash)) ?-))
         (not (rsr/ghostel-org-links--wordish-p text (1- i) "_./-"))
         i)))

(defconst rsr/ghostel-org-links-placeholder-owners
  '("owner" "user" "username" "org" "organization" "you" "your" "your-org"
    "your-name" "me" "name" "example" "foo" "someone")
  "Owners that are an example in prose, never linked (case ignored).")

(defconst rsr/ghostel-org-links-placeholder-repos
  '("repo" "repository" "project" "your-repo" "name" "example" "bar")
  "Repositories that are an example in prose, never linked (case ignored).")

(defun rsr/ghostel-org-links--real-repo-ref-p (owner repo)
  "Non-nil when OWNER/REPO may name a real repository.
Not a placeholder, and not a path that exists here (docs/guide.md#12 is a
file and an anchor).  Whether it exists on GitHub is asked only on click."
  (not (or (member (downcase owner) rsr/ghostel-org-links-placeholder-owners)
           (member (downcase repo) rsr/ghostel-org-links-placeholder-repos)
           (file-exists-p (expand-file-name (concat owner "/" repo))))))

(defvar rsr/ghostel-org-links--plain-re-cache nil
  "(TYPES . REGEXP) for `rsr/ghostel-org-link-types'.")

(defun rsr/ghostel-org-links--plain-re ()
  "Regexp for plain Org links of `rsr/ghostel-org-link-types'."
  (unless (equal (car rsr/ghostel-org-links--plain-re-cache) rsr/ghostel-org-link-types)
    (setq rsr/ghostel-org-links--plain-re-cache
          (cons rsr/ghostel-org-link-types
                (concat "\\<\\(?:"
                        (regexp-opt rsr/ghostel-org-link-types)
                        "\\):[^][ \t\n<>()\"'`]*[^][ \t\n<>()\"'`.,;:!?]"))))
  (cdr rsr/ghostel-org-links--plain-re-cache))

(defun rsr/ghostel-org-links--linear-re ()
  "Regexp for Linear issue ids of the listed teams; group 1 the id, or nil."
  (when rsr/ghostel-org-link-linear-teams
    (concat "\\(?:^\\|[^[:alnum:]_-]\\)\\(\\(?:"
            (regexp-opt rsr/ghostel-org-link-linear-teams)
            "\\)-[0-9]+\\)\\(?:$\\|[^[:alnum:]_]\\)")))

(defun rsr/ghostel-org-links--unsafe-p (link)
  "Non-nil when LINK, a link target, is of a type that runs code."
  (and (string-match "\\`\\([^:]*\\):" link)
       (member (match-string 1 link) rsr/ghostel-org-link-unsafe-types)))

(defun rsr/ghostel-org-links--commit-p (s)
  "Non-nil when hex string S has a letter and a digit, as hashes do."
  (and (string-match-p "[a-f]" s) (string-match-p "[0-9]" s)))

;;;; Detection

(defvar-local rsr/ghostel-org-links--counter 0
  "Source of this file's `ghostel-link-id' values.")

(defun rsr/ghostel-org-links--ours-p (pos)
  "Non-nil when the link at POS was attached by this file."
  (eq (car-safe (get-text-property pos 'ghostel-link-id)) 'rsr-org))

(defun rsr/ghostel-org-links--blocked-p (fragments raw active override)
  "Non-nil when the match over FRAGMENTS must be left as it is.
RAW is its text, ACTIVE the cursor line's (BOL . EOL) or nil.  Skips the
prompt, the cursor's line, an OSC 8 link, and a link of ours already over
this text.  Over one of ghostel's detected links: OVERRIDE (a bracket link
holding a path or URL) replaces it, otherwise the match yields (a hash
inside a URL)."
  (let ((blocked nil) (current t))
    (pcase-dolist (`(,start . ,stop) fragments)
      (when (or (get-text-property start 'ghostel-prompt)
                (and active (>= start (car active)) (<= start (cdr active))))
        (setq blocked t))
      (let ((pos start))
        (while (and (not blocked) (< pos stop))
          (when (and (get-text-property pos 'help-echo)
                     (not (rsr/ghostel-org-links--ours-p pos))
                     (not (and override
                               (eq (car-safe (get-text-property pos 'ghostel-link-id))
                                   'ghostel-detected))))
            (setq blocked t))
          (setq pos (next-single-property-change pos 'help-echo nil stop))))
      (unless (and (rsr/ghostel-org-links--ours-p start)
                   (equal raw (get-text-property start 'ghostel-link-text)))
        (setq current nil)))
    (or blocked current)))

(defun rsr/ghostel-org-links--linkify (fragments target raw)
  "Mark FRAGMENTS as a link to TARGET, an Org bracket link string."
  (let ((props (list 'help-echo target
                     'mouse-face 'highlight
                     'keymap ghostel-link-map
                     'ghostel-link-text raw
                     'ghostel-link-id (cons 'rsr-org
                                            (cl-incf rsr/ghostel-org-links--counter)))))
    (pcase-dolist (`(,start . ,stop) fragments)
      (add-text-properties start stop props))))

(defun rsr/ghostel-org-links--any-set-p (bits from to)
  "Non-nil when any of BITS FROM..TO (exclusive) is set."
  (let ((i (max 0 from)) (to (min to (length bits))) (hit nil))
    (while (and (not hit) (< i to))
      (setq hit (aref bits i) i (1+ i)))
    hit))

(defun rsr/ghostel-org-links--set-bits (bits from to)
  "Set BITS FROM..TO (exclusive)."
  (let ((i (max 0 from)) (to (min to (length bits))))
    (while (< i to) (aset bits i t) (setq i (1+ i)))))

(defun rsr/ghostel-org-links--drop-stranded (begin end matched)
  "Remove this file's links in BEGIN..END that no match covers.
MATCHED is a bool-vector over BEGIN..END: a set bit is a matched position.
Bitmaps, not range lists: a page of hash-like tokens has thousands of
matches, and comparing each with each made one scan take seconds."
  (let ((pos begin))
    (while (setq pos (text-property-not-all pos end 'ghostel-link-id nil))
      (let ((stop (next-single-property-change pos 'ghostel-link-id nil end)))
        (when (and (rsr/ghostel-org-links--ours-p pos)
                   (not (rsr/ghostel-org-links--any-set-p
                         matched (- pos begin) (- stop begin))))
          (remove-text-properties pos stop '(help-echo nil mouse-face nil keymap nil
                                                       ghostel-link-id nil
                                                       ghostel-link-text nil)))
        (setq pos stop)))))

(defun rsr/ghostel-org-links-scan (begin end)
  "Link Org links, commits, PRs and Linear ids in BEGIN..END.
BEGIN..END are whole logical lines, as `ghostel--detect-urls' returns them."
  ;; The patterns use \\< and \\>, which follow the buffer's syntax table,
  ;; and ghostel's makes . - _ # / word characters: a hash ending a sentence
  ;; would not end a word.  Scan under the standard table, as the tests do.
  (with-syntax-table (standard-syntax-table)
    (rsr/ghostel-org-links--scan-1 begin end)))

(defun rsr/ghostel-org-links--scan-1 (begin end)
  "Do `rsr/ghostel-org-links-scan' for BEGIN..END."
  (let* ((inhibit-read-only t)
         (inhibit-modification-hooks t)
         (active (unless ghostel--inhibit-active-line-skip
                   (let ((p (or ghostel--cursor-char-pos (point))))
                     (cons (ghostel--soft-wrap-line-beginning p ghostel--soft-wrap-row-limit)
                           (ghostel--soft-wrap-line-end p ghostel--soft-wrap-row-limit)))))
         (joined (ghostel--wrap-joined-region begin end ghostel--soft-wrap-row-limit))
         (text (car joined))
         (chunks (cdr joined))
         (case-fold-search nil)
         ;; Buffer positions matched (over BEGIN..END) and string offsets
         ;; claimed by an earlier pass (over TEXT).
         (matched (make-bool-vector (- end begin) nil))
         (claimed (make-bool-vector (length text) nil))
         (budget rsr/ghostel-org-links-max-per-scan))
    (cl-flet ((try (mbeg mend target override)
                ;; Earlier passes win over later ones.
                (unless (or (<= budget 0)
                            (rsr/ghostel-org-links--any-set-p claimed mbeg mend))
                  (cl-decf budget)
                  (rsr/ghostel-org-links--set-bits claimed mbeg mend)
                  (let* ((beg (ghostel--wrap-offset-to-pos mbeg chunks))
                         (stop (ghostel--wrap-offset-to-pos mend chunks))
                         (raw (substring-no-properties text mbeg mend))
                         (fragments (ghostel--wrap-fragments beg stop)))
                    (rsr/ghostel-org-links--set-bits matched (- beg begin) (- stop begin))
                    (unless (rsr/ghostel-org-links--blocked-p fragments raw active override)
                      (rsr/ghostel-org-links--linkify fragments target raw))))))
      (let ((offset 0))
        (while (string-match rsr/ghostel-org-links--bracket-re text offset)
          (setq offset (match-end 0))
          (let ((mbeg (match-beginning 0))
                (target (match-string-no-properties 1 text)))
            (unless (rsr/ghostel-org-links--unsafe-p target)
              (try mbeg offset (concat "[[" target "]]") t)))))
      (let ((offset 0) (re (rsr/ghostel-org-links--plain-re)))
        (while (string-match re text offset)
          (let ((mbeg (match-beginning 0)))
            (setq offset (match-end 0))
            (unless (rsr/ghostel-org-links--wordish-p text (1- mbeg) "_/.-")
              (try mbeg offset (concat "[[" (substring-no-properties text mbeg offset) "]]")
                   nil)))))
      (when rsr/ghostel-org-link-commits
        (let ((offset 0))
          (while (string-match rsr/ghostel-org-links--commit-re text offset)
            (let ((mbeg (match-beginning 0)))
              (setq offset (match-end 0))
              (let ((hash (substring-no-properties text mbeg offset)))
                (when (and (rsr/ghostel-org-links--commit-p hash)
                           (not (rsr/ghostel-org-links--wordish-p text (1- mbeg) "_/.:#-"))
                           (not (rsr/ghostel-org-links--wordish-p text offset "_/-")))
                  (try mbeg offset (concat "[[rsr-commit:" hash "]]") nil)))))))
      (when rsr/ghostel-org-link-pulls
        (let ((offset 0))
          (while (string-match rsr/ghostel-org-links--repo-pull-re text offset)
            (let* ((slash (match-beginning 0))
                   (repo (match-string-no-properties 1 text))
                   (number (match-string-no-properties 2 text))
                   (mend (match-end 0))
                   (owner-beg (rsr/ghostel-org-links--owner-start text slash)))
              (setq offset (1+ slash))
              (when (and owner-beg
                         (not (rsr/ghostel-org-links--wordish-p text mend "_")))
                (let ((owner (substring-no-properties text owner-beg slash)))
                  (when (rsr/ghostel-org-links--real-repo-ref-p owner repo)
                    (try owner-beg mend
                         (concat "[[rsr-pull:" owner "/" repo "#" number "]]") nil)))))))
        (let ((offset 0))
          (while (string-match rsr/ghostel-org-links--pull-re text offset)
            (let ((mbeg (match-beginning 0))
                  (number (match-string-no-properties 1 text)))
              (setq offset (match-end 0))
              (unless (or (rsr/ghostel-org-links--wordish-p text (1- mbeg) "_&#/")
                          (rsr/ghostel-org-links--wordish-p text offset "_"))
                (try mbeg offset (concat "[[rsr-pull:" number "]]") nil))))))
      (when-let* ((re (rsr/ghostel-org-links--linear-re)))
        (let ((offset 0))
          (while (string-match re text offset)
            (setq offset (match-end 1))
            (try (match-beginning 1) (match-end 1)
                 (concat "[[" (format rsr/ghostel-org-link-linear-url
                                      (match-string-no-properties 1 text))
                         "]]")
                 nil)))))
    (rsr/ghostel-org-links--drop-stranded begin end matched)))

(defun rsr/ghostel-org-links--after-detect (bounds &rest _)
  "Scan the lines `ghostel--detect-urls' just scanned; return its BOUNDS.
:filter-return advice, so ghostel's own return value passes through."
  (when (and rsr/ghostel-org-links (consp bounds))
    (condition-case err
        (rsr/ghostel-org-links-scan (car bounds) (cdr bounds))
      (error (message "ghostel-org-links: %s" (error-message-string err)))))
  bounds)

;;;; Opening

(defun rsr/ghostel-org-links--github-topic-url-p (url)
  (string-match-p "\\`https://github\\.com/[^/]+/[^/]+/\\(?:pull\\|issues\\)/[0-9]+\\'" url))

(defun rsr/ghostel-org-links-open (url)
  "Open URL if it is one of this file's links; non-nil when handled.
:before-until advice on `ghostel--open-link'."
  (cond
   ((not (stringp url)) nil)
   ((and rsr/ghostel-org-link-pulls
         (rsr/ghostel-org-links--github-topic-url-p url)
         (require 'forge nil t))
    (forge-visit-topic-from-url url)
    t)
   ((string-match "\\`\\[\\[\\(.*\\)\\]\\]\\'" url)
    (let ((link (match-string 1 url)))
      (cond
       ((rsr/ghostel-org-links--unsafe-p link)
        (user-error "Not opening a code-running link from a terminal: %s" link))
       ((string-prefix-p "rsr-commit:" link)
        (require 'magit)
        (magit-show-commit (substring link (length "rsr-commit:"))))
       ((string-match "\\`rsr-pull:\\(?:\\(.+\\)#\\)?\\([0-9]+\\)\\'" link)
        (rsr/ghostel-org-links--open-pull (string-to-number (match-string 2 link))
                                          (match-string 1 link)))
       (t
        (require 'org)
        ;; Like ghostel's file links: the terminal keeps its window.
        (let ((org-link-frame-setup (cons '(file . find-file-other-window)
                                          org-link-frame-setup)))
          (org-link-open-from-string (concat "[[" link "]]"))))))
    t)))

(defun rsr/ghostel-org-links--open-pull (number &optional repo)
  "Open pull request or issue NUMBER in forge, else on the web.
REPO is \"owner/name\" on GitHub; nil means this directory's repository."
  (let* ((url (and repo (format "https://github.com/%s" repo)))
         (forge-repo (and (require 'forge nil t)
                          (ignore-errors
                            (if url
                                (forge-get-repository url nil :tracked?)
                              (forge-get-repository :tracked nil 'notatpt)))))
         (topic (and forge-repo (ignore-errors (forge-get-topic forge-repo number)))))
    (cond
     (topic (forge-topic-setup-buffer topic))
     ;; Not tracked in forge: ask GitHub whether the repository exists, so a
     ;; placeholder or a typo never opens a 404 page.  No gh: just open it.
     ((and url (executable-find "gh")
           (not (eq 0 (call-process "gh" nil nil nil "api" (concat "repos/" repo) "--silent"))))
      (user-error "%s is not a GitHub repository (or gh cannot see it)" repo))
     ;; GitHub sends issues/N on to pull/N when N is a pull request.
     (url (browse-url (format "%s/issues/%d" url number)))
     ((cl-some (lambda (kind)
                 (eq 0 (call-process "gh" nil nil nil kind "view"
                                     (number-to-string number) "--web")))
               '("pr" "issue"))
      (message "#%d is not in forge's database; opened it on the web" number))
     (t (user-error "#%d is not a pull request or issue of the repository in %s; \
write owner/repo#%d for another one"
                    number (abbreviate-file-name default-directory) number)))))

;;;; Installing

(defconst rsr/ghostel-org-links-needed-functions
  '(ghostel--detect-urls ghostel--open-link ghostel--wrap-joined-region
    ghostel--wrap-offset-to-pos ghostel--wrap-fragments
    ghostel--soft-wrap-line-beginning ghostel--soft-wrap-line-end)
  "Ghostel internals this file calls or advises.")

(defconst rsr/ghostel-org-links-needed-variables
  '(ghostel-link-map ghostel--soft-wrap-row-limit ghostel--cursor-char-pos
    ghostel--inhibit-active-line-skip)
  "Ghostel internals this file reads.")

(defun rsr/ghostel-org-links-missing ()
  "The ghostel internals this file needs that are gone, or nil."
  (append (seq-remove #'fboundp rsr/ghostel-org-links-needed-functions)
          (seq-remove #'boundp rsr/ghostel-org-links-needed-variables)))

(defun rsr/ghostel-org-links-install ()
  "Add the two advices to ghostel's internals, or warn that ghostel changed."
  (if-let* ((missing (rsr/ghostel-org-links-missing)))
      (display-warning 'ghostel-org-links
                       (format "ghostel changed; Org links in terminals are OFF.  Missing: %S"
                               missing)
                       :error)
    (advice-add 'ghostel--detect-urls :filter-return #'rsr/ghostel-org-links--after-detect)
    (advice-add 'ghostel--open-link :before-until #'rsr/ghostel-org-links-open)))

(defun rsr/ghostel-org-links-uninstall ()
  "Remove the two advices."
  (advice-remove 'ghostel--detect-urls #'rsr/ghostel-org-links--after-detect)
  (advice-remove 'ghostel--open-link #'rsr/ghostel-org-links-open))

(with-eval-after-load 'ghostel-links
  (rsr/ghostel-org-links-install))

(provide 'ghostel-org-links)
;;; ghostel-org-links.el ends here
