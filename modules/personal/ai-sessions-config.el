;;; ai-sessions-config.el --- agent-sessions dashboard -*- lexical-binding: t -*-

;;; Commentary:
;; The dashboard for Claude/Codex/pi sessions, and the channel `emacs-share'
;; and agent hooks report through.  The package lives in the customize-agents
;; repo and is loaded from there.  Every agent runs in a keel terminal
;; (agent-sessions-keel.el); C-c o t is bound in keymaps.el, C-c i i /
;; C-c i p in terminal-config.el.  C-c i w is the planning workflow menu
;; (agent-workflow.el): lowercase opens a stage, uppercase its review, `-a'
;; cycles the agent (kept until changed), `-c' opens a child of the current
;; session, `y' bring in.  `rsr/ai-map' is defined in keymaps.el.
;; C-c i k kills the current agent (or picks one); C-c i l goes back to the
;; last agent viewed (again to toggle).  The full
;; dashboard (C-c s d) and working-view picker (C-c s v; C-u for sidebar)
;; live on `C-c s' (`rsr/agent-jump-map', loaded from `agent-jump').
;; Hook wiring into ~/.claude, ~/.codex and Pi is one-time:
;;   M-x rsr/agent-sessions-install

;;; Code:

(defun rsr/agent-sessions-org-agenda (&optional arg)
  "Run `org-agenda' from the normal window beside the agent dashboard."
  (interactive "P")
  (when (window-parameter nil 'window-side)
    (let ((window (or (get-mru-window nil nil t)
                      (window-main-window))))
      (when (window-live-p window)
        (select-window window))))
  (org-agenda arg))

(add-to-list 'load-path
             (expand-file-name "~/Stillness/Development/customize-agents/main/emacs/agent-sessions"))
(if (not (and (require 'agent-sessions nil t)
              (require 'agent-workflow nil t)))
    (display-warning 'ai-sessions-config
                     "agent-sessions not found on load-path; agent commands (C-c s, C-c i k/l/r/w) are unavailable.")
  (setq rsr/agent-sessions-terminal 'keel)
  ;; Workspace jump (C-c s / C-c S, bound in keymaps.el); a missing file costs the jump, not the dashboard.
  (require 'agent-jump nil t)
  ;; The database defaults to ~/.emacs.d/agent-sessions.db (gitignored).

  (keymap-set rsr/ai-map "k" #'rsr/agent-sessions-kill-agent)      ; C-c i k
  (keymap-set rsr/ai-map "l" #'rsr/agent-sessions-visit-last-agent) ; C-c i l
  (keymap-set rsr/ai-map "r" #'rsr/agent-sessions-send-region)   ; C-c i r
  (keymap-set rsr/ai-map "w" #'rsr/agent-workflow-menu)           ; C-c i w

  ;; Org's agenda dispatcher cannot run while a dedicated side window is
  ;; selected.  Keep `C-c a' intact, but start it in the window beside us.
  (define-key rsr/agent-sessions-mode-map [remap org-agenda]
              #'rsr/agent-sessions-org-agenda)

  (with-eval-after-load 'ghostel
    (define-key ghostel-mode-map (kbd "C-c C-l") #'rsr/agent-session-insert-org-link))

  (add-to-list 'project-switch-commands '(rsr/agent-session-switch-or-new "Agent Session"))

  ;; Advice on the terminal packages, focus hook, Org link type, C-x p a, server.
  (rsr/agent-session-setup))

(provide 'ai-sessions-config)
;;; ai-sessions-config.el ends here
