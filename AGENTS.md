# Emacs config

Read `README.org` first, section "Shared with the home server".

Hard rules for agents working here:

- The task rules (`org-todo-keywords`, `org-agenda-files`, the `my/` paths in
  `modules/personal/paths.el`, the DELAYED skip, org-habit settings,
  `org-log-done`, `org-log-into-drawer`, `org-deadline-warning-days`) are also
  used by the agenda Emacs on the home server `ghar`, which builds the phone's
  agenda. Changing one without the server changes the phone's agenda silently.
- Today the server uses copies (`real-init.el`, `paths-ghar.el` in
  `~/Stillness/Development/brain-app/tools/`). If you change a rule above,
  update those copies too, or tell the user they must.
- Once `modules/personal/org-rules.el` exists: it and `paths.el` must load in
  `emacs -Q` with only `org` and `org-habit`. No other packages, keybindings,
  capture templates, calendar or Toggl code, secrets, display-only code, or
  Mac-only absolute paths. Mac-only settings go in `gtd-config.el`.
- Never export, print, or copy secrets; see `docs/secrets.org`.
- Never commit or push unless the user asks.
