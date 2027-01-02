;;; gatsby-ai.el --- ai code helper -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(require 'gatsby--utility)
(require 'seq)
(require 'map)

(use-package omnigent
  :ensure (:host github :repo "junyi-hou/emacs-omnigent")
  :custom
  (omnigent-side-window-width 0.2)
  (omnigent-transport-session-limit 20)
  (omnigent-completion-frontend 'corfu)
  (omnigent-session-default-agent "codex-native-ui")
  (omnigent-session-agent-overrides
   '(("codex-native-ui" (model_override . "gpt-6.3-astra") (reasoning_effort . "low")
      (terminal_launch_args
       .
       ["--sandbox"
        "workspace-write"
        "--ask-for-approval"
        "on-request"
        "-c"
        "approvals_reviewer=\"auto_review\""]))
     ("claude-native-ui"
      (model_override . "claude-opus-5-5")
      (terminal_launch_args . ["--permission-mode" "auto"]))))
  (omnigent-side-chat-display-action
   '(display-buffer-in-side-window (side . right) (window-width . 0.2)))

  ;; self-hosted omnigent server
  (omnigent-server-url "https://junyi-hou.duckdns.org")
  (omnigent-username "junyi.yi.hou@gmail.com")
  (omnigent-password-function #'gatsby>>omnigent-password)
  (omnigent-auto-register-host t)
  (omnigent-session-use-random-worktree t)
  (omnigent-remove-worktree-if-archive t)
  (omnigent-host-address-function #'gatsby>>omnigent-host-address-function)

  :hook
  (omnigent-session-mode
   .
   (lambda ()
     (gatsby>>put-mode-to-evil-state
      '(omnigent-session-mode
        omnigent-memory-mode
        omnigent-memory-detail-mode
        omnigent-automations-mode
        omnigent-workflow-list-mode
        omnigent-workflow-detail-mode)
      'motion)))

  :init
  (defun gatsby>>omnigent-password ()
    (sops-retrieve-secret "home-omnigent-server" t))

  (defun gatsby>>omnigent-host-address-function (context)
    (let* ((host-name (map-nested-elt context '(host name))))
      (cond
       ((equal host-name "raspberrypi")
        (sops-retrieve-secret "rpi-server-ip" t))
       ((equal host-name "laptop")
        "127.0.0.1")
       (t
        (user-error "Unrecognized host name")))))

  :config

  (defun gatsby>>omnigent-with-github-token (launch &rest args)
    "Forward the GitHub token only to the Omnigent host and its runners."
    (let ((process-environment (copy-sequence process-environment)))
      (when-let* ((token (sops-retrieve-secret "env/GITHUB_PAT_KEY" t)))
        (setenv "GH_TOKEN" token)
        (let* ((key "OMNIGENT_RUNNER_ENV_PASSTHROUGH")
               (names (split-string (or (getenv key) "") "," t)))
          (setenv key (string-join (cons "GH_TOKEN" (delete "GH_TOKEN" names)) ","))))
      (apply launch args)))

  (advice-add 'omnigent--launch-host :around #'gatsby>>omnigent-with-github-token)

  (gatsby>defcommand gatsby>omnigent-open-eshell-at-workspace-root ()
    (let ((default-directory (omnigent-workspace-default-directory)))
      (when (and (file-remote-p default-directory)
                 (not (y-or-n-p (format "Open Eshell in %s? " default-directory))))
        (user-error "Canceled opening remote Eshell"))
      (call-interactively #'gatsby>eshell-open-or-switch)))

  (gatsby>defcommand gatsby>omnigent-magit-status-at-workspace-root ()
    (let ((default-directory (omnigent-workspace-default-directory)))
      (when (and (file-remote-p default-directory)
                 (not
                  (y-or-n-p (format "Open magit status in %s? " default-directory))))
        (user-error "Canceled opening remote magit status"))
      (call-interactively #'magit-status)))

  (defun gatsby>magit-commit-from-omnigent (args)
    "Select an Omnigent session and open a commit draft with Magit ARGS."
    (interactive (list (magit-commit-arguments)))
    (let* ((directory
            (file-name-as-directory
             (or (magit-toplevel) (user-error "No Git worktree here"))))
           (choices
            (thread-last
             (omnigent-sessions-visible)
             (seq-filter
              (lambda (session)
                (let ((root (alist-get 'workspace session))
                      (host (alist-get 'host_id session)))
                  (and (stringp root)
                       (stringp host)
                       (stringp (alist-get 'id session))
                       (not (equal (alist-get 'permission_level session) 1))
                       (ignore-errors
                         (let ((workspace
                                (file-name-as-directory
                                 (omnigent-workspace-local-filename
                                  root "" (omnigent-workspace-host-mapping session)))))
                           (or (string-prefix-p workspace directory)
                               (and (equal
                                     (file-remote-p workspace)
                                     (file-remote-p directory))
                                    (string-prefix-p
                                     (file-name-as-directory (file-truename workspace))
                                     (file-name-as-directory
                                      (file-truename directory)))))))))))
             (mapcar
              (lambda (session)
                (cons
                 (format "%s [%s]"
                         (or (alist-get 'title session) "Untitled")
                         (alist-get 'id session))
                 session))))))
      (unless choices
        (user-error "No Omnigent sessions for this worktree"))
      (let*
          ((session
            (cdr (assoc (completing-read "Omnigent session: " choices nil t) choices)))
           (title (or (alist-get 'title session) "Untitled"))
           (callback
            (lambda (status response)
              (if (omnigent-transport-success-p status)
                  (let ((commit-message (string-trim response))
                        (default-directory directory))
                    (cond
                     ((string-empty-p commit-message)
                      (message "The side chat returned an empty commit message"))
                     ((apply #'magit-git-success "commit" "--dry-run" args)
                      (magit-commit-create
                       (append args (list "--edit" "-m" commit-message))))
                     (t
                      (message
                       "Check the staged changes and resolve any conflicts before committing"))))
                (omnigent--action-result
                 "Generate commit message for" title status response)))))
        (message "Generating commit message...")
        (omnigent-sessions-side-chat
         (alist-get 'id session)
         (lambda (status body)
           (if (omnigent-transport-success-p status)
               (let ((start-stream
                      (symbol-function 'omnigent-transport-start-session-stream)))
                 ;; A response can finish while the agent is still working.
                 (cl-letf (((symbol-function 'omnigent-transport-start-session-stream)
                            (lambda (session-id on-event &rest stream-args)
                              (apply start-stream
                                     session-id
                                     (lambda (name data)
                                       (unless (equal name "response.completed")
                                         (funcall on-event name data)))
                                     stream-args))))
                   (omnigent--side-chat-ask
                    (alist-get 'id body)
                    "Use the commit-message skill to draft a message for the changes being committed. Return only the commit message. Do not stage changes or create a commit."
                    callback
                    nil)))
             (funcall callback status body)))))))

  (with-eval-after-load 'magit-commit
    (transient-append-suffix
     'magit-commit 'magit-commit-create
     '("g" "Draft with Omnigent" gatsby>magit-commit-from-omnigent)))

  :evil-bind
  ((:maps omnigent-session-mode-map :states motion)
   ("C" . #'omnigent-session-create-project)
   ("c" . #'omnigent-sessions-create)
   ("M-RET" . #'omnigent-session-action-at-point)
   ("RET" . #'omnigent-session-open-at-point)
   ("r" . #'omnigent-session-refresh)
   ("SPC r" . #'omnigent-session-refresh)
   ("F" . #'omnigent-session-find-project)
   ("f" . #'omnigent-session-search-archived)
   ("zc" . #'omnigent-session-toggle-tree)
   ("zo" . #'omnigent-session-toggle-tree)
   ("+" . #'omnigent-session-increase-session-limit)
   ("-" . #'omnigent-session-decrease-session-limit)

   (:maps omnigent-conversation-mode-map :states (normal insert))
   ("M-RET" . #'omnigent-conversation-send)
   ("C-c C-c" . #'omnigent-conversation-interrupt)

   (:maps omnigent-conversation-mode-map :states normal)
   ("SPC s" . #'omnigent-conversation-side-chat)
   ("SPC c" . #'omnigent-sessions-create)
   ("SPC r" . #'omnigent-conversation-reconnect)
   ("SPC f" . #'omnigent-conversation-fork)
   ("SPC m" . #'omnigent-conversation-set-model)
   ("SPC t" . #'omnigent-conversation-set-effort)
   ("SPC p" . #'omnigent-conversation-set-permission)
   ("SPC u" . #'omnigent-generate-session-title)
   ("SPC q" . #'kill-buffer-and-window)

   (">" . #'omnigent-conversation-next-prompt)
   ("<" . #'omnigent-conversation-previous-prompt)

   (:maps omnigent-conversation-mode-map :states (visual normal))
   ("SPC a s" . #'omnigent-conversation-quote-response)
   ("SPC g g" . #'gatsby>omnigent-magit-status-at-workspace-root)
   ("SPC o s" . #'gatsby>omnigent-open-eshell-at-workspace-root)
   ("SPC o f" . #'omnigent-workspace-find-file)
   ("SPC SPC" . #'omnigent-session-action-at-point)

   ("zc" . #'omnigent-conversation-close-block)
   ("zo" . #'omnigent-conversation-open-block)

   (:maps omnigent-diff-mode-map :states (normal visual))
   ("SPC a s" . #'omnigent-diff-add-comment)
   ("SPC a k" . #'omnigent-diff-delete-comment)
   ("SPC a e" . #'omnigent-diff-edit-comment)
   ("C-c C-c" . #'omnigent-diff-attach-comments)

   (:maps omnigent-workflow-list-mode-map)
   ("M-RET" . #'omnigent-workflow-menu)
   ([remap evil-ret] . #'omnigent-workflow-view)

   (:maps omnigent-workflow-detail-mode-map)
   ("M-RET" . #'omnigent-workflow-section-menu)
   ([remap evil-ret] . #'omnigent-workflow-edit)
   (">" . #'outline-next-visible-heading)
   ("<" . #'outline-previous-visible-heading)
   ("zo" . #'omnigent-workflow-toggle)
   ("zc" . #'omnigent-workflow-toggle)
   ("r" . #'omnigent-workflow-refresh)

   (:maps omnigent-memory-list-mode-map)
   ("M-RET" . #'omnigent-memory-menu)
   ([remap evil-ret] . #'omnigent-memory-view)

   (:maps omnigent-automation-list-mode-map)
   ("M-RET" . #'omnigent-automation-menu)

   (:maps (visual normal motion))
   ("SPC a C" . #'omnigent-start-server)
   ("SPC a c" . #'omnigent-connect)
   ("SPC a r" . #'omnigent-refresh-all-connections)
   ("SPC a a" . #'omnigent-sessions-create-from-file)
   ("SPC a s" . #'omnigent-attach-file-to-session)))

(provide 'gatsby-ai)
;;; gatsby-ai.el ends here
