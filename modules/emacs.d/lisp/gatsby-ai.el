;;; gatsby-ai.el --- ai code helper -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(require 'gatsby--utility)

(use-package omnigent
  :ensure (:host github :repo "junyi-hou/emacs-omnigent")
  :custom
  (omnigent-side-window-width 0.2)
  (omnigent-transport-session-limit 100)
  (omnigent-completion-frontend 'corfu)
  (omnigent-session-default-agent "codex-native-ui")
  (omnigent-session-agent-overrides '(("polly" (harness_override . "codex"))))
  (omnigent-session-default-model "gpt-6.2-sol")
  (omnigent-session-default-reasoning-effort "low")
  (omnigent-side-chat-display-action
   '(display-buffer-in-side-window (side . right) (window-width . 0.2)))
  :hook
  (omnigent-ui-sessions-mode
   . (lambda () (gatsby>>put-mode-to-evil-state 'omnigent-ui-sessions-mode 'motion)))
  (omnigent-ui-workspace-mode
   . (lambda () (gatsby>>put-mode-to-evil-state 'omnigent-ui-workspace-mode 'motion)))
  :config
  (gatsby>defcommand gatsby>omnigent-prepare-current-change ()
    "Open a Magit commit editor with a draft for the current Omnigent session."
    (require 'magit)
    (pcase-let* ((`(,id . ,title) (omnigent-ui--action-target))
                 (directory
                  (file-name-as-directory (omnigent-ui--workspace-filename id ""))))
      (message "Generating commit message...")
      (omnigent-side-chat-ask
       id
       "Stage all changes you made and have not committed yet in this session, use commit-message skill to generate a commit message. Do not use tools or create a commit and return just the commit message."
       (lambda (status response)
         (if (omnigent-transport-success-p status)
             (let ((commit-message (string-trim response)))
               (if (string-empty-p commit-message)
                   (message "The side chat returned an empty commit message")
                 (let ((default-directory directory))
                   (if (and (magit-anything-staged-p)
                            (magit-git-success "commit" "--dry-run"))
                       (magit-commit-create (list "--edit" "-m" commit-message))
                     (message
                      "Stage the changes and resolve any conflicts before committing")))))
           (omnigent-ui--action-result
            "Generate commit message for" title status response))))))
  :evil-bind
  ((:maps omnigent-ui-sessions-mode-map :states motion)
   ("C" . #'omnigent-ui-create-project)
   ("c" . #'omnigent-sessions-create)
   ("a" . #'omnigent-ui-archive-at-point)
   ("d" . #'omnigent-ui-delete-at-point)
   ("RET" . #'omnigent-ui-sessions-open)
   ("r" . #'omnigent-ui-refresh)
   ("SPC r" . #'omnigent-ui-refresh)
   ("f" . #'omnigent-ui-find-project)
   ("m" . #'omnigent-ui-move-session)
   ("zc" . #'omnigent-ui-toggle-project)
   ("zo" . #'omnigent-ui-toggle-project)
   ("+" . #'omnigent-ui-increase-session-limit)
   ("-" . #'omnigent-ui-decrease-session-limit)

   (:maps omnigent-ui-workspace-mode-map :states motion)
   ("r" . #'omnigent-ui-workspace-refresh)
   ("SPC r" . #'omnigent-ui-workspace-refresh)
   ("RET" . #'omnigent-ui-workspace-diff)
   ("M-RET" . #'omnigent-ui-workspace-visit-file)
   ("SPC g g" . #'omnigent-ui-workspace-magit-status)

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
   ("SPC a" . #'omnigent-conversation-archive)
   ("SPC g c" . #'gatsby>omnigent-prepare-current-change)
   ("SPC g g" . #'magit-status)
   ("SPC u" . #'omnigent-ui-generate-session-title)

   ("zc" . #'omnigent-conversation-close-block)
   ("zo" . #'omnigent-conversation-open-block)

   (:maps (visual normal motion))
   ("SPC a C" . #'omnigent-start-server)
   ("SPC a c" . #'omnigent-connect)
   ("SPC a a" . #'omnigent-sessions-create-from-file)
   ("SPC a s" . #'omnigent-attach-file-to-session)))

(provide 'gatsby-ai)
;;; gatsby-ai.el ends here
