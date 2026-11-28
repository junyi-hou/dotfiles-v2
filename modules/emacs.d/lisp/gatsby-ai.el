;;; gatsby-ai.el --- ai code helper -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(require 'gatsby--utility)

(use-package omnigent
  :ensure (:host github :repo "junyi-hou/emacs-omnigent")
  :custom
  (omnigent-side-window-width 0.2)
  (omnigent-transport-session-limit 10)
  (omnigent-completion-frontend 'corfu)
  ;; (omnigent-workspace-diff-function #'ssdf-from-diff-buffer)
  (omnigent-session-default-agent "codex-native-ui")
  (omnigent-session-agent-overrides '(("polly" (harness_override . "codex"))))
  (omnigent-session-default-model "gpt-6.2-sol")
  (omnigent-session-default-reasoning-effort "low")
  (omnigent-side-chat-display-action
   '(display-buffer-in-side-window (side . right) (window-width . 0.2)))
  :hook
  (omnigent-session-mode
   . (lambda () (gatsby>>put-mode-to-evil-state 'omnigent-session-mode 'motion)))
  :config
  (defun gatsby>>omnigent-ask-for-commit-message (id question callback)
    "Ask a private side chat for a commit message and wait for it to go idle."
    (omnigent-sessions-side-chat
     id
     (lambda (status body)
       (if (omnigent-transport-success-p status)
           (let ((start-stream
                  (symbol-function 'omnigent-transport-start-session-stream)))
             ;; A response can finish while the agent is still working.
             (cl-letf (((symbol-function 'omnigent-transport-start-session-stream)
                        (lambda (session-id on-event &rest args)
                          (apply start-stream
                                 session-id
                                 (lambda (name data)
                                   (unless (equal name "response.completed")
                                     (funcall on-event name data)))
                                 args))))
               (omnigent--side-chat-ask (alist-get 'id body) question callback nil)))
         (funcall callback status body)))))

  (gatsby>defcommand gatsby>omnigent-prepare-current-change ()
    "Open a Magit commit editor with a draft for the current Omnigent session."
    (require 'magit)
    (pcase-let* ((`(,id . ,title) (omnigent--action-target))
                 (directory
                  (or (omnigent-conversation--default-directory id t)
                      (user-error "No workspace directory for this session"))))
      (message "Generating commit message...")
      (gatsby>>omnigent-ask-for-commit-message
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
           (omnigent--action-result
            "Generate commit message for" title status response))))))
  :evil-bind
  ((:maps omnigent-session-mode-map :states motion)
   ("C" . #'omnigent-session-create-project)
   ("c" . #'omnigent-sessions-create)
   ("a" . #'omnigent-session-archive-at-point)
   ("k" . #'omnigent-session-delete-at-point)
   ("d" . #'omnigent-workspace-diff)
   ("RET" . #'omnigent-session-open-at-point)
   ("r" . #'omnigent-session-refresh)
   ("SPC r" . #'omnigent-session-refresh)
   ("f" . #'omnigent-session-find-project)
   ("m" . #'omnigent-session-move-session)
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
   ("SPC a" . #'omnigent-conversation-archive)
   ("SPC g c" . #'gatsby>omnigent-prepare-current-change)
   ("SPC g g" . #'magit-status)
   ("SPC u" . #'omnigent-generate-session-title)

   ("zc" . #'omnigent-conversation-close-block)
   ("zo" . #'omnigent-conversation-open-block)

   (:maps (visual normal motion))
   ("SPC a C" . #'omnigent-start-server)
   ("SPC a c" . #'omnigent-connect)
   ("SPC a a" . #'omnigent-sessions-create-from-file)
   ("SPC a s" . #'omnigent-attach-file-to-session)))

(provide 'gatsby-ai)
;;; gatsby-ai.el ends here
