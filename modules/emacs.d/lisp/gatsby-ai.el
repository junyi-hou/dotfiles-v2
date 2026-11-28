;;; gatsby-ai.el --- ai code helper -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(require 'gatsby--utility)
(require 'seq)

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

  (gatsby>defcommand gatsby>omnigent-prepare-current-change ()
    "Open a Magit commit editor with a draft for the current Omnigent session."
    (require 'magit)
    (pcase-let ((`(,id . ,title) (omnigent--action-target)))
      (gatsby>>omnigent-open-commit-draft
       id title
       (or (omnigent-conversation--default-directory id t)
           (user-error "No workspace directory for this session")))))

  (defun gatsby>magit-commit-from-omnigent (args)
    "Select an Omnigent session and open a commit draft with Magit ARGS."
    (interactive (list (magit-commit-arguments)))
    (require 'omnigent)
    (let* ((directory (or (magit-toplevel) (user-error "No Git worktree here")))
           (choices
            (thread-last (omnigent-sessions-visible)
              (seq-filter
               (lambda (session)
                 (let ((workspace
                        (omnigent-conversation--default-directory
                         (alist-get 'id session) t)))
                   (and workspace
                        (not (equal (alist-get 'permission_level session) 1))
                        (file-equal-p workspace directory)))))
              (mapcar
               (lambda (session)
                 (cons (format "%s [%s]"
                               (or (alist-get 'title session) "Untitled")
                               (alist-get 'id session))
                       session))))))
      (unless choices
        (user-error "No Omnigent sessions for this worktree"))
      (let ((session
             (cdr
              (assoc (completing-read "Omnigent session: " choices nil t) choices))))
        (gatsby>>omnigent-open-commit-draft
         (alist-get 'id session)
         (or (alist-get 'title session) "Untitled")
         directory
         args))))

  (with-eval-after-load 'magit-commit
    (transient-append-suffix
     'magit-commit 'magit-commit-create
     '("g" "Draft with Omnigent" gatsby>magit-commit-from-omnigent)))

  :evil-bind
  ((:maps omnigent-session-mode-map :states motion)
   ("C" . #'omnigent-session-create-project)
   ("c" . #'omnigent-sessions-create)
   ("a" . #'omnigent-session-archive-at-point)
   ("d" . #'omnigent-session-delete-at-point)
   ("M-RET" . #'omnigent-workspace-diff)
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
