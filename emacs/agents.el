;; -*- lexical-binding: t -*-

(defun hym/agent-shell--latest-permission-keymap ()
  "Find the keymap from the latest permission button in the buffer."
  (save-excursion
    (goto-char (point-max))
    (when-let* ((found (text-property-search-backward
                        'agent-shell-permission-button t t))
                (pos (prop-match-beginning found)))
      (get-text-property pos 'keymap))))

(defun hym/agent-shell--invoke-permission-key (key fallback-msg)
  "Invoke KEY from the latest permission keymap, or show FALLBACK-MSG."
  (if-let* ((keymap (hym/agent-shell--latest-permission-keymap))
            (action (lookup-key keymap (kbd key))))
      (funcall action)
    (message "%s" fallback-msg)))

(defun hym/agent-shell-allow ()
  "Allow the latest permission request."
  (interactive)
  (hym/agent-shell--invoke-permission-key "y" "No pending permission request"))

(defun hym/agent-shell-allow-always ()
  "Always allow the latest permission request."
  (interactive)
  (hym/agent-shell--invoke-permission-key "!" "No pending permission request"))

(defun hym/agent-shell-reject ()
  "Reject the latest permission request."
  (interactive)
  (agent-shell-interrupt t))

(defun hym/agent-shell-view-diff ()
  "View diff for the latest permission request."
  (interactive)
  (hym/agent-shell--invoke-permission-key "v" "No pending permission diff"))

(defun hym/agent-shell-display (buffer alist)
  "Reuse a right-hand chat window and remember where to return."
  (let* ((source (selected-window))
         (window (display-buffer-in-side-window buffer alist)))
    (when (and window (not (eq source window)))
      (set-window-parameter window 'hym/agent-source source))
    window))

(defun hym/agent-shell-hide ()
  "Return to the source without burying the most recent chat."
  (interactive)
  (let ((source (window-parameter nil 'hym/agent-source)))
    (if (window-parameter nil 'window-side)
        (delete-window)
      (quit-window))
    (when (window-live-p source)
      (select-window source))))

(defun hym/agent-shell-discard ()
  "Close this chat and stop its agent."
  (interactive)
  (let ((chat (current-buffer)))
    (hym/agent-shell-hide)
    (kill-buffer chat)))

(defun hym/agent-shell-context ()
  "Quote the selection or show the line at point with two lines either side."
  (let* ((region (use-region-p))
         (start (if region (region-beginning) (line-beginning-position -1)))
         (end (if region (region-end) (line-end-position 3)))
         (focus (if region start (point))))
    (prog1 (format "%s:%d%s\n```\n%s\n```"
                   (or buffer-file-name (buffer-name)) (line-number-at-pos focus t)
                   (if region (format "-%d" (line-number-at-pos (max start (1- end)) t))
                     " (focus line)")
                   (buffer-substring-no-properties start end))
      ;; The command finishes in the chat, so Evil's post-command hook
      ;; won't contract the selection in the source buffer.
      (when (evil-visual-state-p) (evil-exit-visual-state)))))

(defun hym/agent-shell-new (&optional name context)
  "Open a fresh Codex session with optional NAME and CONTEXT."
  (interactive)
  (let ((chat (agent-shell--start :config (agent-shell-openai-make-codex-config)
                                  :new-session t :buffer-name name
                                  :fixed-buffer-name (and name t))))
    (when context
      (agent-shell-insert :shell-buffer chat :text context))
    (evil-insert-state)))

(defun hym/agent-shell-ask ()
  "Ask a new question about the current line or selection."
  (interactive)
  (let ((file (file-name-nondirectory (or buffer-file-name (buffer-name))))
        (line (line-number-at-pos (if (use-region-p) (region-beginning) (point)) t)))
    (hym/agent-shell-new (format "*ask: %s:%d*" file line) (hym/agent-shell-context))))

(defun hym/agent-shell-add-context ()
  "Add code to the most recent chat in this project."
  (interactive)
  (let ((chat (or (car (agent-shell-project-buffers)) (user-error "No chat in this project"))))
    (agent-shell-insert :shell-buffer chat :text (hym/agent-shell-context))
    (evil-insert-state)))

(defun hym/agent-shell-toggle ()
  "Hide the current chat or return to this project's most recent one."
  (interactive)
  (if (derived-mode-p 'agent-shell-mode)
      (hym/agent-shell-hide)
    (if-let* ((chat (car (agent-shell-project-buffers))))
        (pop-to-buffer chat agent-shell-display-action)
      (hym/agent-shell-new))))

(defun hym/agent-shell-switch ()
  "Select a live chat from the current project."
  (interactive)
  (let ((chats (or (agent-shell-project-buffers) (user-error "No chat in this project"))))
    (pop-to-buffer (completing-read "Chat: " (mapcar #'buffer-name chats) nil t)
                   agent-shell-display-action)))

(defun hym/agent-shell-no-save-prompt ()
  "Discard disposable chats without offering to save a transcript."
  (setq-local shell-maker-prompt-before-killing-buffer nil))

(use-package agent-shell
  :demand t
  :hook (agent-shell-mode . hym/agent-shell-no-save-prompt)
  :config

  (setq
   agent-shell-session-strategy 'new
   agent-shell-system-prompt
   "You are a read-only coding assistant embedded in Emacs.
Your purpose is to help me understand code.

- Answer questions directly and concisely.
- Prefer explanations over implementations.
- Read surrounding code when necessary for accuracy.
- Never modify files or make changes.
- Avoid unnecessary introductions, summaries and follow-up suggestions.
- Assume I am an experienced programmer."
   agent-shell-show-welcome-message nil
   agent-shell-transcript-file-path-function nil
   agent-shell-display-action '(hym/agent-shell-display (side . right) (window-width . 0.42))
   agent-shell-openai-codex-environment (agent-shell-make-environment-variables "INITIAL_AGENT_MODE" "read-only")
   agent-shell-preferred-agent-config '(preselect . codex)
   agent-shell-openai-authentication (agent-shell-openai-make-authentication :login t)
   agent-shell-anthropic-claude-environment (agent-shell-make-environment-variables "CLAUDE_CODE_EXECUTABLE" (executable-find "claude")))

  ;; No upstream opt-out for sessions.eld. Both autosave and Emacs exit
  ;; use this writer; explicit `agent-shell-save-sessions' is separate.
  (advice-add 'agent-shell--save-sessions :override #'ignore)

  (general-define-key
   :states 'normal
   :keymaps 'agent-shell-mode-map
   "q" #'hym/agent-shell-hide
   "RET" #'comint-send-input
   "C-<return>" #'comint-send-input)

  (hym/local-leader-def
   :keymaps 'agent-shell-mode-map
   "k" #'hym/agent-shell-discard
   "a" #'hym/agent-shell-allow
   "A" #'hym/agent-shell-allow-always
   "r" #'hym/agent-shell-reject
   "v" #'hym/agent-shell-view-diff
   "j" #'agent-shell-jump-to-latest-permission-button-row
   "R" 'agent-shell-restart)

  (general-define-key
   :states 'insert
   :keymaps 'agent-shell-mode-map
   "RET" #'newline
   "C-<return>" #'comint-send-input)

  ;; diff mode
  (general-define-key
   :states 'normal
   :keymaps 'agent-shell-diff-mode-map
   "o" 'agent-shell-diff-open-file
   "y" 'agent-shell-diff-accept-all
   "r" 'agent-shell-diff-reject-all
   "n" 'diff-hunk-next
   "p" 'diff-hunk-prev
   "q" 'kill-this-buffer))

(hym/leader-def
 "a" '(:ignore t :which-key "agent")
 "a t" #'hym/agent-shell-toggle
 "a n" #'hym/agent-shell-new
 "a s" #'hym/agent-shell-switch
 "a c" #'agent-shell-prompt-compose)

(general-define-key
 :states '(normal visual)
 :keymaps 'override
 :prefix "SPC"
 "a a" #'hym/agent-shell-ask
 "a d" #'hym/agent-shell-add-context
 "a r" #'agent-shell-send-region
 "a f" #'agent-shell-send-file
 "a F" #'agent-shell-send-other-file
 "a S" #'agent-shell-send-screenshot)
