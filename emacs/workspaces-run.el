;; -*- lexical-binding: t -*-
(require 'cl-lib)
(require 'seq)
(require 'subr-x)

;; Declared special so our `let' binds it dynamically even before agent-shell
;; loads; without this the lexical-binding file binds it lexically and the
;; later defcustom errors with "Defining as dynamic an already lexical var".
(defvar agent-shell-buffer-name)
(declare-function agent-shell-new-shell "agent-shell")
(declare-function hym/git-branch-merge-base "git-delta")

(defcustom hym/workspace-agents '(("claude" . "claude")
                                  ("codex" . "codex")
                                  ("goose" . "goose"))
  "Alist of (NAME . SHELL-COMMAND) for agents launchable in a workspace."
  :type '(alist :key-type string :value-type string) :group 'hym/workspace)

(defcustom hym/workspace-agent-still-args
  '(("claude" . "--settings '{\"prefersReducedMotion\":true}'")
    ("codex" . "-c tui.animations=false"))
  "Alist of (NAME . ARGS) turning off an agent's animations.
They're added to its command in backends that can't keep up with them;
see `hym/terminal-animations-p'."
  :type '(alist :key-type string :value-type string) :group 'hym/workspace)

(defvar hym/workspace--agent-state (make-hash-table :test 'equal)
  "Map (SLUG SESSION) to agent state plists.
Each value has keys :slug, :agent, :session, :state, and :updated-at.")

(defcustom hym/workspace-agent-working-timeout 300
  "Seconds after which an unrefreshed `working' agent state is considered stale.
Waiting and permission states do not expire automatically because they are
actionable and should stay visible until the agent reports a new state or the
agent buffer is killed."
  :type 'number :group 'hym/workspace)

(defcustom hym/workspace-agent-stale-check-interval 30
  "Seconds between automatic stale-agent checks."
  :type 'number :group 'hym/workspace)

(defvar hym/workspace--agent-stale-timer nil
  "Timer used to clear stale `working' agent states.")

(defvar-local hym/workspace--terminal-workspace nil
  "Name of the workspace whose tab spawned this terminal buffer.")

(defun hym/workspace--tag-terminal ()
  "Record the current workspace's name on this terminal buffer."
  (when-let* ((ws (hym/workspace-current)))
    (setq hym/workspace--terminal-workspace (hym/workspace-name ws))))

(add-hook 'ghostel-mode-hook #'hym/workspace--tag-terminal)

(defun hym/workspace--notification-text (title body)
  "Format an OSC notification as \"[WORKSPACE] TITLE: BODY\".
Drop the workspace when the buffer was not spawned in one, and the title
when the agent sent none (iTerm2-style OSC 9); with neither, fall back to
the buffer name so the message still says where it came from."
  (let* ((ws hym/workspace--terminal-workspace)
         (summary (cond ((and title (not (string-empty-p title))) title)
                        ((null ws) (buffer-name)))))
    (concat (and ws (format "[%s] " ws))
            (and summary (format "%s: " summary))
            body)))

(defun hym/workspace-notify (title body)
  "Echo an agent's OSC notification, prefixed with the workspace it came from.
Ghostel calls this with the originating terminal current, so the prefix is
right even when another workspace's tab is selected."
  (message "%s" (hym/workspace--notification-text title body)))

(setq ghostel-notification-function #'hym/workspace-notify)

(defun hym/workspace--agent-state-key (slug session)
  "Return the hash key for SLUG and SESSION."
  (list slug session))

(defun hym/workspace--agent-clear-state (slug &optional session)
  "Clear tracked agent state for SLUG.
When SESSION is non-nil, clear only that session."
  (if session
      (remhash (hym/workspace--agent-state-key slug session)
               hym/workspace--agent-state)
    (let (keys)
      (maphash
       (lambda (key _entry)
         (when (equal slug (car-safe key))
           (push key keys)))
       hym/workspace--agent-state)
      (dolist (key keys)
        (remhash key hym/workspace--agent-state)))))

(defun hym/workspace--agent-state-stale-p (entry)
  "Return non-nil when ENTRY should be discarded as stale."
  (and (eq (plist-get entry :state) 'working)
       (let ((updated-at (plist-get entry :updated-at)))
         (and updated-at
              (> (- (float-time) updated-at)
                 hym/workspace-agent-working-timeout)))))

(defun hym/workspace--agent-sweep-stale-working ()
  "Clear stale `working' agent states.
Return non-nil when anything changed."
  (let (keys)
    (maphash
     (lambda (key entry)
       (when (hym/workspace--agent-state-stale-p entry)
         (push key keys)))
     hym/workspace--agent-state)
    (dolist (key keys)
      (remhash key hym/workspace--agent-state))
    keys))

(defun hym/workspace--agent-ensure-stale-timer ()
  "Start the stale-agent timer if it is not already running."
  (unless (timerp hym/workspace--agent-stale-timer)
    (setq hym/workspace--agent-stale-timer
          (run-at-time
           hym/workspace-agent-stale-check-interval
           hym/workspace-agent-stale-check-interval
           (lambda ()
             (when (hym/workspace--agent-sweep-stale-working)
               (hym/workspace-refresh-ui)))))))

(defun hym/workspace--agent-event-state (event old)
  "Return EVENT's new state, using OLD for unknown events."
  (pcase event
    ((or "UserPromptSubmit" "PreToolUse" "PostToolUse" "PostToolUseFailure"
         "SessionStart")
     'working)
    ("Stop" 'waiting)
    ("PermissionRequest" 'permission)
    ("agent_needs_input" 'question)
    ("SessionEnd" nil)
    ;; The generic Notification event is deliberately unhandled: it fires for
    ;; many subtypes (idle_prompt after 60s idle, agent_completed, auth_success),
    ;; not just the actionable ones, so mapping it wholesale to `permission'
    ;; flipped the waiting badge whenever a finished agent sat idle. We instead
    ;; cherry-pick the subtypes worth a badge via per-matcher registrations (see
    ;; install-hooks): permission dialogs arrive as PermissionRequest, and a
    ;; blocked question as `agent_needs_input' above.
    (_ old)))

(defun hym/workspace-agent-signal (slug agent session event)
  "Update SLUG's AGENT/SESSION state from hook EVENT, and refresh.
Only re-renders when the state actually changes, so the stream of tool
events during an active turn doesn't churn the sidebar. Called from the
hook via `emacsclient --eval'."
  (let* ((agent (or agent "agent"))
         (session (or session "default"))
         (key (hym/workspace--agent-state-key slug session))
         (entry (gethash key hym/workspace--agent-state))
         (old (plist-get entry :state))
         (new (hym/workspace--agent-event-state event old)))
    (cond
     ;; An unchanged state still refreshes the timestamp, so a long turn is
     ;; not swept up as stale, but needs no redraw.
     ((and new (eq new old))
      (plist-put entry :updated-at (float-time))
      (puthash key entry hym/workspace--agent-state)
      (hym/workspace--agent-ensure-stale-timer))
     (new
      (puthash key
               (list :slug slug :agent agent :session session
                     :state new :updated-at (float-time))
               hym/workspace--agent-state)
      (hym/workspace--agent-ensure-stale-timer)
      (hym/workspace-refresh-ui))
     (entry
      (hym/workspace--agent-clear-state slug session)
      (hym/workspace-refresh-ui)))))

(defun hym/workspace--agent-entries (slug)
  "Return non-stale tracked agent entries for SLUG."
  (let (entries keys)
    (maphash
     (lambda (key entry)
       (when (equal slug (car-safe key))
         (if (hym/workspace--agent-state-stale-p entry)
             (push key keys)
           (push entry entries))))
     hym/workspace--agent-state)
    (dolist (key keys)
      (remhash key hym/workspace--agent-state))
    (when keys (hym/workspace-refresh-ui))
    (sort entries
          (lambda (a b)
            (string< (format "%s/%s" (plist-get a :agent) (plist-get a :session))
                     (format "%s/%s" (plist-get b :agent) (plist-get b :session)))))))

(defun hym/workspace--agent-duplicate-agent-p (agent entries)
  "Return non-nil when AGENT occurs more than once in ENTRIES."
  (> (cl-count agent entries :key (lambda (entry) (plist-get entry :agent))
               :test #'equal)
     1))

(defun hym/workspace--agent-short-session (session)
  "Return a compact display suffix for SESSION."
  (if (> (length session) 6)
      (substring session -6)
    session))

(defun hym/workspace--agent-badge-line (entry entries)
  "Return the sidebar badge line for agent ENTRY among ENTRIES."
  (let* ((agent (plist-get entry :agent))
         (label (if (hym/workspace--agent-duplicate-agent-p agent entries)
                    (format "%s#%s"
                            agent
                            (hym/workspace--agent-short-session
                             (plist-get entry :session)))
                  agent)))
    (pcase (plist-get entry :state)
      ('working (format "- %s running" label))
      ('waiting (propertize (format "~ %s waiting" label) 'face 'warning))
      ('question (propertize (format "? %s needs input" label) 'face 'warning))
      ('permission (propertize (format "! %s needs permission" label)
                               'face 'error)))))

(defun hym/workspace--agent-badge (ws)
  "Status function: badge lines for WS's tracked agent sessions."
  (let ((entries (hym/workspace--agent-entries (hym/workspace--key ws))))
    (mapcar (lambda (entry)
              (hym/workspace--agent-badge-line entry entries))
            entries)))

(with-eval-after-load 'hym/workspaces-sidebar
  (add-to-list 'hym/workspace-sidebar-status-functions #'hym/workspace--agent-badge))

(defun hym/workspace--agent-choices ()
  "Return (LABEL NAME COMMAND BACKEND) for each agent in each terminal backend.
The default backend's choices come first, labelled with the bare name."
  (mapcan (lambda (backend)
            (mapcar (lambda (agent)
                      (list (hym/workspace-terminal-label (car agent) backend)
                            (car agent) (cdr agent) backend))
                    hym/workspace-agents))
          (hym/workspace-terminal-backend-names)))

(defun hym/workspace--pick-agent ()
  "Return a chosen (NAME COMMAND BACKEND) from the agent choices.
Prompt only when there is more than one choice."
  (let ((choices (hym/workspace--agent-choices)))
    (cond ((null choices)
           (user-error "No agents configured (see `hym/workspace-agents')"))
          ((null (cdr choices)) (cdar choices))
          (t (cdr (assoc (completing-read "Agent: " (mapcar #'car choices) nil t)
                         choices))))))

(defun hym/workspace--agent-session-id (name)
  "Return a fresh session id for an agent NAME."
  (format "%s-%x-%x" name (emacs-pid) (random most-positive-fixnum)))

(defun hym/workspace--agent-env (ws name &optional session)
  "Return the identifying env vars for WS's NAME agent terminal.
Keyed on `hym/workspace--key' so project/notes workspaces (no slug) get a
real key rather than the literal \"nil\"."
  (list (format "HYM_WORKSPACE_SLUG=%s" (hym/workspace--key ws))
        (format "HYM_WORKSPACE_AGENT=%s" name)
        (format "HYM_WORKSPACE_AGENT_SESSION=%s"
                (or session (hym/workspace--agent-session-id name)))))

(defun hym/workspace-run-shell ()
  "Open a shell at the current workspace's root."
  (interactive)
  (when-let* ((ws (hym/workspace-current)))
    (hym/workspace-terminal-open
     (hym/terminal-spec-create :workspace ws :name "shell"
                               :dir (hym/workspace-root ws)))))

(defun hym/workspace--shell-quote (s)
  "Single-quote S for the login shell (fish), which the agent terminal runs.
Wrapping in single quotes with each embedded quote rendered as '\\'' is
literal in both fish and POSIX sh; `shell-quote-argument's backslash form
is unsafe against fish globbing/history expansion."
  (concat "'" (replace-regexp-in-string "'" "'\\''" s nil t) "'"))

(defun hym/workspace--agent-launch-string (command prompt)
  "Return the shell line launching COMMAND, seeded with PROMPT when non-blank.
A seeded line starts with a space so fish keeps the prompt out of its
history."
  (if (and prompt (not (string-empty-p (string-trim prompt))))
      (format " %s %s" command (hym/workspace--shell-quote prompt))
    command))

(defun hym/workspace--agent-command (name command backend)
  "Return NAME's COMMAND as run in BACKEND, stilled if BACKEND needs it."
  (let ((still (cdr (assoc name hym/workspace-agent-still-args))))
    (if (and still (not (hym/terminal-animations-p backend)))
        (concat command " " still)
      command)))

(defun hym/workspace--start-agent (ws name command &optional session prompt backend)
  "Open an agent terminal in WS at its root and start NAME's COMMAND.
Reuse SESSION when given, else mint one. Seed PROMPT as a shell-quoted
argument when non-blank. Open it in BACKEND, or the default backend."
  (let* ((key (hym/workspace--key ws))
         (session (or session (hym/workspace--agent-session-id name)))
         (backend (or backend hym/workspace-terminal-backend))
         (command (hym/workspace--agent-command name command backend)))
    (hym/workspace-terminal-open
     (hym/terminal-spec-create
      :workspace ws :name name :dir (hym/workspace-root ws)
      :env (hym/workspace--agent-env ws name session)
      :initial-input (concat (hym/workspace--agent-launch-string command prompt) "\n")
      ;; Clear agent state if the terminal dies without a clean SessionEnd,
      ;; so a stale waiting/permission badge doesn't stick.
      :on-exit (lambda ()
                 (hym/workspace--agent-clear-state key session)
                 (hym/workspace-refresh-ui)))
     backend)))

(defun hym/workspace--preset-agent-command (preset)
  "Return (NAME . COMMAND) for PRESET's agent, defaulting to the first agent."
  (let ((name (hym/workspace-preset-agent preset)))
    (or (and name (assoc name hym/workspace-agents))
        (car hym/workspace-agents)
        (user-error "No agents configured (see `hym/workspace-agents')"))))

(defun hym/workspace-new-from-preset (preset prompt)
  "Create a worktree workspace from PRESET and start its agent seeded with PROMPT."
  (interactive
   (let ((presets (hym/workspace-presets)))
     (unless presets
       (user-error "No presets defined; create %s" hym/workspace-presets-file))
     (let* ((name (completing-read
                   "Preset: " (mapcar #'hym/workspace-preset-name presets) nil t))
            (preset (seq-find
                     (lambda (p) (equal (hym/workspace-preset-name p) name))
                     presets)))
       (list preset (read-string "Prompt: ")))))
  (let* ((agent (hym/workspace--preset-agent-command preset))
         (name (hym/workspace--name-from-prompt prompt))
         (repos (hym/workspace-preset-repos preset))
         (ws (hym/workspace--register-worktree
              name (hym/workspace-preset-base-branch preset) repos)))
    (make-directory (hym/workspace-root ws) t)
    (hym/workspace-open ws)
    (hym/workspace--provision
     ws repos nil
     (lambda (ok)
       (if ok
           (hym/workspace--start-agent ws (car agent) (cdr agent) nil prompt)
         (hym/workspace--show-setup-error ws))))))

(defun hym/workspace-run-agent ()
  "Open an agent tab at the workspace root and start the chosen agent."
  (interactive)
  (when-let* ((ws (hym/workspace-current)))
    (pcase-let ((`(,name ,command ,backend) (hym/workspace--pick-agent)))
      (hym/workspace--start-agent ws name command nil nil backend))))

(defun hym/workspace--review-scope (dir base)
  "Return the review scope plist for the checkout at DIR against BASE.
Keys are :dir, :merge-base (nil without BASE or when it cannot be
resolved), :commits (count since the merge base) and :dirty."
  (let ((merge-base (and base (hym/git-branch-merge-base base dir))))
    (list :dir dir
          :merge-base merge-base
          :commits (if merge-base
                       (string-to-number
                        (or (hym/workspace--git-string
                             dir "rev-list" "--count"
                             (format "%s..HEAD" merge-base))
                            "0"))
                     0)
          :dirty (not (string-empty-p
                       (or (hym/workspace--git-string
                            dir "status" "--porcelain")
                           ""))))))

(defun hym/workspace--review-scope-changed-p (scope base)
  "Return non-nil when SCOPE has anything to review.
An unresolvable BASE counts as changed so the agent reports it."
  (or (plist-get scope :dirty)
      (> (plist-get scope :commits) 0)
      (and base (null (plist-get scope :merge-base)))))

(defun hym/workspace--review-scope-line (scope base)
  "Return the prompt line describing what to review for SCOPE."
  (let ((dir (plist-get scope :dir))
        (merge-base (plist-get scope :merge-base)))
    (cond
     (merge-base
      (format (concat "- %S: `git diff %s` (committed, staged and unstaged "
                      "changes since the merge base with base branch %S), "
                      "plus untracked files.")
              dir merge-base base))
     (base
      (format (concat "- %S: base branch %S could not be resolved. Review "
                      "staged, unstaged and untracked changes against HEAD, "
                      "and report that committed changes were not reviewed.")
              dir base))
     (t
      (format "- %S: staged, unstaged and untracked changes against HEAD."
              dir)))))

(defun hym/workspace--review-prompt (ws)
  "Return a code review prompt describing WS's repositories and review scope.
Each repository's range is resolved here rather than by the agent, which
would otherwise diff against a possibly stale local base branch."
  (let* ((root (hym/workspace-root ws))
         (base (hym/workspace-base-branch ws))
         (scopes (mapcar (lambda (repo)
                           (hym/workspace--review-scope
                            (expand-file-name repo root) base))
                         (hym/workspace-repos ws)))
         (changed (seq-filter (lambda (scope)
                                (hym/workspace--review-scope-changed-p scope base))
                              scopes))
         (unchanged (seq-difference scopes changed)))
    (unless changed
      (user-error "No changes to review in workspace %s" (hym/workspace-name ws)))
    (string-join
     (delq
      nil
      (list
       (format "Review the changes in workspace %S." (hym/workspace-name ws))
       (format "The workspace root is %S. Repositories and the exact scope to review in each:"
               root)
       (mapconcat (lambda (scope) (hym/workspace--review-scope-line scope base))
                  changed "\n")
       (when unchanged
         (concat "These repositories have no changes; do not review them:\n"
                 (mapconcat (lambda (scope) (format "- %S" (plist-get scope :dir)))
                            unchanged "\n")))
       (concat "These paths are independent Git repositories or worktrees. "
               "Run Git commands within each listed path; the workspace root "
               "may only be a container directory. Review these workspace "
               "checkouts, not their canonical repositories or other workspaces. "
               "Use exactly the ranges given above; do not recompute them "
               "against local branches.")
       (concat "Consider interactions between changes across repositories "
               "and summarise the scope reviewed.")
       (concat "Limit findings to bugs introduced or made worse by the diff "
               "defined above. You may read unchanged code to understand the "
               "impact, but do not report pre-existing bugs or unrelated issues "
               "discovered while exploring. For every finding, identify the "
               "specific change that causes the problem and explain the causal "
               "link. If you cannot establish that link, omit the finding.")
       (concat "Only analyse the code. Do not edit files, fix issues, run tests, "
               "or run build commands. Report actionable bugs introduced by "
               "these changes, ordered by severity, with repository, file, line "
               "references, and an explanation of the concrete impact. Avoid "
               "speculative or style-only findings. If no issues are found, "
               "say so explicitly and mention any review limitations.")))
     "\n\n")))

(defun hym/workspace-run-review ()
  "Choose Claude or Codex to review the current workspace's repositories.
Review branch changes against the workspace base branch when configured,
plus uncommitted changes. Use commands from `hym/workspace-agents'."
  (interactive)
  (pcase-let* ((ws (or (hym/workspace-current)
                       (user-error "No current workspace")))
               (hym/workspace-agents
                (seq-filter (lambda (agent)
                              (member (car agent) '("claude" "codex")))
                            hym/workspace-agents))
               (prompt (hym/workspace--review-prompt ws))
               (`(,name ,command ,backend) (hym/workspace--pick-agent)))
    (hym/workspace--start-agent ws name command nil prompt backend)))

(defun hym/workspace-run-agent-shell ()
  "Open an `agent-shell' tab at the workspace root."
  (interactive)
  (unless (or (fboundp 'agent-shell-new-shell)
              (require 'agent-shell nil t))
    (user-error "agent-shell is not available"))
  (when-let* ((ws (hym/workspace-current)))
    (let* ((key (hym/workspace--key ws))
           (session (hym/workspace--agent-session-id "agent-shell")))
      (hym/workspace-spawn-tab
       ws "agent-shell"
       (lambda ()
         (let ((default-directory (hym/workspace-root ws))
               (process-environment
                (append (hym/workspace--agent-env ws "agent-shell" session)
                        process-environment)))
           (agent-shell-new-shell))
         ;; Clear agent state if the shell buffer dies without a clean
         ;; SessionEnd, matching the Ghostty agent tab behaviour.
         (add-hook 'kill-buffer-hook
                   (lambda ()
                     (hym/workspace--agent-clear-state key session)
                     (hym/workspace-refresh-ui))
                   nil t))))))

(provide 'hym/workspaces-run)
