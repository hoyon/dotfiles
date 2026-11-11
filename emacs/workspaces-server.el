;;; workspaces-server.el --- Per-workspace dev servers  -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Runs a repo's conductor `run' script as a workspace server and tracks it
;; for the sidebar badge, restarts and teardown.
;;
;; A server is a `hym/workspace-server' record holding the terminal it
;; runs in, opened in `hym/workspace-terminal-backend' (see
;; workspaces-terminal.el).  Everything here goes through the
;; `hym/workspace-server-*' generics, which a record type that :includes
;; this one can override.
;;
;; Worktrees of one repo share its dev ports, so a host runs at most one
;; server per repo: starting one stops the same repo's server in any other
;; workspace on that host.

;;; Code:
(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defcustom hym/workspace-server-environments-file
  (expand-file-name "server-environments.eld" hym/workspace-home)
  "File mapping repo names to environment variables for their servers.
The file contains an alist whose keys are repo names and whose values are
lists of \"KEY=VALUE\" strings.  It is read on every server start, so edits
take effect without restarting Emacs."
  :type 'file :group 'hym/workspace)

(defcustom hym/workspace-restart-server-delay 0.05
  "Seconds to wait between starting servers during a bulk restart."
  :type 'number :group 'hym/workspace)

;;;; Server records

(cl-defstruct (hym/workspace-server (:constructor hym/workspace-server-create)
                                    (:copier nil))
  "A workspace server.  WORKSPACE is the workspace key, REPO the repo name,
TERMINAL the `hym/terminal' it runs in once started."
  workspace repo terminal)

(cl-defgeneric hym/workspace-server-host (server)
  "Return the host SERVER runs on, or nil for this machine."
  (hym/terminal-host (hym/workspace-server-terminal server)))

(cl-defgeneric hym/workspace-server-live-p (server)
  "Return non-nil while SERVER is running."
  (when-let* ((terminal (hym/workspace-server-terminal server)))
    (hym/terminal-live-p terminal)))

(cl-defgeneric hym/workspace-server-stop (server after-stop)
  "Stop SERVER, calling AFTER-STOP (when non-nil) once it has gone."
  (if-let* ((terminal (hym/workspace-server-terminal server)))
      (hym/terminal-stop terminal after-stop)
    (when after-stop (funcall after-stop))))

(defun hym/workspace--make-server (ws repo)
  "Return an unstarted server record for REPO in WS."
  (hym/workspace-server-create :workspace (hym/workspace--key ws) :repo repo))

;;;; Tracking

(defvar hym/workspace--servers (make-hash-table :test 'equal)
  "Map (WORKSPACE-KEY REPO) to its `hym/workspace-server'.")

(defun hym/workspace--server-id (server)
  "Return SERVER's key in `hym/workspace--servers'."
  (list (hym/workspace-server-workspace server)
        (hym/workspace-server-repo server)))

(defun hym/workspace--server-label (server)
  "Return SERVER as \"WORKSPACE-KEY/REPO\"."
  (format "%s/%s"
          (hym/workspace-server-workspace server)
          (hym/workspace-server-repo server)))

(defun hym/workspace--server (workspace-key repo)
  "Return the tracked server for REPO in WORKSPACE-KEY, live or not."
  (gethash (list workspace-key repo) hym/workspace--servers))

(defun hym/workspace--server-live-p (workspace-key repo)
  "Return non-nil when REPO has a live server in WORKSPACE-KEY."
  (when-let* ((server (hym/workspace--server workspace-key repo)))
    (hym/workspace-server-live-p server)))

(defun hym/workspace--sweep-servers (predicate)
  "Return live servers matching PREDICATE, sorted by workspace then repo.
Dead servers are dropped from the table on the way past, whether or not
they match."
  (let (live dead)
    (maphash
     (lambda (id server)
       (cond ((not (hym/workspace-server-live-p server)) (push id dead))
             ((funcall predicate server) (push server live))))
     hym/workspace--servers)
    (dolist (id dead)
      (remhash id hym/workspace--servers))
    (sort live (lambda (a b)
                 (string< (hym/workspace--server-label a)
                          (hym/workspace--server-label b))))))

(defun hym/workspace--live-servers (workspace-key)
  "Return WORKSPACE-KEY's live servers, sorted by repo."
  (hym/workspace--sweep-servers
   (lambda (server)
     (equal workspace-key (hym/workspace-server-workspace server)))))

(defun hym/workspace--conflicting-servers (server)
  "Return live servers competing with SERVER for its repo's dev ports.
That is the same repo on the same host, in another workspace."
  (hym/workspace--sweep-servers
   (lambda (other)
     (and (equal (hym/workspace-server-repo other)
                 (hym/workspace-server-repo server))
          (equal (hym/workspace-server-host other)
                 (hym/workspace-server-host server))
          (not (equal (hym/workspace-server-workspace other)
                      (hym/workspace-server-workspace server)))))))

(defun hym/workspace--server-badge (ws)
  "Status function: one badge line for each live server in WS."
  (mapcar (lambda (server)
            (propertize (format "● %s running" (hym/workspace-server-repo server))
                        'face 'success))
          (hym/workspace--live-servers (hym/workspace--key ws))))

(with-eval-after-load 'hym/workspaces-sidebar
  (add-to-list 'hym/workspace-sidebar-status-functions #'hym/workspace--server-badge))

;;;; Starting and stopping

(defun hym/workspace--server-environment (repo)
  "Return the configured server environment for REPO.
Read `hym/workspace-server-environments-file' on every call.  A missing file
or an unconfigured repo yields nil; malformed entries signal an error rather
than starting a server with an unexpected environment."
  (let ((entries
         (hym/workspace--read-eld hym/workspace-server-environments-file
                                  "server environments file")))
    (unless
        (and (listp entries)
             (seq-every-p
              (lambda (entry)
                (and (consp entry)
                     (stringp (car entry))
                     (listp (cdr entry))
                     (seq-every-p #'stringp (cdr entry))))
              entries))
      (error "Invalid server environments in %s"
             hym/workspace-server-environments-file))
    (alist-get repo entries nil nil #'equal)))

(defun hym/workspace--repo-run-script (repo)
  "Return REPO's conductor `run' script, or nil."
  (alist-get 'run (hym/workspace--repo-conductor
                   (hym/workspace--code-dir repo))))

(defun hym/workspace--repos-with-run (ws)
  "Return WS's repos whose conductor.json defines a `run' script."
  (seq-filter #'hym/workspace--repo-run-script (hym/workspace-repos ws)))

(defun hym/workspace--stop-server (server &optional defer-refresh after-stop)
  "Stop SERVER and stop tracking it; call AFTER-STOP once it has gone.
When DEFER-REFRESH is non-nil, leave the redraw to the caller."
  ;; Untrack first: AFTER-STOP may synchronously start a replacement under
  ;; the same id.
  (remhash (hym/workspace--server-id server) hym/workspace--servers)
  (hym/workspace-server-stop server after-stop)
  (unless defer-refresh
    (hym/workspace-refresh-ui)))

(defun hym/workspace--stop-servers-then (servers then)
  "Stop every server in SERVERS, then call THEN once."
  (if (null servers)
      (funcall then)
    (let ((remaining (length servers)))
      (dolist (server servers)
        (hym/workspace--stop-server
         server t
         (lambda ()
           (setq remaining (1- remaining))
           (when (zerop remaining)
             (funcall then))))))))

(defun hym/workspace--spawn-server (ws server)
  "Launch SERVER in a terminal for its repo, reusing any tab it had."
  (let ((repo (hym/workspace-server-repo server)))
    (setf (hym/workspace-server-terminal server)
          (hym/workspace-terminal-open
           (hym/terminal-spec-create
            :workspace ws
            :name (format "server:%s" repo)
            :dir (expand-file-name repo (hym/workspace-root ws))
            :command (hym/workspace--repo-run-script repo)
            :env (hym/workspace--server-environment repo)
            :on-exit #'hym/workspace-refresh-ui
            :reuse-tab t)))
    (puthash (hym/workspace--server-id server) server hym/workspace--servers)
    (hym/workspace-refresh-ui)))

(defun hym/workspace--start-server (ws repo)
  "Start REPO's server in WS, first stopping any server it conflicts with."
  (let* ((server (hym/workspace--make-server ws repo))
         (conflicts (hym/workspace--conflicting-servers server)))
    (dolist (other conflicts)
      (message "Stopping the %s server in %s"
               repo (hym/workspace-server-workspace other)))
    (hym/workspace--stop-servers-then
     conflicts (lambda () (hym/workspace--spawn-server ws server)))))

(defun hym/workspace-kill-workspace-servers (ws &optional defer-refresh)
  "Kill every live server in WS and return their repos.
When DEFER-REFRESH is non-nil, leave sidebar refresh to the caller."
  (let ((servers (hym/workspace--live-servers (hym/workspace--key ws))))
    (dolist (server servers)
      (hym/workspace--stop-server server t))
    (unless defer-refresh
      (hym/workspace-refresh-ui))
    (mapcar #'hym/workspace-server-repo servers)))

(defun hym/workspace--teardown-servers (ws)
  "Stop WS's servers, leaving the redraw to whoever is tearing WS down."
  (hym/workspace-kill-workspace-servers ws t))

(add-hook 'hym/workspace-teardown-functions #'hym/workspace--teardown-servers)

(defun hym/workspace--running-server-choices ()
  "Return (LABEL . SERVER) choices for every live server."
  (mapcar (lambda (server) (cons (hym/workspace--server-label server) server))
          (hym/workspace--sweep-servers #'always)))

;;;; Commands

(defun hym/workspace-kill-server ()
  "Prompt for and kill any running workspace server."
  (interactive)
  (let ((choices (hym/workspace--running-server-choices)))
    (unless choices
      (user-error "No workspace servers are running"))
    (let ((selected (completing-read "Kill server: " choices nil t)))
      (hym/workspace--stop-server (cdr (assoc selected choices)))
      (message "Killed %s" selected))))

(defun hym/workspace-run-server ()
  "Run a repo's conductor `run' script in a server tab, with live output."
  (interactive)
  (when-let* ((ws (hym/workspace-current)))
    (let* ((key (hym/workspace--key ws))
           (repos (hym/workspace--repos-with-run ws))
           (repo (cond ((null repos) (user-error "No repo has a run script"))
                       ((null (cdr repos)) (car repos))
                       (t (completing-read "Server repo: " repos nil t)))))
      (if (hym/workspace--server-live-p key repo)
          (if (yes-or-no-p
               (format "The %s server is already running; kill and restart it? "
                       repo))
              (hym/workspace--stop-server
               (hym/workspace--server key repo) nil
               (lambda () (hym/workspace--start-server ws repo)))
            (user-error "The %s server is still running" repo))
        (hym/workspace--start-server ws repo)))))

(defun hym/workspace-run-all-servers ()
  "Run every configured server in the current workspace.
Servers that are already live are left running."
  (interactive)
  (when-let* ((ws (hym/workspace-current)))
    (let* ((key (hym/workspace--key ws))
           (repos (hym/workspace--repos-with-run ws))
           started)
      (unless repos
        (user-error "No repo has a run script"))
      (dolist (repo repos)
        (unless (hym/workspace--server-live-p key repo)
          (hym/workspace--start-server ws repo)
          (push repo started)))
      (if started
          (message "Started %d server%s" (length started)
                   (if (= (length started) 1) "" "s"))
        (message "All workspace servers are already running")))))

(defun hym/workspace-restart-running-servers ()
  "Restart every live server in the current workspace.
Servers that are not currently running are left stopped."
  (interactive)
  (when-let* ((ws (hym/workspace-current)))
    (let ((servers (hym/workspace--live-servers (hym/workspace--key ws))))
      (unless servers
        (user-error "No servers are running in this workspace"))
      (cl-loop for server in servers
               for delay from 0 by hym/workspace-restart-server-delay
               do (let ((repo (hym/workspace-server-repo server))
                        (delay delay))
                    (hym/workspace--stop-server
                     server t
                     (lambda ()
                       (run-at-time delay nil
                                    #'hym/workspace--start-server ws repo)))))
      (hym/workspace-refresh-ui)
      (message "Restarting %d server%s" (length servers)
               (if (= (length servers) 1) "" "s")))))

(provide 'hym/workspaces-server)
