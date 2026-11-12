;;; workspaces-rex.el --- Workspaces as Rex sessions  -*- lexical-binding: t -*-

;;; Commentary:
;;
;; A workspace can also be opened in Rex: one session per workspace,
;; created around whichever tab first needs it, labelled with the
;; workspace's key, and found again by the id kept in the registry entry
;; as `:rex-session'.  `hym/workspace-rex-open' shows its `emacs' tab (a
;; terminal frame of this Emacs opened into the workspace), adding one
;; when there is none.
;;
;; Rex's own Emacs-tab key (see rex/.config/rex/init.lua) opens further
;; terminal frames through `hym/workspace-rex-show' too, passing its
;; session's id and the focused pane's directory.
;;
;; This module is also the `rex' terminal backend (see
;; workspaces-terminal.el): shells, agents and servers open as tabs in the
;; workspace's session.  While any are open, a `rex events' stream reports
;; their programs exiting and their tabs closing, which is how they answer
;; `hym/terminal-live-p' and when they call their spec's on-exit.

;;; Code:
(require 'cl-lib)
(require 'seq)

(declare-function hym/rex-call "rex")

(defcustom hym/workspace-rex-shell (or (executable-find "fish") "fish")
  "Shell run in a workspace's Rex terminals."
  :type 'file :group 'hym/workspace)

(defcustom hym/workspace-rex-reconcile-delay 1
  "Seconds to wait before checking a Rex terminal against Rex itself.
Rex sends events only once `rex events' has subscribed, so a program that
exits while the stream is starting goes unreported."
  :type 'number :group 'hym/workspace)

(defcustom hym/workspace-rex-select-delay 0.1
  "Seconds to wait before showing a new Rex tab.
Asked at once, the app hasn't heard of the tab yet and ignores the request."
  :type 'number :group 'hym/workspace)

;;;; Sessions

(defun hym/workspace-rex--session-id (ws)
  "Return the id of WS's live Rex session, or nil.
The id is kept in WS's registry entry as `:rex-session', since session
labels get renamed, by agents among others.  A stored id Rex no longer
lists, its session having been closed, counts as none."
  (when-let* ((stored (plist-get (hym/workspace-get (hym/workspace-name ws))
                                 :rex-session)))
    (and (seq-find (lambda (session) (equal (plist-get session :session_id) stored))
                   (plist-get (hym/rex-call "ls" "--json") :sessions))
         stored)))

(defun hym/workspace-rex--window (name options)
  "Return a Rex window holding one terminal block, both called NAME.
OPTIONS are the block's terminal options."
  (list :window_label name
        :layout (list :block (list :flavor "com.superlogical.terminal.shell"
                                   :label name
                                   :options options))))

(defun hym/workspace-rex--emacs-window (ws)
  "Return a Rex window running a terminal frame of this Emacs opened into WS.
The frame may start before WS's session exists, so it names WS by key."
  (hym/workspace-rex--window
   "emacs"
   ;; Run through the shell so its startup files put emacsclient on PATH.
   (list :shell hym/workspace-rex-shell
         :command (vector "emacsclient" "-t" "--eval"
                          (prin1-to-string
                           `(hym/workspace-rex-show nil ,(hym/workspace--key ws)
                                                    ,(hym/workspace-root ws))))
         :cwd (hym/workspace-root ws))))

(defun hym/workspace-rex--add-window (ws session-id window)
  "Open WINDOW in WS's Rex session SESSION-ID, or in a new one when nil.
Return (SESSION-ID WINDOW-ID BLOCK-ID).  A new session is labelled with
WS's key and its id kept in WS's registry entry."
  (if session-id
      (let ((created (hym/rex-call "api" "call" "session.new_window"
                                   (json-serialize
                                    (append (list :session_id session-id) window)))))
        (list session-id (plist-get created :window_id)
              (car (plist-get created :block_ids))))
    (let* ((created (hym/rex-call "api" "call" "session.create"
                                  (json-serialize
                                   (list :label (hym/workspace--key ws)
                                         :initial_windows (vector window)))))
           (session-id (plist-get created :session_id))
           (first (car (plist-get created :initial_windows))))
      (hym/workspace-update ws :rex-session session-id)
      (list session-id (plist-get first :window_id)
            (car (plist-get first :block_ids))))))

(defun hym/workspace-rex--workspace-for (session-id key)
  "Return the active workspace whose Rex session is SESSION-ID, else keyed KEY."
  (let ((workspaces (hym/workspace-active)))
    (or (and session-id
             (seq-find (lambda (ws) (equal (plist-get ws :rex-session) session-id))
                       workspaces))
        (and key
             (seq-find (lambda (ws) (equal (hym/workspace--key ws) key))
                       workspaces)))))

(defun hym/workspace-rex-show (session-id key directory)
  "Fill the selected frame, which a Rex emacs window has just opened.
Show the workspace whose Rex session is SESSION-ID, or else the one keyed
KEY; with neither, show DIRECTORY in dired.  A workspace replaces the
frame's starting tab, which belongs to none."
  (if-let* ((ws (hym/workspace-rex--workspace-for session-id key)))
      (let ((starting-id (hym/tab-id (nth (tab-bar--current-tab-index)
                                          (funcall tab-bar-tabs-function)))))
        (hym/workspace-open ws)
        (when-let* ((position (hym/tab-position-by-id starting-id)))
          (tab-bar-close-tab position)))
    (dired directory)))

(defun hym/workspace-rex--select (session-id &optional window-id)
  "Show SESSION-ID in the Rex app, on WINDOW-ID when given."
  (apply #'hym/rex-call "do" "session.select" (concat "session_id=" session-id)
         (and window-id (list (concat "window_id=" window-id)))))

(defun hym/workspace-rex--select-soon (session-id window-id)
  "Show the just-created WINDOW-ID of SESSION-ID in the Rex app."
  (run-at-time hym/workspace-rex-select-delay nil #'hym/workspace-rex--select
               session-id window-id))

(defun hym/workspace-rex--emacs-window-id (session-id)
  "Return the id of SESSION-ID's window labelled emacs, or nil."
  (plist-get (seq-find (lambda (window) (equal (plist-get window :label) "emacs"))
                       (plist-get (hym/rex-call "session" "inspect" session-id "--json")
                                  :windows))
             :window_id))

(defun hym/workspace-rex-open ()
  "Show the current workspace's emacs tab in Rex, opening one if it has none.
A workspace without a Rex session gets one."
  (interactive)
  (let* ((ws (or (hym/workspace-current) (user-error "No current workspace")))
         (session-id (hym/workspace-rex--session-id ws))
         (existing (and session-id (hym/workspace-rex--emacs-window-id session-id))))
    (if existing
        (hym/workspace-rex--select session-id existing)
      (pcase-let ((`(,session-id ,window-id ,_)
                   (hym/workspace-rex--add-window ws session-id
                                                  (hym/workspace-rex--emacs-window ws))))
        (hym/workspace-rex--select-soon session-id window-id)))
    (message "Showing workspace %s in Rex" (hym/workspace-name ws))))

;;;; Terminal backend

(cl-defstruct (hym/rex-terminal (:include hym/terminal)
                                (:constructor hym/rex-terminal-create)
                                (:copier nil))
  "A terminal in Rex block BLOCK, alone in window WINDOW of session SESSION."
  session window block)

(defvar hym/workspace-rex--terminals (make-hash-table :test 'equal)
  "Map the block id of each running Rex terminal to a plist.
Its keys are :session, :on-exit, and :pid, the pid of the block's
program once first seen.")

(defvar hym/workspace-rex--events nil
  "The `rex events' process reporting on Rex terminals, while any run.")

(defun hym/workspace-rex--spec-window (spec)
  "Return the Rex window that opens SPEC's terminal.
Rex can't set a pane's environment, so `env' sets it around a login shell.
A command gets that shell's environment but is run by
`hym/workspace-terminal-command-shell'.  Its tab stays open when it ends,
so a crashed server's output can still be read."
  (let ((command (hym/terminal-spec-command spec))
        (input (hym/terminal-spec-initial-input spec)))
    (hym/workspace-rex--window
     (hym/terminal-spec-name spec)
     (append
      (list :shell "none"
            :command (vconcat '("/usr/bin/env")
                              (hym/terminal-spec-env spec)
                              (list hym/workspace-rex-shell "--login")
                              ;; Job control gives the command a process
                              ;; group of its own and the terminal, which
                              ;; is how Rex tells what a tab is running.
                              (and command
                                   (list "-c" "exec $argv"
                                         hym/workspace-terminal-command-shell
                                         "-c" (concat "set -m; " command))))
            :cwd (hym/terminal-spec-dir spec))
      (and input (list :initial_input input))
      (and command (list :exit '(:on_completion :false)))))))

(cl-defmethod hym/terminal-open ((_backend (eql rex)) spec)
  (pcase-let ((`(,session-id ,window-id ,block)
               (let ((ws (hym/terminal-spec-workspace spec)))
                 (hym/workspace-rex--add-window ws (hym/workspace-rex--session-id ws)
                                                (hym/workspace-rex--spec-window spec)))))
    (puthash block (list :session session-id
                         :on-exit (or (hym/terminal-spec-on-exit spec) #'ignore)
                         :pid nil)
             hym/workspace-rex--terminals)
    (hym/workspace-rex--watch)
    (run-at-time hym/workspace-rex-reconcile-delay nil #'hym/workspace-rex--reconcile)
    (hym/workspace-rex--select-soon session-id window-id)
    (hym/rex-terminal-create :session session-id :window window-id :block block)))

(cl-defmethod hym/terminal-live-p ((terminal hym/rex-terminal))
  (and (gethash (hym/rex-terminal-block terminal) hym/workspace-rex--terminals) t))

(cl-defmethod hym/terminal-stop ((terminal hym/rex-terminal) after-stop)
  (let ((block (hym/rex-terminal-block terminal)))
    (hym/workspace-rex--forget block)
    (ignore-errors
      (hym/rex-call "block" "close" "--session" (hym/rex-terminal-session terminal)
                    block))
    (when after-stop
      (funcall after-stop))))

(cl-defmethod hym/terminal-teardown ((_backend (eql rex)) ws)
  "Close WS's Rex session.  Rex being down leaves nothing to close."
  (when (plist-get (hym/workspace-get (hym/workspace-name ws)) :rex-session)
    (when-let* ((session-id (ignore-errors (hym/workspace-rex--session-id ws))))
      (ignore-errors (hym/rex-call "kill" session-id)))
    (hym/workspace-update ws :rex-session nil)))

(defun hym/workspace-rex--forget (block)
  "Stop tracking the terminal in BLOCK; return its on-exit, if it was tracked.
Stop watching Rex once nothing is left to watch."
  (when-let* ((entry (gethash block hym/workspace-rex--terminals)))
    (remhash block hym/workspace-rex--terminals)
    (when (and (zerop (hash-table-count hym/workspace-rex--terminals))
               (process-live-p hym/workspace-rex--events))
      (delete-process hym/workspace-rex--events))
    (plist-get entry :on-exit)))

(defun hym/workspace-rex--exited-p (block entry)
  "Return non-nil unless Rex reports BLOCK still running ENTRY's program.
The program's pid is recorded on first sight: a Rex server restart brings
the block back under the same id but running a fresh shell, which only
its new pid gives away.  A block Rex can't find, Rex itself included,
counts as exited."
  (condition-case nil
      (let* ((process (hym/rex-call "block" "call" "--session" (plist-get entry :session)
                                    "--block" block "process" "{}"))
             (pid (plist-get (plist-get process :child) :pid))
             (known (plist-get entry :pid)))
        (cond ((plist-get process :last_exit) t)
              ((and known pid) (/= known pid))
              (pid (plist-put entry :pid pid) nil)))
    (error t)))

(defun hym/workspace-rex--reconcile ()
  "Finish the tracked terminals whose programs Rex no longer runs.
This catches exits the event stream missed, while starting or while down."
  (let (exited)
    (maphash (lambda (block entry)
               (when (hym/workspace-rex--exited-p block entry)
                 (push block exited)))
             hym/workspace-rex--terminals)
    (dolist (block exited)
      (when-let* ((on-exit (hym/workspace-rex--forget block)))
        (funcall on-exit)))))

(defun hym/workspace-rex--recover ()
  "Catch up on what the event stream missed, then resume watching."
  (hym/workspace-rex--reconcile)
  (unless (zerop (hash-table-count hym/workspace-rex--terminals))
    (hym/workspace-rex--watch)
    (run-at-time hym/workspace-rex-reconcile-delay nil #'hym/workspace-rex--reconcile)))

(defun hym/workspace-rex--events-sentinel (process _event)
  "Recover once PROCESS, the event stream, has ended.
It also ends when deliberately stopped, with nothing left tracked, so
recovering finds nothing to do.  Waiting first keeps a stream that dies
straight away from restarting in a tight loop."
  (unless (process-live-p process)
    (run-at-time hym/workspace-rex-reconcile-delay nil #'hym/workspace-rex--recover)))

(defun hym/workspace-rex--handle-event (line)
  "Act on one line of `rex events --all --json' output.
A terminal is done once its program exits or its tab closes, whichever
Rex reports first."
  ;; The stream is chatty and these are the only events of interest, so
  ;; skip parsing anything else.
  (when (or (string-search "\"block_closed\"" line)
            (string-search "\"child_exited\"" line))
    (when-let* ((event (ignore-errors
                         (json-parse-string line :object-type 'plist
                                            :null-object nil)))
                (inner (plist-get (plist-get event :payload) :event))
                ((or (equal (plist-get inner :type) "block_closed")
                     (and (equal (plist-get inner :type) "block_event")
                          (equal (plist-get (plist-get inner :payload) :name)
                                 "child_exited"))))
                (on-exit (hym/workspace-rex--forget
                          (plist-get (plist-get inner :payload) :block_id))))
      (funcall on-exit))))

(defun hym/workspace-rex--events-filter (process output)
  "Pass each complete line of PROCESS's OUTPUT to the event handler."
  (let ((lines (split-string (concat (process-get process 'partial) output) "\n")))
    (process-put process 'partial (car (last lines)))
    (mapc #'hym/workspace-rex--handle-event (butlast lines))))

(defun hym/workspace-rex--watch ()
  "Start watching Rex for terminals ending, unless already watching."
  (unless (process-live-p hym/workspace-rex--events)
    (setq hym/workspace-rex--events
          (make-process :name "rex-events"
                        :command (list hym/rex-program "--autostart=false"
                                       "events" "--all" "--json")
                        :connection-type 'pipe
                        :noquery t
                        :filter #'hym/workspace-rex--events-filter
                        :sentinel #'hym/workspace-rex--events-sentinel))))

(with-eval-after-load 'hym/workspaces-terminal
  (add-to-list 'hym/workspace-terminal-backends '(rex . "in Rex") t))

(provide 'hym/workspaces-rex)
