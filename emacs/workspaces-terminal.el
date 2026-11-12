;;; workspaces-terminal.el --- Where workspace terminals run  -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Shells, agents and servers describe the terminal they want with a
;; `hym/terminal-spec' and hand it to a backend, which opens it and returns
;; a terminal handle to ask about later.  Nothing outside a backend knows
;; how its terminals run.
;;
;; A backend is a symbol with methods on the `hym/terminal-*' generics,
;; listed in `hym/workspace-terminal-backends'.  Ghostel, defined here, is
;; the built-in one; workspaces-rex.el adds Rex.  Wherever nothing asks,
;; terminals open in `hym/workspace-terminal-backend'.

;;; Code:
(require 'cl-lib)
(require 'seq)

;; Declared special so our `let' binds them dynamically even before ghostel
;; loads; without this the lexical-binding file binds them lexically and the
;; later defcustom errors with "Defining as dynamic an already lexical var".
(defvar ghostel-environment)
(defvar ghostel-buffer-name)
(defvar ghostel-compile-buffer-name)
(declare-function ghostel "ghostel")
(declare-function ghostel-compile "ghostel-compile")
(declare-function ghostel-send-string "ghostel")

(defcustom hym/workspace-terminal-backend 'ghostel
  "Where workspace terminals open when nothing asks.
One of the backends in `hym/workspace-terminal-backends'."
  :type 'symbol :group 'hym/workspace)

(defcustom hym/workspace-terminal-command-shell (or (executable-find "bash") "/bin/bash")
  "Shell that runs a terminal spec's command, whatever the backend.
Run scripts are written for a POSIX shell."
  :type 'file :group 'hym/workspace)

(defvar hym/workspace-terminal-backends '((ghostel . "in ghostel"))
  "Terminal backends as (NAME . SUFFIX).
SUFFIX follows a terminal's name wherever a choice is offered, except for
the default backend, whose entries go first and unsuffixed.")

(cl-defstruct (hym/terminal-spec (:constructor hym/terminal-spec-create)
                                 (:copier nil))
  "A terminal wanted in WORKSPACE, in a tab called NAME, started in DIR.
COMMAND is a shell command line to run instead of an interactive shell.
ENV is a list of extra \"KEY=VALUE\" strings.  INITIAL-INPUT is typed
into the shell once it starts.  ON-EXIT is called with no arguments when
the terminal's program exits or the terminal closes, possibly more than
once.  REUSE-TAB asks for an existing tab called NAME, where the backend
has tabs of its own."
  workspace name dir command env initial-input on-exit reuse-tab)

(cl-defstruct (hym/terminal (:constructor nil) (:copier nil))
  "An open terminal.  Each backend's handle type includes this one.")

(cl-defgeneric hym/terminal-open (backend spec)
  "Open the terminal SPEC describes in BACKEND, show it, and return it.")

(cl-defgeneric hym/terminal-live-p (terminal)
  "Return non-nil while TERMINAL's program is running.")

(cl-defgeneric hym/terminal-stop (terminal after-stop)
  "Stop TERMINAL, calling AFTER-STOP (when non-nil) once it has gone.")

(cl-defgeneric hym/terminal-host (_terminal)
  "Return the host TERMINAL runs on, or nil for this machine."
  nil)

(cl-defgeneric hym/terminal-animations-p (_backend)
  "Return non-nil when BACKEND keeps up with programs that animate."
  t)

(cl-defgeneric hym/terminal-teardown (_backend _ws)
  "Close whatever BACKEND keeps open for WS, now WS is being archived."
  nil)

(defun hym/workspace-terminal-open (spec &optional backend)
  "Open SPEC in BACKEND, or in `hym/workspace-terminal-backend'."
  (hym/terminal-open (or backend hym/workspace-terminal-backend) spec))

(defun hym/workspace-terminal-backend-names ()
  "Return the backend names, the default one first."
  (let ((names (mapcar #'car hym/workspace-terminal-backends)))
    (cons hym/workspace-terminal-backend
          (remq hym/workspace-terminal-backend names))))

(defun hym/workspace-terminal-label (name backend)
  "Return how to offer a terminal called NAME in BACKEND."
  (if (eq backend hym/workspace-terminal-backend)
      name
    (format "%s %s" name (alist-get backend hym/workspace-terminal-backends))))

(defun hym/workspace-terminal-backend-toggle ()
  "Make the next registered backend the default."
  (interactive)
  (let* ((names (mapcar #'car hym/workspace-terminal-backends))
         (next (or (cadr (memq hym/workspace-terminal-backend names))
                   (car names))))
    (setq hym/workspace-terminal-backend next)
    (message "Workspace terminals now open in %s" next)))

(defun hym/workspace--teardown-terminals (ws)
  "Let every backend close what it keeps open for WS."
  (dolist (backend (mapcar #'car hym/workspace-terminal-backends))
    (hym/terminal-teardown backend ws)))

(add-hook 'hym/workspace-teardown-functions #'hym/workspace--teardown-terminals)

;;;; Ghostel

(defcustom hym/workspace-terminal-shutdown-timeout 3
  "Seconds to let a ghostel terminal exit after SIGTERM before SIGKILL."
  :type 'number :group 'hym/workspace)

(cl-defstruct (hym/ghostel-terminal (:include hym/terminal)
                                    (:constructor hym/ghostel-terminal-create)
                                    (:copier nil))
  "A terminal in the ghostel buffer BUFFER."
  buffer)

(defun hym/workspace--ghostel-environment ()
  "Return the current Ghostel environment list, or nil before Ghostel loads."
  (and (boundp 'ghostel-environment) ghostel-environment))

(defun hym/workspace--terminal-buffer-name (ws name)
  "Return the ghostel buffer name for a terminal called NAME in WS.
Ghostel keys its numbered buffer slots on `ghostel-buffer-name', so
let-binding this per workspace and name yields \"*WS: NAME*<2>\" for
the second such terminal rather than a global \"*ghostel*<N>\"."
  (format "*%s: %s*" (hym/workspace-name ws) name))

(defun hym/workspace--ghostel-start (spec)
  "Start SPEC's ghostel terminal in the selected tab; return its buffer."
  (let* ((ws (hym/terminal-spec-workspace spec))
         (name (hym/workspace--terminal-buffer-name ws (hym/terminal-spec-name spec)))
         (command (hym/terminal-spec-command spec))
         (default-directory (hym/terminal-spec-dir spec))
         (ghostel-environment (append (hym/terminal-spec-env spec)
                                      (hym/workspace--ghostel-environment))))
    (if command
        (let ((ghostel-compile-buffer-name name)
              (shell-file-name hym/workspace-terminal-command-shell)
              (shell-command-switch "-c"))
          (ghostel-compile command t)
          ;; ghostel-compile splits; make its output fill the tab's main
          ;; window instead of sitting beside the cloned old buffer. The
          ;; sidebar survives via its no-delete-other-windows parameter.
          (switch-to-buffer name)
          (delete-other-windows))
      ;; `ghostel' with no arg reuses one global terminal; t forces a fresh
      ;; one so each tab is its own shell and the injected env takes effect.
      (let ((ghostel-buffer-name name))
        (ghostel t)))
    (current-buffer)))

(cl-defmethod hym/terminal-open ((_backend (eql ghostel)) spec)
  (let (terminal)
    (hym/workspace-spawn-tab
     (hym/terminal-spec-workspace spec) (hym/terminal-spec-name spec)
     (lambda ()
       (let* ((buffer (hym/workspace--ghostel-start spec))
              (process (get-buffer-process buffer))
              (on-exit (hym/terminal-spec-on-exit spec)))
         (setq terminal (hym/ghostel-terminal-create :buffer buffer))
         (when on-exit
           (with-current-buffer buffer
             (add-hook 'kill-buffer-hook on-exit nil t))
           (when process
             (add-function :after (process-sentinel process)
                           (lambda (&rest _) (funcall on-exit)))))
         (when-let* ((input (hym/terminal-spec-initial-input spec)))
           (with-current-buffer buffer
             (ghostel-send-string input)))))
     (hym/terminal-spec-reuse-tab spec))
    terminal))

;; Every redraw goes through Emacs redisplay, so spinners and shimmering
;; status lines make the whole of Emacs sluggish.
(cl-defmethod hym/terminal-animations-p ((_backend (eql ghostel)))
  nil)

(cl-defmethod hym/terminal-live-p ((terminal hym/ghostel-terminal))
  (let ((buffer (hym/ghostel-terminal-buffer terminal)))
    (and (buffer-live-p buffer)
         (process-live-p (get-buffer-process buffer)))))

(defun hym/workspace--finish-killing-terminal (process buffer &optional after-kill)
  "Force-kill PROCESS if necessary, clean up BUFFER, then call AFTER-KILL."
  (when (process-live-p process)
    (ignore-errors (kill-process process)))
  (when (buffer-live-p buffer)
    (kill-buffer buffer))
  (when after-kill
    (funcall after-kill)))

(cl-defmethod hym/terminal-stop ((terminal hym/ghostel-terminal) after-stop)
  "Send SIGTERM, then SIGKILL after `hym/workspace-terminal-shutdown-timeout'.
The retired buffer is cleaned up after that timeout."
  (let* ((buffer (hym/ghostel-terminal-buffer terminal))
         (process (and (buffer-live-p buffer) (get-buffer-process buffer))))
    (if (process-live-p process)
        (progn
          (set-process-query-on-exit-flag process nil)
          ;; Ghostel's normal process filter renders every shutdown message,
          ;; and its compile sentinel synchronously redraws and parses the
          ;; whole buffer on exit.  Detach both before signalling so a noisy
          ;; or large server shutdown cannot monopolize Emacs.
          (set-process-filter process #'ignore)
          (set-process-sentinel process #'ignore)
          (set-process-buffer process nil)
          (ignore-errors (signal-process process 'SIGTERM))
          (when (buffer-live-p buffer)
            (kill-buffer buffer))
          (run-at-time hym/workspace-terminal-shutdown-timeout nil
                       #'hym/workspace--finish-killing-terminal
                       process buffer after-stop))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (when after-stop
        (funcall after-stop)))))

(provide 'hym/workspaces-terminal)
