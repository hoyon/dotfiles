;; -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(load-file (expand-file-name "workspaces.el" (file-name-directory load-file-name)))
(load-file (expand-file-name "tabs.el" (file-name-directory load-file-name)))
(load-file (expand-file-name "workspaces-terminal.el" (file-name-directory load-file-name)))
(load-file (expand-file-name "workspaces-run.el" (file-name-directory load-file-name)))
(load-file (expand-file-name "rex.el" (file-name-directory load-file-name)))
(load-file (expand-file-name "workspaces-rex.el" (file-name-directory load-file-name)))

(defmacro hym/workspace-rex-test-with-workspace (ws &rest body)
  "Run BODY with WS registered and current, and every rex call recorded.
Each call's arguments are pushed onto `calls'; `sessions' is what `rex ls'
reports and `windows' what inspecting a session reports.  A created
session is session:new, whose first tab is window:first holding
block:first; an added tab is window:agent holding block:agent.  Timers
land in `scheduled' rather than running."
  (declare (indent 1) (debug t))
  `(let* ((temp (make-temp-file "hym-ws" nil ".eld"))
          (hym/workspace-registry-file temp)
          (hym/workspace--registry nil)
          (hym/workspace--loaded t)
          (hym/workspace-rex-shell "/bin/fish")
          (ws ,ws)
          (calls nil)
          (sessions nil)
          (windows nil)
          (scheduled nil))
     (unwind-protect
         (cl-letf (((symbol-function 'hym/workspace-current) (lambda () ws))
                   ((symbol-function 'run-at-time)
                    (lambda (_delay _repeat fn &rest args) (setq scheduled (cons fn args))))
                   ((symbol-function 'hym/rex-call)
                    (lambda (&rest args)
                      (push args calls)
                      (pcase args
                        (`("ls" . ,_) (list :sessions sessions))
                        (`("session" "inspect" . ,_) (list :windows windows))
                        (`("api" "call" "session.create" . ,_)
                         (list :session_id "session:new"
                               :initial_windows
                               (list (list :window_id "window:first"
                                           :block_ids (list "block:first")))))
                        (`("api" "call" "session.new_window" . ,_)
                         (list :window_id "window:agent"
                               :block_ids (list "block:agent")))))))
           (hym/workspace-put ws)
           ,@body)
       (when (file-exists-p temp) (delete-file temp)))))

(defun hym/workspace-rex-test-json (call)
  "Return the parsed JSON arguments of the rex api CALL."
  (json-parse-string (car (last call)) :object-type 'plist :array-type 'list))

(ert-deftest hym/workspace-rex-open-creates-a-session-around-an-emacs-tab ()
  (hym/workspace-rex-test-with-workspace
      '(:name "auth refactor" :slug "auth_refactor" :type worktree
        :root "/tmp/ws/auth_refactor" :repos ("api"))
    (hym/workspace-rex-open)
    (pcase-let ((`(("api" "call" "session.create" ,_)) calls))
      (should (equal (hym/workspace-rex-test-json (car calls))
                     '(:label "auth_refactor"
                       :initial_windows
                       ((:window_label "emacs"
                         :layout
                         (:block
                          (:flavor "com.superlogical.terminal.shell"
                           :label "emacs"
                           :options
                           (:shell "/bin/fish"
                            :command ("emacsclient" "-t" "--eval"
                                      "(hym/workspace-rex-show nil \"auth_refactor\" \"/tmp/ws/auth_refactor\")")
                            :cwd "/tmp/ws/auth_refactor")))))))))
    (should (equal scheduled '(hym/workspace-rex--select "session:new" "window:first")))
    (should (equal (plist-get (hym/workspace-get "auth refactor") :rex-session)
                   "session:new"))))

(ert-deftest hym/workspace-rex-open-shows-the-existing-emacs-tab-whatever-the-label ()
  (hym/workspace-rex-test-with-workspace
      '(:name "auth refactor" :slug "auth_refactor" :type worktree
        :root "/tmp/ws/auth_refactor" :repos ("api") :rex-session "session:old")
    (setq sessions '((:session_id "session:other" :label "auth_refactor")
                     (:session_id "session:old" :label "renamed-by-an-agent"))
          windows '((:window_id "window:shell" :label "shell")
                    (:window_id "window:emacs" :label "emacs")))
    (hym/workspace-rex-open)
    (should (equal (reverse calls)
                   '(("ls" "--json")
                     ("session" "inspect" "session:old" "--json")
                     ("do" "session.select" "session_id=session:old"
                      "window_id=window:emacs"))))))

(ert-deftest hym/workspace-rex-open-adds-an-emacs-tab-to-a-session-without-one ()
  (hym/workspace-rex-test-with-workspace
      '(:name "auth refactor" :slug "auth_refactor" :type worktree
        :root "/tmp/ws/auth_refactor" :repos ("api") :rex-session "session:old")
    (setq sessions '((:session_id "session:old" :label "auth_refactor"))
          windows '((:window_id "window:server" :label "server:api")))
    (hym/workspace-rex-open)
    (should (equal (mapcar (lambda (call) (seq-take call 3)) (reverse calls))
                   '(("ls" "--json")
                     ("session" "inspect" "session:old")
                     ("api" "call" "session.new_window"))))
    (let ((json (hym/workspace-rex-test-json (car calls))))
      (should (equal (plist-get json :session_id) "session:old"))
      (should (equal (plist-get json :window_label) "emacs")))
    (should (equal scheduled '(hym/workspace-rex--select "session:old" "window:agent")))))

(ert-deftest hym/workspace-rex-open-replaces-a-session-rex-no-longer-has ()
  (hym/workspace-rex-test-with-workspace
      '(:name "auth refactor" :slug "auth_refactor" :type worktree
        :root "/tmp/ws/auth_refactor" :repos ("api") :rex-session "session:gone")
    (setq sessions '((:session_id "session:other" :label "other")))
    (hym/workspace-rex-open)
    (should (equal (mapcar (lambda (call) (seq-take call 3)) (reverse calls))
                   '(("ls" "--json") ("api" "call" "session.create"))))
    (should (equal (plist-get (hym/workspace-get "auth refactor") :rex-session)
                   "session:new"))))

(ert-deftest hym/workspace-rex-emacs-window-quotes-its-arguments ()
  (let* ((ws '(:name "zippy" :slug "zippy" :root "/tmp/say \"hi\""))
         (options (plist-get (plist-get (plist-get (hym/workspace-rex--emacs-window ws)
                                                   :layout)
                                        :block)
                             :options)))
    (should (equal (car (read-from-string (aref (plist-get options :command) 3)))
                   '(hym/workspace-rex-show nil "zippy" "/tmp/say \"hi\"")))))

(defmacro hym/workspace-rex-test-with-fresh-tabs (&rest body)
  "Run BODY in a frame holding one ungrouped tab, with `root' a temp directory."
  (declare (indent 0) (debug t))
  `(let* ((root (file-name-as-directory (make-temp-file "hym-ws-root" t)))
          (temp (make-temp-file "hym-ws" nil ".eld"))
          (hym/workspace-registry-file temp)
          (hym/workspace--registry nil)
          (hym/workspace--loaded t)
          (hym/tab-group-last-tab (make-hash-table :test 'equal))
          (saved-tabs (frame-parameter nil 'tabs))
          (saved-mode hym/tabs-mode))
     (unwind-protect
         (progn
           (when hym/tabs-mode (hym/tabs-mode -1))
           (set-frame-parameter nil 'tabs nil)
           (hym/tabs-mode 1)
           ,@body)
       (hym/tabs-mode -1)
       (set-frame-parameter nil 'tabs saved-tabs)
       (when saved-mode (hym/tabs-mode 1))
       (when (file-exists-p temp) (delete-file temp))
       (delete-directory root t))))

(ert-deftest hym/workspace-rex-show-replaces-the-starting-tab-with-the-workspace ()
  (hym/workspace-rex-test-with-fresh-tabs
    (hym/workspace-put (list :name "Zippy Zap" :type 'directory :root root))
    (hym/workspace-rex-show nil "zippy_zap" "/elsewhere/")
    (should (equal (mapcar #'hym/tab-group (funcall tab-bar-tabs-function))
                   '("Zippy Zap")))
    (should (equal (hym/tab-group) "Zippy Zap"))))

(ert-deftest hym/workspace-rex-show-finds-the-workspace-by-session ()
  (hym/workspace-rex-test-with-fresh-tabs
    (hym/workspace-put (list :name "decoy" :type 'directory :root root))
    (hym/workspace-put (list :name "zippy" :type 'directory :root root
                             :rex-session "session:z"))
    (hym/workspace-rex-show "session:z" "decoy" "/elsewhere/")
    (should (equal (hym/tab-group) "zippy"))))

(ert-deftest hym/workspace-rex-show-falls-back-to-the-directory ()
  (hym/workspace-rex-test-with-fresh-tabs
    (hym/workspace-put (list :name "zippy" :type 'directory :root "/elsewhere/"
                             :rex-session "session:z"))
    (hym/workspace-rex-show "session:other" nil root)
    (should (derived-mode-p 'dired-mode))
    (should (equal default-directory root))
    (should (= (length (funcall tab-bar-tabs-function)) 1))
    (kill-buffer)))

(ert-deftest hym/workspace-rex-registers-as-a-terminal-backend ()
  (should (equal (assq 'rex hym/workspace-terminal-backends) '(rex . "in Rex"))))

(defmacro hym/workspace-rex-test-opening (spec &rest body)
  "Open SPEC in the Rex backend, then run BODY with the result in `terminal'.
The workspace's session is session:old; `json' holds the parsed
`session.new_window' arguments and `scheduled' the timers it starts, latest first."
  (declare (indent 1) (debug t))
  `(hym/workspace-rex-test-with-workspace
       '(:name "auth refactor" :slug "auth_refactor" :type worktree
         :root "/tmp/ws/auth_refactor" :repos ("api") :rex-session "session:old")
     (setq sessions '((:session_id "session:old" :label "auth-work")))
     (let ((hym/workspace-rex--terminals (make-hash-table :test 'equal))
           (hym/workspace-rex--events nil)
           (scheduled nil)
           (watching nil))
       (cl-letf (((symbol-function 'run-at-time)
                  (lambda (_delay _repeat fn &rest args) (push (cons fn args) scheduled)))
                 ((symbol-function 'hym/workspace-rex--watch)
                  (lambda () (setq watching t))))
         (let* ((terminal (hym/terminal-open 'rex ,spec))
                (json (pcase (car calls)
                        (`("api" "call" "session.new_window" ,args)
                         (json-parse-string args :object-type 'plist
                                            :array-type 'list)))))
           ,@body)))))

(ert-deftest hym/workspace-rex-opens-a-shell-tab-in-the-workspace-session ()
  (hym/workspace-rex-test-opening
      (hym/terminal-spec-create :workspace ws :name "claude"
                                :dir "/tmp/ws/auth_refactor"
                                :env '("HYM_WORKSPACE_AGENT=claude")
                                :initial-input " claude 'it'\\''s big'\n")
    (should (equal json
                   '(:session_id "session:old"
                     :window_label "claude"
                     :layout
                     (:block
                      (:flavor "com.superlogical.terminal.shell"
                       :label "claude"
                       :options
                       (:shell "none"
                        :command ("/usr/bin/env" "HYM_WORKSPACE_AGENT=claude"
                                  "/bin/fish" "--login")
                        :cwd "/tmp/ws/auth_refactor"
                        :initial_input " claude 'it'\\''s big'\n"))))))
    (should (hym/terminal-live-p terminal))
    (should watching)
    (should (equal scheduled '((hym/workspace-rex--select "session:old" "window:agent")
                               (hym/workspace-rex--reconcile))))))

(ert-deftest hym/workspace-rex-runs-commands-in-bash-and-keeps-their-tab ()
  (let ((hym/workspace-terminal-command-shell "/bin/bash")
        (shell-file-name "/bin/zsh"))
    (hym/workspace-rex-test-opening
        (hym/terminal-spec-create :workspace ws :name "server:api"
                                  :dir "/tmp/ws/auth_refactor/api"
                                  :command "set -a && source .env && mix phx.server")
      (let ((options (plist-get (plist-get (plist-get json :layout) :block) :options)))
        (should (equal (plist-get options :command)
                       '("/usr/bin/env" "/bin/fish" "--login" "-c" "exec $argv"
                         "/bin/bash" "-c" "set -m; set -a && source .env && mix phx.server")))
        (should (equal (plist-get options :exit) '(:on_completion :false)))
        (should-not (plist-member options :initial_input))))))

(defun hym/workspace-rex-test-event (type block &optional name)
  "Return a `rex events --all --json' line of TYPE about BLOCK.
NAME is the block event's name, for TYPE \"block_event\"."
  (json-serialize
   `(:type "session_event"
     :payload (:session_id "session:s"
               :event (:type ,type :payload (:block_id ,block ,@(and name (list :name name))))))))

(ert-deftest hym/workspace-rex-terminal-ends-when-its-program-exits-or-tab-closes ()
  (dolist (event (list (hym/workspace-rex-test-event "block_closed" "block:t")
                       (hym/workspace-rex-test-event "block_event" "block:t" "child_exited")))
    (let* ((hym/workspace-rex--terminals (make-hash-table :test 'equal))
           (hym/workspace-rex--events nil)
           (exits 0)
           (terminal (hym/rex-terminal-create :session "session:s" :block "block:t")))
      (puthash "block:t" (list :session "session:s" :on-exit (lambda () (setq exits (1+ exits)))
                               :pid nil)
               hym/workspace-rex--terminals)
      (hym/workspace-rex--handle-event (hym/workspace-rex-test-event "block_closed" "block:other"))
      (hym/workspace-rex--handle-event
       (hym/workspace-rex-test-event "block_event" "block:t" "process_changed"))
      (should (hym/terminal-live-p terminal))
      (hym/workspace-rex--handle-event event)
      (hym/workspace-rex--handle-event event)
      (should (= exits 1))
      (should-not (hym/terminal-live-p terminal)))))

(ert-deftest hym/workspace-rex-stop-closes-the-block ()
  (let ((hym/workspace-rex--terminals (make-hash-table :test 'equal))
        (hym/workspace-rex--events nil)
        (calls nil)
        (stopped nil))
    (puthash "block:t" (list :session "session:s" :on-exit #'ignore :pid nil)
             hym/workspace-rex--terminals)
    (cl-letf (((symbol-function 'hym/rex-call) (lambda (&rest args) (push args calls))))
      (hym/terminal-stop (hym/rex-terminal-create :session "session:s" :block "block:t")
                         (lambda () (setq stopped t))))
    (should (equal calls '(("block" "close" "--session" "session:s" "block:t"))))
    (should stopped)
    (should (zerop (hash-table-count hym/workspace-rex--terminals)))))

(ert-deftest hym/workspace-rex-teardown-kills-the-workspace-session ()
  (hym/workspace-rex-test-with-workspace
      '(:name "auth refactor" :slug "auth_refactor" :type worktree
        :root "/tmp/ws/auth_refactor" :repos ("api") :rex-session "session:old")
    (setq sessions '((:session_id "session:old" :label "auth-work")))
    (hym/terminal-teardown 'rex ws)
    (should (equal (reverse calls) '(("ls" "--json") ("kill" "session:old"))))
    (should-not (plist-get (hym/workspace-get "auth refactor") :rex-session))))

(ert-deftest hym/workspace-rex-teardown-leaves-rex-alone-without-a-session ()
  (hym/workspace-rex-test-with-workspace
      '(:name "auth refactor" :slug "auth_refactor" :type worktree
        :root "/tmp/ws/auth_refactor" :repos ("api"))
    (hym/terminal-teardown 'rex ws)
    (should-not calls)))

(ert-deftest hym/workspace-rex-events-filter-handles-split-lines ()
  (let ((handled nil)
        (process (make-pipe-process :name "hym-rex-test" :noquery t)))
    (unwind-protect
        (cl-letf (((symbol-function 'hym/workspace-rex--handle-event)
                   (lambda (line) (push line handled))))
          (hym/workspace-rex--events-filter process "{\"a\":1}\n{\"b\"")
          (hym/workspace-rex--events-filter process ":2}\n")
          (should (equal (reverse handled) '("{\"a\":1}" "{\"b\":2}"))))
      (delete-process process))))

(defmacro hym/workspace-rex-test-tracking (statuses &rest body)
  "Run BODY tracking three Rex terminals, collecting their exits in `exited'.
STATUSES maps block ids to what `process' reports; a block it leaves out,
or maps to `missing', is one Rex can't find."
  (declare (indent 1) (debug t))
  `(let ((hym/workspace-rex--terminals (make-hash-table :test 'equal))
         (hym/workspace-rex--events nil)
         (exited nil))
     (dolist (block '("block:running" "block:exited" "block:missing"))
       (puthash block (list :session "session:s" :on-exit (lambda () (push block exited))
                            :pid nil)
                hym/workspace-rex--terminals))
     (cl-letf (((symbol-function 'hym/rex-call)
                (lambda (&rest args)
                  (should (equal (nth 3 args) "session:s"))
                  (let ((status (alist-get (nth 5 args) ,statuses 'missing nil #'equal)))
                    (if (eq status 'missing)
                        (user-error "rex block failed: not found")
                      status)))))
       ,@body)))

(ert-deftest hym/workspace-rex-reconcile-finishes-terminals-rex-no-longer-runs ()
  (hym/workspace-rex-test-tracking '(("block:running" . (:child (:pid 10) :last_exit nil))
                                     ("block:exited" . (:child (:pid 11) :last_exit (:exit_code 1)))
                                     ("block:missing" . missing))
    (hym/workspace-rex--reconcile)
    (should (equal (sort exited #'string<) '("block:exited" "block:missing")))
    (should (equal (plist-get (gethash "block:running" hym/workspace-rex--terminals) :pid) 10))
    (should (= (hash-table-count hym/workspace-rex--terminals) 1))))

(ert-deftest hym/workspace-rex-reconcile-finishes-a-block-rex-restored-with-a-new-shell ()
  (let ((statuses (list (cons "block:running" '(:child (:pid 10) :last_exit nil)))))
    (hym/workspace-rex-test-tracking statuses
      (hym/workspace-rex--reconcile)
      (setq exited nil)
      (hym/workspace-rex--reconcile)
      (should-not exited)
      (setcdr (assoc "block:running" statuses) '(:child (:pid 99) :last_exit nil))
      (hym/workspace-rex--reconcile)
      (should (equal exited '("block:running")))
      (should (zerop (hash-table-count hym/workspace-rex--terminals))))))

(ert-deftest hym/workspace-rex-recover-resumes-watching-only-what-is-left ()
  (let (watched scheduled)
    (cl-letf (((symbol-function 'hym/workspace-rex--watch) (lambda () (setq watched t)))
              ((symbol-function 'run-at-time)
               (lambda (_delay _repeat fn &rest _) (push fn scheduled))))
      (hym/workspace-rex-test-tracking '(("block:running" . (:child (:pid 10) :last_exit nil)))
        (hym/workspace-rex--recover)
        (should watched)
        (should (equal scheduled '(hym/workspace-rex--reconcile))))
      (setq watched nil scheduled nil)
      (hym/workspace-rex-test-tracking '(("block:running" . missing))
        (hym/workspace-rex--recover)
        (should (= (length exited) 3))
        (should-not watched)
        (should-not scheduled)))))

(ert-deftest hym/workspace-rex-watch-recovers-when-the-stream-ends ()
  (let ((hym/workspace-rex--events nil))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (should (eq (plist-get args :sentinel) #'hym/workspace-rex--events-sentinel))
                 'events)))
      (hym/workspace-rex--watch)
      (should (eq hym/workspace-rex--events 'events)))
    (let ((process (make-pipe-process :name "hym-rex-test" :noquery t))
          scheduled)
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_delay _repeat fn &rest _) (push fn scheduled))))
        (delete-process process)
        (hym/workspace-rex--events-sentinel process "deleted\n"))
      (should (equal scheduled '(hym/workspace-rex--recover))))))

(ert-deftest hym/workspace-rex-first-terminal-starts-the-session-alone ()
  (hym/workspace-rex-test-with-workspace
      '(:name "auth refactor" :slug "auth_refactor" :type worktree
        :root "/tmp/ws/auth_refactor" :repos ("api"))
    (let ((hym/workspace-rex--terminals (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'hym/workspace-rex--watch) #'ignore))
        (let ((terminal (hym/terminal-open
                         'rex (hym/terminal-spec-create
                               :workspace ws :name "server:api"
                               :dir "/tmp/ws/auth_refactor/api"
                               :command "mix phx.server"))))
          (should (equal (hym/rex-terminal-block terminal) "block:first"))))
      (pcase-let ((`(("api" "call" "session.create" ,_)) calls))
        (should (equal (mapcar (lambda (window) (plist-get window :window_label))
                               (plist-get (hym/workspace-rex-test-json (car calls))
                                          :initial_windows))
                       '("server:api"))))
      (should (equal scheduled '(hym/workspace-rex--select "session:new" "window:first")))
      (should (equal (plist-get (hym/workspace-get "auth refactor") :rex-session)
                     "session:new")))))
