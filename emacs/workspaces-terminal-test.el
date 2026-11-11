;; -*- lexical-binding: t -*-

(require 'ert)
(load-file (expand-file-name "workspaces.el" (file-name-directory load-file-name)))
(load-file (expand-file-name "workspaces-terminal.el" (file-name-directory load-file-name)))

(defmacro hym/workspace-terminal-test-with-backends (default &rest body)
  "Run BODY with ghostel and rex registered and DEFAULT the default backend."
  (declare (indent 1) (debug t))
  `(let ((hym/workspace-terminal-backends '((ghostel . "in ghostel") (rex . "in Rex")))
         (hym/workspace-terminal-backend ,default))
     ,@body))

(ert-deftest hym/workspace-terminal-backend-names-put-the-default-first ()
  (hym/workspace-terminal-test-with-backends 'rex
    (should (equal (hym/workspace-terminal-backend-names) '(rex ghostel)))))

(ert-deftest hym/workspace-terminal-label-suffixes-only-other-backends ()
  (hym/workspace-terminal-test-with-backends 'rex
    (should (equal (hym/workspace-terminal-label "claude" 'rex) "claude"))
    (should (equal (hym/workspace-terminal-label "claude" 'ghostel) "claude in ghostel"))))

(ert-deftest hym/workspace-terminal-backend-toggle-cycles-through-backends ()
  (hym/workspace-terminal-test-with-backends 'ghostel
    (hym/workspace-terminal-backend-toggle)
    (should (eq hym/workspace-terminal-backend 'rex))
    (hym/workspace-terminal-backend-toggle)
    (should (eq hym/workspace-terminal-backend 'ghostel))))

(ert-deftest hym/workspace-terminal-open-uses-the-default-unless-told ()
  (hym/workspace-terminal-test-with-backends 'rex
    (let (opened)
      (cl-letf (((symbol-function 'hym/terminal-open)
                 (lambda (backend _spec) (push backend opened))))
        (hym/workspace-terminal-open (hym/terminal-spec-create :name "shell"))
        (hym/workspace-terminal-open (hym/terminal-spec-create :name "shell") 'ghostel))
      (should (equal opened '(ghostel rex))))))

(ert-deftest hym/workspace-terminal-teardown-asks-every-backend ()
  (hym/workspace-terminal-test-with-backends 'ghostel
    (let (torn-down)
      (cl-letf (((symbol-function 'hym/terminal-teardown)
                 (lambda (backend ws) (push (list backend ws) torn-down))))
        (hym/workspace-run-teardown '(:name "w")))
      (should (equal (reverse torn-down) '((ghostel (:name "w")) (rex (:name "w"))))))))

(ert-deftest hym/workspace-terminal-ghostel-stop-without-a-process-cleans-up ()
  (let ((buffer (generate-new-buffer " *ghostel-stop-test*"))
        stopped)
    (hym/terminal-stop (hym/ghostel-terminal-create :buffer buffer)
                       (lambda () (setq stopped t)))
    (should-not (buffer-live-p buffer))
    (should stopped)))

(ert-deftest hym/workspace-terminal-ghostel-runs-commands-in-bash ()
  (let ((hym/workspace-terminal-command-shell "/bin/bash")
        (shell-file-name "/bin/zsh")
        (shell-command-switch "-ic")
        ran)
    (cl-letf (((symbol-function 'hym/workspace-spawn-tab)
               (lambda (_ws _name setup &optional _reuse) (funcall setup)))
              ((symbol-function 'ghostel-compile)
               (lambda (command &rest _)
                 (setq ran (list shell-file-name shell-command-switch command))
                 (get-buffer-create ghostel-compile-buffer-name))))
      (unwind-protect
          (hym/terminal-open 'ghostel
                             (hym/terminal-spec-create :workspace '(:name "w")
                                                       :name "server:api" :dir "/tmp/"
                                                       :command "set -a && run"))
        (kill-buffer "*w: server:api*")))
    (should (equal ran '("/bin/bash" "-c" "set -a && run")))))
