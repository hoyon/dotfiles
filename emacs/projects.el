;; -*- lexical-binding: t -*-

(require 'project)
(require 'seq)

;; config

; disable dispatch menu
(setq
 project-switch-commands 'project-find-file
 project-list-exclude '("/straight/repos/")
 compilation-ask-about-save nil)

;; multi-repo workspaces

(defvar hym/project-workspace-parents '("~/workspaces/" "~/orca/workspaces/")
  "Directories whose subdirectories are each a workspace of repos side by side.
A workspace is one project spanning all its repos and its own loose files.")

(defvar hym/project-notes-home "~/workspaces/"
  "Where notes for a project outside a workspace live, in a directory named after it.")

(defun hym/project-workspace-root (dir)
  "Return the root of the workspace containing DIR, or nil."
  (let ((dir (file-name-as-directory (expand-file-name dir))))
    (seq-some (lambda (parent)
                (let ((parent (file-name-as-directory (expand-file-name parent))))
                  (when-let* (((string-prefix-p parent dir))
                              (name (car (split-string (substring dir (length parent)) "/" t))))
                    (file-name-as-directory (expand-file-name name parent)))))
              hym/project-workspace-parents)))

(defun hym/project-try-workspace (dir)
  "Find the workspace containing DIR, for `project-find-functions'."
  (when-let* ((root (hym/project-workspace-root dir)))
    (cons 'hym/workspace root)))

(add-hook 'project-find-functions #'hym/project-try-workspace)

(cl-defmethod project-root ((project (head hym/workspace)))
  (cdr project))

;; The workspace root is not a git repo but each sub-repo is, so fd applies
;; every sub-repo's .gitignore while still listing the root's loose files.
;; Symlinks are not followed: the root's .claude/.agents links point back
;; into the sub-repos and would duplicate their files.
(cl-defmethod project-files ((project (head hym/workspace)) &optional dirs)
  (let ((dirs (or dirs (list (project-root project)))))
    (mapcan
     (lambda (dir)
       (let* ((default-directory (file-name-as-directory (expand-file-name dir)))
              (files (with-temp-buffer
                       (process-file "fd" nil t nil "--type" "f" "--hidden"
                                     "--exclude" ".git" "--color" "never")
                       (split-string (buffer-string) "\n" t))))
         (if (and project-files-relative-names (length= dirs 1))
             files
           (mapcar (lambda (f) (expand-file-name f default-directory)) files))))
     dirs)))

(defun hym/project-workspace-repos (root)
  "Return the repo directories directly inside workspace ROOT."
  (seq-filter (lambda (dir) (file-exists-p (expand-file-name ".git" dir)))
              (mapcar #'file-name-as-directory
                      (directory-files root t directory-files-no-dot-files-regexp))))

(defun hym/project-root (&optional may-prompt)
  "Return the current project's root, prompting for one when MAY-PROMPT.
Inside a workspace, that's the workspace's root."
  (when-let* ((project (project-current may-prompt)))
    (project-root project)))

(defmacro hym/with-repo-project (&rest body)
  "Run BODY with project.el seeing the repo at point, not a workspace round it."
  (declare (indent 0) (debug t))
  `(let ((project-find-functions (remq #'hym/project-try-workspace project-find-functions)))
     ,@body))

(defun hym/project-repo-root (&optional may-prompt)
  "Return the root of the repo at point, even inside a workspace."
  (hym/with-repo-project (hym/project-root may-prompt)))

(defun hym/project--dir-name (dir)
  (file-name-nondirectory (directory-file-name dir)))

(defun hym/project-pick-repo ()
  "Return a repo to act on.
In a workspace of several repos, prompt for one, the current one by default."
  (let ((current (hym/project-repo-root)))
    (if-let* ((root (hym/project-workspace-root default-directory))
              (repos (hym/project-workspace-repos root)))
        (if (null (cdr repos))
            (car repos)
          (let ((name (completing-read "Repo: " (mapcar #'hym/project--dir-name repos)
                                       nil t nil nil
                                       (and current (hym/project--dir-name current)))))
            (file-name-as-directory (expand-file-name name root))))
      (or current (user-error "Not in a repo")))))

;; search

(defun hym/project-ripgrep ()
  "Ripgrep the current repo only, even inside a workspace."
  (interactive)
  (let ((consult-project-function #'hym/project-repo-root))
    (consult-ripgrep)))

(defun hym/project-repo-find-file (&optional include-all)
  "Find a file in the current repo only, even inside a workspace.
With prefix argument INCLUDE-ALL, include gitignored files."
  (interactive "P")
  (hym/with-repo-project (project-find-file include-all)))

(defun hym/project-repo-find-file-all ()
  "Find a file in the current repo, including gitignored ones."
  (interactive)
  (hym/project-repo-find-file t))

;; notes and scratch

(defun hym/project-notes-dir ()
  "Return the directory holding the current project's notes and scratch.
A workspace keeps them in its root, anything else under `hym/project-notes-home'."
  (let ((root (or (hym/project-root) (user-error "Not in a project"))))
    (if (hym/project-workspace-root root)
        root
      (file-name-as-directory
       (expand-file-name (hym/project--dir-name root) hym/project-notes-home)))))

(defun hym/project--open-file-tab (name file)
  "Show FILE in the tab NAME of the current group, opening the tab if need be."
  (make-directory (file-name-directory file) t)
  (let* ((group (hym/tab-group))
         (position (hym/tab-find-position
                    (lambda (tab)
                      (and (equal (hym/tab-group tab) group)
                           (equal (alist-get 'name tab) name))))))
    (if position
        (tab-bar-select-tab position)
      (hym/tab-new-in-group group)
      (tab-bar-rename-tab name))
    (find-file file)))

(defun hym/project-notes ()
  "Open the current project's org notes in its notes tab."
  (interactive)
  (hym/project--open-file-tab "notes" (expand-file-name "notes.org" (hym/project-notes-dir))))

(defun hym/project-scratch ()
  "Open the current project's scratch file in its scratch tab.
The file has no extension, so it opens in `fundamental-mode'."
  (interactive)
  (hym/project--open-file-tab "scratch" (expand-file-name "scratch" (hym/project-notes-dir))))

;; git

(defun hym/project-git-status ()
  "Open magit status for a repo of the current project."
  (interactive)
  (magit-status (hym/project-pick-repo)))

(defun hym/project-git-diff ()
  "Show the PR-style delta diff (merge-base..HEAD) for a repo of the current project."
  (interactive)
  (let ((default-directory (hym/project-pick-repo)))
    (hym/git-delta-diff-merge-base)))

(defun hym/project-git-diff-unstaged-with-untracked ()
  "Show the unstaged diff, untracked files included, for a repo of the current project."
  (interactive)
  (let ((default-directory (hym/project-pick-repo)))
    (hym/git-delta-diff-unstaged-with-untracked)))

(defun hym/project-git-log ()
  "Open magit log for a repo of the current project.
Press D on a commit (or over a selected range) for its delta diff."
  (interactive)
  (let ((default-directory (hym/project-pick-repo)))
    (magit-log-head)))

;; project compile shortcuts

(defvar hym/project-compile-command "")
(defvar hym/project-run-command "")
(defvar hym/project-test-command "")

(put 'hym/project-compile-command 'safe-local-variable #'stringp)
(put 'hym/project-run-command 'safe-local-variable #'stringp)
(put 'hym/project-test-command 'safe-local-variable #'stringp)

(defun hym/project-compile ()
  "Compile project in the repo root."
  (declare (interactive-only compile))
  (interactive)
  (let ((default-directory (hym/project-repo-root t))
        (compilation-buffer-name-function
         (or project-compilation-buffer-name-function
             compilation-buffer-name-function)))
    (if (not (string= "" hym/project-compile-command))
        (ghostel-compile hym/project-compile-command)
      (call-interactively #'ghostel-compile))))

(defun hym/project-run ()
  "Run project in the repo root."
  (declare (interactive-only compile))
  (interactive)
  (if (not (string= "" hym/project-run-command))
      (let ((default-directory (hym/project-repo-root t))
            (compilation-buffer-name-function
             (or project-compilation-buffer-name-function
                 compilation-buffer-name-function)))
        (ghostel-compile hym/project-run-command))
    (message "hym/project-run-command not set!")))

(defun hym/project-test ()
  "Test project in the repo root."
  (declare (interactive-only compile))
  (interactive)
  (if (not (string= "" hym/project-test-command))
      (let ((default-directory (hym/project-repo-root t))
            (compilation-buffer-name-function
             (or project-compilation-buffer-name-function
                 compilation-buffer-name-function)))
        (ghostel-compile hym/project-test-command))
    (message "hym/project-test-command not set!")))

;; bindings

(when (fboundp 'hym/leader-def)
  (hym/leader-def
    "pp" 'project-switch-project
    "pf" 'hym/project-repo-find-file
    "pF" 'hym/project-repo-find-file-all
    "p/" 'hym/project-ripgrep
    "pc" 'hym/project-compile
    "pr" 'hym/project-run
    "pt" 'hym/project-test
    "p&" 'project-async-shell-command
    "p!" 'project-shell-command
    "pe" 'project-eshell
    "og" 'hym/project-git-status
    "od" 'hym/project-git-diff
    "oD" 'hym/project-git-diff-unstaged-with-untracked
    "ol" 'hym/project-git-log
    "oN" 'hym/project-notes
    "os" 'hym/project-scratch))
