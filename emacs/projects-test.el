;; -*- lexical-binding: t -*-

(require 'ert)
(load-file (expand-file-name "projects.el" (file-name-directory load-file-name)))

(defmacro hym/project-test-with-workspaces (&rest body)
  "Run BODY with `parent' bound to a throwaway workspace parent directory."
  (declare (indent 0) (debug t))
  `(let* ((parent (file-name-as-directory (make-temp-file "hym-project-test" t)))
          (hym/project-workspace-parents (list parent))
          (hym/project-notes-home (expand-file-name "notes-home/" parent)))
     (unwind-protect
         (progn ,@body)
       (delete-directory parent t))))

(defun hym/project-test-repo (dir)
  "Make DIR look like a git repo and return it."
  (make-directory (expand-file-name ".git" dir) t)
  (file-name-as-directory dir))

(ert-deftest hym/project-workspace-root-is-the-directory-under-a-parent ()
  (hym/project-test-with-workspaces
    (let ((ws (expand-file-name "ws/" parent)))
      (should (equal (hym/project-workspace-root (expand-file-name "repo/lib/" ws)) ws))
      (should (equal (hym/project-workspace-root ws) ws))
      (should-not (hym/project-workspace-root parent))
      (should-not (hym/project-workspace-root temporary-file-directory)))))

(ert-deftest hym/project-current-spans-the-workspace-and-repo-root-does-not ()
  (hym/project-test-with-workspaces
    (let* ((ws (expand-file-name "ws/" parent))
           (repo (hym/project-test-repo (expand-file-name "api/" ws)))
           (default-directory repo))
      (should (equal (hym/project-root) ws))
      (should (equal (hym/project-repo-root) repo)))))

(ert-deftest hym/project-workspace-repos-lists-only-repos ()
  (hym/project-test-with-workspaces
    (let* ((ws (expand-file-name "ws/" parent))
           (api (hym/project-test-repo (expand-file-name "api/" ws)))
           (web (hym/project-test-repo (expand-file-name "web/" ws))))
      (make-directory (expand-file-name "scratch-dir/" ws))
      (should (equal (hym/project-workspace-repos ws) (list api web))))))

(ert-deftest hym/project-pick-repo-takes-the-only-repo-without-asking ()
  (hym/project-test-with-workspaces
    (let* ((ws (expand-file-name "ws/" parent))
           (api (hym/project-test-repo (expand-file-name "api/" ws)))
           (default-directory ws))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (error "Asked"))))
        (should (equal (hym/project-pick-repo) api))))))

(ert-deftest hym/project-pick-repo-offers-the-current-repo-first ()
  (hym/project-test-with-workspaces
    (let* ((ws (expand-file-name "ws/" parent))
           (_api (hym/project-test-repo (expand-file-name "api/" ws)))
           (web (hym/project-test-repo (expand-file-name "web/" ws)))
           (default-directory web)
           offered)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt _choices _pred _require _initial _hist default)
                   (setq offered default))))
        (should (equal (hym/project-pick-repo) web))
        (should (equal offered "web"))))))

(ert-deftest hym/project-notes-live-in-the-workspace-root ()
  (hym/project-test-with-workspaces
    (let* ((ws (expand-file-name "ws/" parent))
           (default-directory (hym/project-test-repo (expand-file-name "api/" ws))))
      (should (equal (hym/project-notes-dir) ws)))))

(ert-deftest hym/project-notes-outside-a-workspace-live-under-notes-home ()
  (hym/project-test-with-workspaces
    (let* ((elsewhere (file-name-as-directory (make-temp-file "hym-project-test-repo" t)))
           (default-directory (hym/project-test-repo elsewhere)))
      (unwind-protect
          (should (equal (hym/project-notes-dir)
                         (file-name-as-directory
                          (expand-file-name (file-name-nondirectory (directory-file-name elsewhere))
                                            hym/project-notes-home))))
        (delete-directory elsewhere t)))))
