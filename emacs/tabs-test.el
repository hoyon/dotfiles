;; -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(load-file (expand-file-name "tabs.el" (file-name-directory load-file-name)))

(defmacro hym/tabs-test-with-clean-frame (&rest body)
  "Run BODY with an isolated tab list on the selected frame."
  (declare (indent 0) (debug t))
  `(let ((saved-tabs (frame-parameter nil 'tabs))
         (saved-tab-bar-mode tab-bar-mode)
         (saved-history-mode tab-bar-history-mode)
         (saved-hym-tabs-mode hym/tabs-mode)
         (hym/tab-group-last-tab (make-hash-table :test 'equal)))
     (unwind-protect
         (progn
           (when hym/tabs-mode
             (hym/tabs-mode -1))
           (set-frame-parameter nil 'tabs nil)
           (tab-bar-history-mode 1)
           (hym/tabs-mode 1)
           ,@body)
       (hym/tabs-mode -1)
       (tab-bar-history-mode (if saved-history-mode 1 -1))
       (set-frame-parameter nil 'tabs saved-tabs)
       (tab-bar-mode (if saved-tab-bar-mode 1 -1))
       (when saved-hym-tabs-mode
         (hym/tabs-mode 1)))))

(defun hym/tabs-test-create (name group)
  "Create a tab named NAME in GROUP."
  (tab-bar-new-tab)
  (tab-bar-rename-tab name)
  (tab-bar-change-tab-group group))

(defun hym/tabs-test-current-name ()
  "Return the current tab name."
  (alist-get 'name (tab-bar--current-tab)))

(ert-deftest hym/tab-new-inherits-current-group ()
  (hym/tabs-test-with-clean-frame
    (tab-bar-change-tab-group "workspace")
    (tab-new)
    (should (equal (hym/tab-group) "workspace"))))

(ert-deftest hym/tab-default-group-is-zero-and-other-groups-start-at-one ()
  (hym/tabs-test-with-clean-frame
    (tab-bar-change-tab-group hym/default-tab-group)
    (should (string-match-p
             "┃0 general┃"
             (tab-bar-tab-group-format-default (tab-bar--current-tab) 1 t)))
    (hym/tabs-test-create "workspace" "workspace")
    (should (string-match-p
             "┃1 workspace┃"
             (tab-bar-tab-group-format-default (tab-bar--current-tab) 2 t)))))

(ert-deftest hym/tab-switch-to-default-group-restores-or-creates-it ()
  (hym/tabs-test-with-clean-frame
    (tab-bar-change-tab-group "workspace")
    (hym/tab-switch-to-default-group)
    (should (equal (hym/tab-group) hym/default-tab-group))
    (let ((general-id (hym/tab-id (tab-bar--current-tab-find))))
      (hym/tabs-test-create "workspace-2" "workspace")
      (hym/tab-switch-to-default-group)
      (should (eq (alist-get 'hym/id (tab-bar--current-tab)) general-id)))))

(ert-deftest hym/open-dir-standalone-command-targets-default-group ()
  (hym/tabs-test-with-clean-frame
    (tab-bar-change-tab-group "workspace")
    (cl-letf (((symbol-function 'dired) #'ignore)
              ((symbol-function 'hym/raise-frame) #'ignore))
      (hym/open-dir-in-tab-group temporary-file-directory "workspace"))
    (should (equal (hym/tab-group) hym/default-tab-group))))

(ert-deftest hym/git-delta-diff-refs-targets-default-group ()
  (hym/tabs-test-with-clean-frame
    (tab-bar-change-tab-group "workspace")
    (let ((buffer (get-buffer-create " *hym-tabs-test-diff*")))
      (unwind-protect
          (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
                    ((symbol-function 'hym/git-delta-diff-buffer)
                     (lambda (&rest _) buffer))
                    ((symbol-function 'hym/git-delta-diff-refresh) #'ignore)
                    ((symbol-function 'hym/raise-frame) #'ignore))
            (hym/git-delta-diff-refs
             "main" "HEAD" "workspace" temporary-file-directory)
            (should (equal (hym/tab-group) hym/default-tab-group)))
        (kill-buffer buffer)))))

(ert-deftest hym/tab-close-stays-in-group ()
  (hym/tabs-test-with-clean-frame
    (tab-bar-rename-tab "A1")
    (tab-bar-change-tab-group "A")
    (hym/tabs-test-create "B1" "B")
    (hym/tabs-test-create "B2" "B")

    (hym/tab-group-switch-to "A")
    (hym/tab-group-switch-to "B")
    (tab-close)
    (should (equal (hym/tabs-test-current-name) "B1"))
    (hym/tab-group-switch-to "A")
    (hym/tab-group-switch-to "B")
    (should (equal (hym/tabs-test-current-name) "B1"))

    (hym/tabs-test-create "B2" "B")
    (tab-bar-select-tab 2)
    (tab-close)
    (should (equal (hym/tabs-test-current-name) "B2"))))

(ert-deftest hym/tab-group-restores-duplicate-name-by-id ()
  (hym/tabs-test-with-clean-frame
    (tab-bar-rename-tab "A1")
    (tab-bar-change-tab-group "A")
    (hym/tabs-test-create "same" "B")
    (hym/tabs-test-create "same" "B")
    (let ((expected-id (hym/tab-id (tab-bar--current-tab-find))))
      (hym/tab-group-switch-to "A")
      (hym/tab-group-switch-to "B")
      (should (eq (alist-get 'hym/id (tab-bar--current-tab))
                  expected-id)))))

(ert-deftest hym/tab-close-last-in-group-may-leave-group ()
  (hym/tabs-test-with-clean-frame
    (tab-bar-rename-tab "A1")
    (tab-bar-change-tab-group "A")
    (hym/tabs-test-create "B1" "B")
    (tab-close)
    (should-not (equal (hym/tab-group) "B"))))

(ert-deftest hym/tab-prevented-close-preserves-selection ()
  (hym/tabs-test-with-clean-frame
    (tab-bar-rename-tab "A1")
    (tab-bar-change-tab-group "A")
    (hym/tabs-test-create "B1" "B")
    (hym/tabs-test-create "B2" "B")
    (let ((current-id (hym/tab-id (tab-bar--current-tab-find)))
          (tab-bar-tab-prevent-close-functions (list (lambda (&rest _) t))))
      (tab-close)
      (should (= (length (funcall tab-bar-tabs-function)) 3))
      (should (eq (alist-get 'hym/id (tab-bar--current-tab))
                  current-id))
      (should (equal (hym/tabs-test-current-name) "B2")))))

(ert-deftest hym/tab-select-in-group-picks-nth-tab-of-current-group ()
  (hym/tabs-test-with-clean-frame
    (tab-bar-rename-tab "other")
    (tab-bar-change-tab-group "other-group")
    (hym/tabs-test-create "first" "group")
    (hym/tabs-test-create "second" "group")
    (hym/tabs-test-create "third" "group")
    (hym/tab-select-in-group 1)
    (should (equal (hym/tabs-test-current-name) "first"))
    (hym/tab-select-in-group 3)
    (should (equal (hym/tabs-test-current-name) "third"))))

(ert-deftest hym/tab-select-in-group-ignores-out-of-range ()
  (hym/tabs-test-with-clean-frame
    (hym/tabs-test-create "only" "group")
    (hym/tab-select-in-group 4)
    (should (equal (hym/tabs-test-current-name) "only"))))

(ert-deftest hym/tab-group-rename-moves-every-tab-in-the-group ()
  (hym/tabs-test-with-clean-frame
    (tab-bar-change-tab-group "keep")
    (hym/tabs-test-create "a" "old")
    (hym/tabs-test-create "b" "old")
    (hym/tab-group-rename "old" "new")
    (should (member "new" (hym/tab-groups)))
    (should-not (member "old" (hym/tab-groups)))
    (should (member "keep" (hym/tab-groups)))))

(ert-deftest hym/tab-select-in-group-command-captures-its-index ()
  (hym/tabs-test-with-clean-frame
    (hym/tabs-test-create "first" "group")
    (hym/tabs-test-create "second" "group")
    (funcall (hym/tab-select-in-group-command 2))
    (should (equal (hym/tabs-test-current-name) "second"))
    (funcall (hym/tab-select-in-group-command 1))
    (should (equal (hym/tabs-test-current-name) "first"))))

(ert-deftest hym/tabs-number-bindings-cover-one-to-nine ()
  (let ((bindings (hym/tabs--number-bindings "t%d")))
    (should (= 18 (length bindings)))
    (should (equal "t1" (nth 0 bindings)))
    (should (equal "t9" (nth 16 bindings)))
    (should (commandp (nth 17 bindings)))))

(ert-deftest hym/tab-close-and-kill-terminals-kills-only-unshared-terminals ()
  (hym/tabs-test-with-clean-frame
    (let ((hym/tab-terminal-modes '(hym/tabs-test-terminal-mode))
          (terminal (generate-new-buffer "terminal"))
          (shared (generate-new-buffer "shared"))
          (file (generate-new-buffer "file")))
      (unwind-protect
          (progn
            (define-derived-mode hym/tabs-test-terminal-mode fundamental-mode "T")
            (dolist (buf (list terminal shared))
              (with-current-buffer buf (hym/tabs-test-terminal-mode)))
            (switch-to-buffer shared)
            (hym/tabs-test-create "agent" "group")
            (delete-other-windows)
            (switch-to-buffer terminal)
            (display-buffer shared '(display-buffer-pop-up-window))
            (display-buffer file '(display-buffer-pop-up-window))
            (hym/tab-close-and-kill-terminals)
            (should-not (member "agent" (mapcar (lambda (tab) (alist-get 'name tab))
                                                (funcall tab-bar-tabs-function))))
            (should-not (buffer-live-p terminal))
            (should (buffer-live-p shared))
            (should (buffer-live-p file)))
        (dolist (buf (list terminal shared file))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest hym/tab-select-group-numbers-groups-as-the-bar-does ()
  (hym/tabs-test-with-clean-frame
    (tab-bar-change-tab-group hym/default-tab-group)
    (hym/tabs-test-create "one" "first")
    (hym/tabs-test-create "two" "second")
    (hym/tab-switch-to-default-group)
    (hym/tab-select-group 2)
    (should (equal (hym/tab-group) "second"))
    (hym/tab-select-group 1)
    (should (equal (hym/tab-group) "first"))
    (hym/tab-select-group 3)
    (should (equal (hym/tab-group) "first"))))

(ert-deftest hym/tab-bar-shows-only-the-current-groups-tabs ()
  (hym/tabs-test-with-clean-frame
    (tab-bar-change-tab-group hym/default-tab-group)
    (tab-bar-rename-tab "elsewhere")
    (hym/tabs-test-create "here" "group")
    (hym/tabs-test-create "also-here" "group")
    (let ((bar (format "%s" (hym/tab-format-current-group-tabs))))
      (should (string-match-p "also-here" bar))
      (should (string-match-p "«1 here»" bar))
      (should-not (string-match-p "elsewhere" bar)))))

(ert-deftest hym/open-project-tab-starts-the-group-in-place-of-the-starting-tab ()
  (hym/tabs-test-with-clean-frame
    (cl-letf (((symbol-function 'dired) #'ignore))
      (hym/open-project-tab temporary-file-directory "project"))
    (should (equal (hym/tab-group) "project"))
    (should (equal (hym/tabs-test-current-name) "files"))
    (should (equal (hym/tab-groups) '("project")))))

(ert-deftest hym/open-project-tab-switches-to-a-group-already-open ()
  (hym/tabs-test-with-clean-frame
    (hym/tabs-test-create "files" "project")
    (hym/tabs-test-create "notes" "project")
    (hym/tab-switch-to-default-group)
    (hym/tab-new-in-default-group)
    (let ((tab-count (length (funcall tab-bar-tabs-function))))
      (cl-letf (((symbol-function 'dired) #'ignore))
        (hym/open-project-tab temporary-file-directory "project"))
      (should (equal (hym/tabs-test-current-name) "notes"))
      (should (= (length (funcall tab-bar-tabs-function)) (1- tab-count))))))

(ert-deftest hym/open-project-tab-without-a-group-stays-in-the-starting-tab ()
  (hym/tabs-test-with-clean-frame
    (let (shown)
      (cl-letf (((symbol-function 'dired) (lambda (dir) (setq shown dir))))
        (hym/open-project-tab temporary-file-directory nil))
      (should (equal shown temporary-file-directory))
      (should (= (length (funcall tab-bar-tabs-function)) 1)))))
