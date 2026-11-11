;; -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(load-file (expand-file-name "workspaces.el" (file-name-directory load-file-name)))
(load-file (expand-file-name "tabs.el" (file-name-directory load-file-name)))
(load-file (expand-file-name "workspaces-sidebar.el" (file-name-directory load-file-name)))

(defmacro hym/workspace-sidebar-test-with-registry (&rest body)
  (declare (indent 0) (debug t))
  `(let* ((temp (make-temp-file "hym-ws" nil ".eld"))
          (hym/workspace-registry-file temp)
          (hym/workspace--registry nil)
          (hym/workspace--loaded t)
          (hym/workspace-sidebar-frame-predicate #'always)
          (hym/workspace-sidebar--point-name nil)
          (hym/workspace-sidebar--point-line nil)
          (hym/workspace-sidebar--start-line nil))
     (unwind-protect (progn ,@body)
       (when (file-exists-p temp) (delete-file temp)))))

(ert-deftest hym/workspace-sidebar-card-shows-worktree-repos-without-type-meta ()
  (hym/workspace-sidebar-test-with-registry
    (let ((card (hym/workspace-sidebar--card
                 '(:name "zippy" :type worktree :root "~/workspaces/zippy"
                   :repos ("a" "b")))))
      (should (string-match-p "zippy" card))
      (should (string-match-p "^  a " card))
      (should (string-match-p "^  b " card))
      (should-not (string-match-p "worktree" card))
      (should-not (string-match-p "2 repos" card))
      (should (equal (get-text-property 2 'hym/workspace card) "zippy"))
      (should (eq (get-text-property 2 'pointer card) 'hand))
      (let ((line-end (string-match-p "\n" card)))
        (should (eq (get-text-property (1- line-end) 'pointer card) 'hand))
        (should (equal (get-text-property (1- line-end) 'display card)
                       '(space :align-to right-fringe)))))))

(ert-deftest hym/workspace-sidebar-card-shows-status-badges ()
  (hym/workspace-sidebar-test-with-registry
    (let ((hym/workspace-sidebar-status-functions
           (list (lambda (ws)
                   (when (equal (hym/workspace-name ws) "srv")
                     (list "server running"))))))
      (should (string-match-p
               "server running"
               (hym/workspace-sidebar--card
                '(:name "srv" :type worktree :root "~" :repos ("a")))))
      (should-not (string-match-p
                   "server running"
                   (hym/workspace-sidebar--card
                    '(:name "other" :type project :root "~")))))))

(ert-deftest hym/workspace-sidebar-render-lists-active-only ()
  (hym/workspace-sidebar-test-with-registry
    (hym/workspace-put '(:name "live" :type project :root "~/l"))
    (hym/workspace-put '(:name "old" :type project :root "~/o" :archived t))
    (with-temp-buffer
      (hym/workspace-sidebar--render)
      (goto-char (point-min))
      (should (search-forward "live" nil t))
      (goto-char (point-min))
      (should-not (search-forward "old" nil t)))))

(ert-deftest hym/workspace-sidebar-render-numbers-active-workspaces ()
  (hym/workspace-sidebar-test-with-registry
    (hym/workspace-put '(:name "one" :type project :root "~/1"))
    (hym/workspace-put '(:name "two" :type project :root "~/2"))
    (with-temp-buffer
      (hym/workspace-sidebar--render)
      (goto-char (point-min))
      (should (search-forward "0 general" nil t))
      (should (search-forward "1 one" nil t))
      (should (search-forward "2 two" nil t)))))

(ert-deftest hym/workspace-sidebar-general-card-highlights-current-group ()
  (hym/workspace-sidebar-test-with-registry
    (let ((saved-tabs (frame-parameter nil 'tabs))
          (saved-mode hym/tabs-mode)
          (hym/tab-group-last-tab (make-hash-table :test 'equal)))
      (unwind-protect
          (progn
            (when hym/tabs-mode (hym/tabs-mode -1))
            (set-frame-parameter nil 'tabs nil)
            (hym/tabs-mode 1)
            (tab-bar-change-tab-group hym/default-tab-group)
            (let ((card (hym/workspace-sidebar--general-card)))
              (should (string-match-p "0 general" card))
              (should (memq 'hym/workspace-sidebar-current-bg
                            (ensure-list (get-text-property 0 'face card))))))
        (hym/tabs-mode -1)
        (set-frame-parameter nil 'tabs saved-tabs)
        (when saved-mode (hym/tabs-mode 1))))))

(ert-deftest hym/workspace-sidebar-general-card-visits-group-zero ()
  (hym/workspace-sidebar-test-with-registry
    (with-temp-buffer
      (hym/workspace-sidebar-mode)
      (hym/workspace-sidebar--render)
      (goto-char (point-min))
      (search-forward "0 general")
      (let (visited)
        (cl-letf (((symbol-function 'hym/tab-switch-to-default-group)
                   (lambda () (setq visited t))))
          (hym/workspace-sidebar-visit))
        (should visited)))))

(ert-deftest hym/workspace-sidebar-refreshes-after-tab-group-change ()
  (hym/workspace-sidebar-test-with-registry
    (let ((saved-tabs (frame-parameter nil 'tabs))
          (saved-mode hym/tabs-mode)
          (hym/tab-group-last-tab (make-hash-table :test 'equal))
          (buf (get-buffer-create hym/workspace-sidebar-buffer-name)))
      (unwind-protect
          (progn
            (when hym/tabs-mode (hym/tabs-mode -1))
            (set-frame-parameter nil 'tabs nil)
            (hym/tabs-mode 1)
            (tab-bar-change-tab-group "workspace")
            (with-current-buffer buf
              (hym/workspace-sidebar-mode)
              (hym/workspace-sidebar--render))
            (tab-bar-change-tab-group hym/default-tab-group)
            (with-current-buffer buf
              (goto-char (point-min))
              (search-forward "0 general")
              (should (memq 'hym/workspace-sidebar-current-bg
                            (ensure-list
                             (get-text-property (line-beginning-position)
                                                'face))))))
        (kill-buffer buf)
        (hym/tabs-mode -1)
        (set-frame-parameter nil 'tabs saved-tabs)
        (when saved-mode (hym/tabs-mode 1))))))

(ert-deftest hym/workspace-sidebar-at-point-returns-name ()
  (hym/workspace-sidebar-test-with-registry
    (hym/workspace-put '(:name "zippy" :type project :root "~/z"))
    (with-temp-buffer
      (hym/workspace-sidebar--render)
      (goto-char (point-min))
      (search-forward "zippy")
      (should (equal (hym/workspace-sidebar--at-point) "zippy")))))

(ert-deftest hym/workspace-sidebar-ensure-window-noop-when-not-visible ()
  (hym/workspace-sidebar-test-with-registry
    (let ((hym/workspace-sidebar--visible nil))
      (hym/workspace-sidebar--ensure-window)
      (should-not (get-buffer-window hym/workspace-sidebar-buffer-name t)))))

(ert-deftest hym/workspace-sidebar-ensure-window-shows-when-visible ()
  (hym/workspace-sidebar-test-with-registry
    (let ((hym/workspace-sidebar--visible t))
      (unwind-protect
          (progn
            (hym/workspace-sidebar--ensure-window)
            (should (get-buffer-window hym/workspace-sidebar-buffer-name t)))
        (when-let* ((win (get-buffer-window hym/workspace-sidebar-buffer-name t)))
          (delete-window win))))))

(ert-deftest hym/workspace-sidebar-ensure-window-skips-terminal-frames ()
  (hym/workspace-sidebar-test-with-registry
    (let ((hym/workspace-sidebar--visible t)
          (hym/workspace-sidebar-frame-predicate #'ignore))
      (hym/workspace-sidebar--ensure-window)
      (should-not (get-buffer-window hym/workspace-sidebar-buffer-name t)))))

(ert-deftest hym/workspace-sidebar-set-tab-visible-skips-terminal-frames ()
  (hym/workspace-sidebar-test-with-registry
    (let ((hym/workspace-sidebar-frame-predicate #'ignore))
      (hym/workspace-sidebar--set-current-tab-visible t)
      (should-not (get-buffer-window hym/workspace-sidebar-buffer-name t)))))

(ert-deftest hym/workspace-sidebar-opens-everywhere-at-startup ()
  (let ((hym/workspace-sidebar--visible nil)
        requested-state)
    (cl-letf (((symbol-function 'hym/workspace-sidebar--set-all-tabs-visible)
               (lambda (visible) (setq requested-state visible))))
      (hym/workspace-sidebar--open-at-startup))
    (should hym/workspace-sidebar--visible)
    (should requested-state)))

(ert-deftest hym/workspace-sidebar-toggle-applies-to-all-tabs-and-groups ()
  (hym/workspace-sidebar-test-with-registry
    (let ((saved-tabs (frame-parameter nil 'tabs))
          (saved-mode hym/tabs-mode)
          (hym/tab-group-last-tab (make-hash-table :test 'equal))
          (hym/workspace-sidebar--visible nil))
      (unwind-protect
          (progn
            (when hym/tabs-mode (hym/tabs-mode -1))
            (set-frame-parameter nil 'tabs nil)
            (hym/tabs-mode 1)
            (tab-bar-rename-tab "general")
            (tab-bar-change-tab-group hym/default-tab-group)
            (tab-bar-new-tab)
            (tab-bar-rename-tab "alpha")
            (tab-bar-change-tab-group "one")
            (tab-bar-new-tab)
            (tab-bar-rename-tab "beta")
            (tab-bar-change-tab-group "two")
            (let ((original-tab (1+ (tab-bar--current-tab-index))))
              (hym/workspace-sidebar-toggle)
              (should (= (1+ (tab-bar--current-tab-index)) original-tab))
              (dotimes (index 3)
                (let ((hym/tab-restore-group-selection nil))
                  (tab-bar-select-tab (1+ index)))
                (should (get-buffer-window hym/workspace-sidebar-buffer-name)))
              (hym/workspace-sidebar-toggle)
              (should-not hym/workspace-sidebar--visible)
              (dotimes (index 3)
                (let ((hym/tab-restore-group-selection nil))
                  (tab-bar-select-tab (1+ index)))
                (should-not
                 (get-buffer-window hym/workspace-sidebar-buffer-name)))))
        (setq hym/workspace-sidebar--visible nil)
        (hym/workspace-sidebar--set-all-tabs-visible nil)
        (when-let* ((buf (get-buffer hym/workspace-sidebar-buffer-name)))
          (kill-buffer buf))
        (hym/tabs-mode -1)
        (set-frame-parameter nil 'tabs saved-tabs)
        (when saved-mode (hym/tabs-mode 1))))))

(ert-deftest hym/workspace-sidebar-archive-marks-and-hides ()
  (hym/workspace-sidebar-test-with-registry
    (hym/workspace-put '(:name "z" :type project :root "~/z"))
    (with-temp-buffer
      (hym/workspace-sidebar-mode)
      (hym/workspace-sidebar--render)
      (goto-char (point-min))
      (search-forward "z")
      (hym/workspace-sidebar-archive)
      (should (hym/workspace-archived-p (hym/workspace-get "z")))
      (goto-char (point-min))
      (should-not (search-forward "z" nil t)))))

(ert-deftest hym/workspace-sidebar-render-keeps-point-on-workspace ()
  (hym/workspace-sidebar-test-with-registry
    (hym/workspace-put '(:name "a" :type project :root "~"))
    (hym/workspace-put '(:name "b" :type project :root "~"))
    (hym/workspace-put '(:name "c" :type project :root "~"))
    (with-temp-buffer
      (hym/workspace-sidebar--render)
      (goto-char (point-min))
      (search-forward "b")
      (beginning-of-line)
      (should (equal (hym/workspace-sidebar--at-point) "b"))
      (hym/workspace-sidebar--render)
      (should (equal (hym/workspace-sidebar--at-point) "b")))))

(ert-deftest hym/workspace-sidebar-render-honours-remembered-point ()
  (hym/workspace-sidebar-test-with-registry
    (hym/workspace-put '(:name "a" :type project :root "~"))
    (hym/workspace-put '(:name "b" :type project :root "~"))
    (with-temp-buffer
      (let ((hym/workspace-sidebar--point-name "b"))
        (hym/workspace-sidebar--render)
        (should (equal (hym/workspace-sidebar--at-point) "b"))))))

(ert-deftest hym/workspace-sidebar-render-keeps-exact-clicked-line ()
  (hym/workspace-sidebar-test-with-registry
    (hym/workspace-put '(:name "a" :type worktree :root "~" :repos ("x")))
    (hym/workspace-put '(:name "b" :type worktree :root "~" :repos ("y")))
    (with-temp-buffer
      (let ((hym/workspace-sidebar-status-functions
             (list (lambda (ws)
                     (when (equal (hym/workspace-name ws) "b")
                       (list "agent running"))))))
        (hym/workspace-sidebar--render)
        (goto-char (point-min))
        (search-forward "b")
        (forward-line 1)
        (should (equal (hym/workspace-sidebar--at-point) "b"))
        (let ((repo (buffer-substring (line-beginning-position) (line-end-position)))
              (hym/workspace-sidebar--point-name "b")
              (hym/workspace-sidebar--point-line (line-number-at-pos)))
          (should (string-match-p "y" repo))
          (hym/workspace-sidebar--render)
          (should (equal (buffer-substring (line-beginning-position) (line-end-position))
                         repo)))))))

(ert-deftest hym/workspace-sidebar-render-keeps-scroll-position ()
  (hym/workspace-sidebar-test-with-registry
    (dotimes (i 5)
      (hym/workspace-put (list :name (format "ws%d" i) :type 'project :root "~")))
    (let ((buf (get-buffer-create hym/workspace-sidebar-buffer-name)))
      (unwind-protect
          (with-current-buffer buf
            (hym/workspace-sidebar-mode)
            (hym/workspace-sidebar--render)
            (let ((win (display-buffer buf)))
              (setq hym/workspace-sidebar--start-line 4)
              (hym/workspace-sidebar--render)
              (should (= (line-number-at-pos (window-start win)) 4))))
        (when-let* ((win (get-buffer-window buf t)))
          (delete-window win))
        (kill-buffer buf)))))

(ert-deftest hym/workspace-sidebar-card-highlights-current-workspace ()
  (hym/workspace-sidebar-test-with-registry
    (let ((saved-tabs (frame-parameter nil 'tabs))
          (saved-mode hym/tabs-mode)
          (hym/tab-group-last-tab (make-hash-table :test 'equal)))
      (unwind-protect
          (progn
            (when hym/tabs-mode (hym/tabs-mode -1))
            (set-frame-parameter nil 'tabs nil)
            (hym/tabs-mode 1)
            (tab-bar-change-tab-group "cur")
            (hym/workspace-put '(:name "cur" :type project :root "~"))
            (hym/workspace-put '(:name "other" :type project :root "~"))
            (let ((cur (hym/workspace-sidebar--card (hym/workspace-get "cur")))
                  (other (hym/workspace-sidebar--card (hym/workspace-get "other"))))
              (should (memq 'hym/workspace-sidebar-current-bg
                            (ensure-list (get-text-property 0 'face cur))))
              (should-not (memq 'hym/workspace-sidebar-current-bg
                                (ensure-list (get-text-property 0 'face other))))
              (should-not (string-match-p "▸" cur))
              (should-not (string-match-p "▸" other))))
        (hym/tabs-mode -1)
        (set-frame-parameter nil 'tabs saved-tabs)
        (when saved-mode (hym/tabs-mode 1))))))

(ert-deftest hym/workspace-sidebar-auto-refreshes-on-registry-change ()
  (hym/workspace-sidebar-test-with-registry
    (let ((buf (get-buffer-create hym/workspace-sidebar-buffer-name)))
      (unwind-protect
          (with-current-buffer buf
            (hym/workspace-sidebar-mode)
            (hym/workspace-sidebar--render)
            (goto-char (point-min))
            (should-not (search-forward "fresh" nil t))
            (hym/workspace-put '(:name "fresh" :type project :root "~/f"))
            (goto-char (point-min))
            (should (search-forward "fresh" nil t)))
        (kill-buffer buf)))))

(ert-deftest hym/workspace-sidebar-archived-section-toggles ()
  (hym/workspace-sidebar-test-with-registry
    (hym/workspace-put '(:name "live" :type project :root "~/l"))
    (hym/workspace-put '(:name "gone" :type project :root "~/g" :archived t))
    (with-temp-buffer
      (let ((hym/workspace-sidebar--show-archived nil))
        (hym/workspace-sidebar--render)
        (goto-char (point-min))
        (should-not (search-forward "gone" nil t)))
      (let ((hym/workspace-sidebar--show-archived t))
        (hym/workspace-sidebar--render)
        (goto-char (point-min))
        (should (search-forward "ARCHIVED" nil t))
        (should (search-forward "gone" nil t))))))

(ert-deftest hym/workspace-sidebar-rename-follows-renamed-workspace ()
  (hym/workspace-sidebar-test-with-registry
    (hym/workspace-put '(:name "old" :type project :root "~/o"))
    (with-temp-buffer
      (hym/workspace-sidebar-mode)
      (hym/workspace-sidebar--render)
      (hym/workspace-sidebar--goto-workspace "old")
      (hym/workspace-sidebar-rename "new")
      (should (equal hym/workspace-sidebar--point-name "new"))
      (should (hym/workspace-get "new"))
      (should-not (hym/workspace-get "old")))))

(ert-deftest hym/workspace-sidebar-unarchive-soft-for-non-worktree ()
  (hym/workspace-sidebar-test-with-registry
    (hym/workspace-put '(:name "p" :type project :root "~/p" :archived t))
    (let ((hym/workspace-sidebar--show-archived t))
      (with-temp-buffer
        (hym/workspace-sidebar-mode)
        (hym/workspace-sidebar--render)
        (hym/workspace-sidebar--goto-workspace "p")
        (hym/workspace-sidebar-unarchive)
        (should-not (hym/workspace-archived-p (hym/workspace-get "p")))))))

(ert-deftest hym/workspace-sidebar-keymap-and-evil-keymap-agree ()
  (let ((keys '("d" "x" "c" "+" "g" "a" "u" "r" "!"
                "M-<up>" "M-<down>" "M-k" "M-j")))
    (dolist (key keys)
      (should (commandp (lookup-key hym/workspace-sidebar-mode-map (kbd key)))))
    (should (commandp (lookup-key hym/workspace-sidebar-mode-map (kbd "RET"))))
    (should (commandp (lookup-key hym/workspace-sidebar-mode-map (kbd "TAB"))))))

(ert-deftest hym/workspace-sidebar-move-reorders-and-renumbers-cards ()
  (hym/workspace-sidebar-test-with-registry
    (hym/workspace-put '(:name "one" :type project :root "~/1"))
    (hym/workspace-put '(:name "two" :type project :root "~/2"))
    (hym/workspace-put '(:name "three" :type project :root "~/3"))
    (with-temp-buffer
      (hym/workspace-sidebar-mode)
      (hym/workspace-sidebar--render)
      (hym/workspace-sidebar--goto-workspace "two")
      (hym/workspace-sidebar-move-up)
      (should (equal (hym/workspace-sidebar--at-point) "two"))
      (goto-char (point-min))
      (should (search-forward "1 two" nil t))
      (should (search-forward "2 one" nil t))
      (should (search-forward "3 three" nil t))
      (should (equal (mapcar #'hym/workspace-name (hym/workspace-active))
                     '("two" "one" "three"))))))

(ert-deftest hym/workspace-sidebar-archive-delegates-to-type-handler ()
  (hym/workspace-sidebar-test-with-registry
    (let* ((archived nil)
           (hym/workspace-type-handlers
            (list (cons 'worktree
                        (list :archive (lambda (ws)
                                         (setq archived
                                               (hym/workspace-name ws))))))))
      (hym/workspace-put '(:name "wt" :type worktree :root "~/wt" :repos ("a")))
      (with-temp-buffer
        (hym/workspace-sidebar--render)
        (goto-char (point-min))
        (search-forward "wt")
        (beginning-of-line)
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (hym/workspace-sidebar-archive)))
      (should (equal archived "wt"))
      (should-not (hym/workspace-archived-p (hym/workspace-get "wt"))))))

(ert-deftest hym/workspace-sidebar-archive-soft-archives-untyped-workspace ()
  (hym/workspace-sidebar-test-with-registry
    (let ((hym/workspace-type-handlers nil))
      (hym/workspace-put '(:name "plain" :type directory :root "~/p"))
      (with-temp-buffer
        (hym/workspace-sidebar--render)
        (goto-char (point-min))
        (search-forward "plain")
        (beginning-of-line)
        (hym/workspace-sidebar-archive))
      (should (hym/workspace-archived-p (hym/workspace-get "plain"))))))

(ert-deftest hym/workspace-sidebar-archive-does-not-clobber-concurrent-edits ()
  (hym/workspace-sidebar-test-with-registry
    (let ((hym/workspace-type-handlers nil))
      (hym/workspace-put '(:name "zed" :type directory :root "~/zed" :repos (".")))
      (with-temp-buffer
        (hym/workspace-sidebar--render)
        (goto-char (point-min))
        (search-forward "zed")
        (beginning-of-line)
        ;; The card was rendered from an older copy of the entry; a write
        ;; landing in between must survive the archive.
        (hym/workspace-put (plist-put (copy-sequence (hym/workspace-get "zed"))
                                      :base-branch "develop"))
        (hym/workspace-sidebar-archive))
      (should (hym/workspace-archived-p (hym/workspace-get "zed")))
      (should (equal (hym/workspace-base-branch (hym/workspace-get "zed"))
                     "develop")))))
