;; -*- lexical-binding: t -*-

(require 'ert)
(load-file (expand-file-name "rex.el" (file-name-directory load-file-name)))

(defmacro hym/rex-test-with-frame-in-block (block &rest body)
  "Run BODY with the selected frame reporting REX_BLOCK=BLOCK and one window."
  (declare (indent 1) (debug t))
  `(let ((saved-environment (frame-parameter nil 'environment)))
     (unwind-protect
         (progn
           (set-frame-parameter nil 'environment
                                (list (concat "REX_BLOCK=" ,block)))
           (delete-other-windows)
           ,@body)
       (delete-other-windows)
       (set-frame-parameter nil 'environment saved-environment))))

(ert-deftest hym/rex-frame-finds-frame-by-block ()
  (hym/rex-test-with-frame-in-block "block:a"
    (should (eq (hym/rex-frame "block:a") (selected-frame)))
    (should-not (hym/rex-frame "block:b"))))

(ert-deftest hym/rex-windmove-moves-between-windows-then-reports-edge ()
  (hym/rex-test-with-frame-in-block "block:a"
    (let* ((left (selected-window))
           (right (split-window-right)))
      (should (hym/rex-windmove 'right "block:a"))
      (should (eq (frame-selected-window) right))
      (should-not (hym/rex-windmove 'right "block:a"))
      (should (eq (frame-selected-window) right))
      (should (hym/rex-windmove 'left "block:a"))
      (should (eq (frame-selected-window) left)))))

(ert-deftest hym/rex-windmove-maps-vertical-directions ()
  (hym/rex-test-with-frame-in-block "block:a"
    (let* ((top (selected-window))
           (bottom (split-window-below)))
      (should (hym/rex-windmove 'down "block:a"))
      (should (eq (frame-selected-window) bottom))
      (should (hym/rex-windmove 'up "block:a"))
      (should (eq (frame-selected-window) top)))))

(ert-deftest hym/rex-windmove-ignores-unknown-blocks ()
  (hym/rex-test-with-frame-in-block "block:a"
    (split-window-right)
    (should-not (hym/rex-windmove 'right "block:b"))))
