;; -*- lexical-binding: t -*-

(defcustom hym/rex-program
  (or (executable-find "rex")
      (let ((bundled (expand-file-name
                      "~/Library/Application Support/com.superlogical.rex/RexServer/Versions/Current/Rex Server.app/Contents/MacOS/rex")))
        (and (file-executable-p bundled) bundled))
      "rex")
  "The rex command.
On macOS, Rex only puts it on PATH inside its own terminals, so fall back
to the copy in the app bundle."
  :type 'file :group 'convenience)

(defun hym/rex-call (&rest args)
  "Run rex with ARGS and return its JSON output as a plist, or nil if empty.
Never starts a Rex server: a missing one is reported as an error instead."
  (with-temp-buffer
    (let ((status (apply #'call-process hym/rex-program nil t nil
                         "--autostart=false" args)))
      (unless (eql status 0)
        (user-error "rex %s failed: %s" (car args) (string-trim (buffer-string))))
      (goto-char (point-min))
      (unless (string-blank-p (buffer-string))
        (json-parse-buffer :object-type 'plist :array-type 'list
                           :null-object nil)))))

(defun hym/rex-frame (block)
  "Return the terminal frame running in the Rex pane BLOCK, or nil.
Rex gives each pane's shell its block id as REX_BLOCK, and emacsclient
carries that environment over to the frame it opens."
  (seq-find (lambda (frame) (equal (getenv "REX_BLOCK" frame) block))
            (frame-list)))

(defun hym/rex-windmove (direction block)
  "Select the window in DIRECTION within the frame in Rex pane BLOCK.
DIRECTION is one of `left', `right', `up' or `down'. Return non-nil when
a window was selected; Rex moves to the neighbouring pane otherwise, so
one set of keys walks Emacs windows first and Rex panes after."
  (when-let* ((frame (hym/rex-frame block))
              (window (with-selected-frame frame
                        (window-in-direction
                         (pcase direction ('up 'above) ('down 'below) (_ direction))))))
    (with-selected-frame frame
      (select-window window))
    t))
