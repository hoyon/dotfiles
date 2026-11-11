;; -*- lexical-binding: t -*-

;; Rex doesn't advertise OSC 52 in its device attributes, so `check' never
;; enables clipboard writes there; listing the capabilities skips the probe.
(setq xterm-extra-capabilities '(reportBackground setSelection)
      xterm-update-cursor 'type)

;; Terminal frames otherwise get no `cursor-type' parameter, so Evil's default
;; cursor falls back to the terminal's own shape rather than a box.
(add-to-list 'default-frame-alist '(cursor-type . box))

(defun hym/tty-setup-xterm-frame ()
  "Set up the xterm-compatible terminal of the selected frame.
Emacs only turns on mouse tracking by itself for terminals it has vetted,
which excludes Rex."
  (xterm-mouse-mode 1)
  (set-frame-parameter nil 'menu-bar-lines 0))

(add-hook 'terminal-init-xterm-hook #'hym/tty-setup-xterm-frame)
