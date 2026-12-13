;;; kei-tramp-shell.el --- Remote asynchronous login shells -*- lexical-binding: t; -*-

;;; Commentary:
;; Run user commands with the remote login shell without changing Tramp's
;; POSIX transport shell or assuming a remote startup file location.

;;; Code:

(defun kei-tramp-shell--async-command (original command &rest arguments)
  "Call ORIGINAL with COMMAND using the remote login shell.
ARGUMENTS are passed through unchanged.  Local commands are unaffected.
The remote shell must support -l, -i and -c (for example bash, zsh or fish)."
  (apply original
         (if (file-remote-p default-directory)
             (concat "exec \"${SHELL:-/bin/sh}\" -l -i -c "
                     (shell-quote-argument command t))
           command)
         arguments))

(advice-add 'async-shell-command :around #'kei-tramp-shell--async-command)

(provide 'kei-tramp-shell)
;;; kei-tramp-shell.el ends here
