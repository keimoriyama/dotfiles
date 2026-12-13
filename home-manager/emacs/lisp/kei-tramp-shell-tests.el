;;; kei-tramp-shell-tests.el --- Remote shell tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'kei-tramp-shell)

(ert-deftest kei-tramp-shell-local-command-is-unchanged ()
  (let ((default-directory temporary-file-directory))
    (should (equal (kei-tramp-shell--async-command
                    #'list "printf '%s' \"$HOME\"" 'output 'errors)
                   '("printf '%s' \"$HOME\"" output errors)))))

(ert-deftest kei-tramp-shell-remote-command-preserves-arguments ()
  (let ((default-directory "/ssh:example:/work/"))
    (should (equal (cdr (kei-tramp-shell--async-command
                        #'list "true" 'output 'errors))
                   '(output errors)))))

(ert-deftest kei-tramp-shell-advises-async-command-only ()
  (let ((default-directory "/ssh:example:/work/"))
    (cl-letf (((symbol-function 'shell-command) #'list))
      (should (equal (async-shell-command "echo hello" 'output 'errors)
                     (list (concat (kei-tramp-shell--async-command
                                    #'identity "echo hello") " &")
                           'output 'errors)))
      (should (equal (shell-command "echo hello") '("echo hello"))))))

(ert-deftest kei-tramp-shell-loads-login-and-interactive-startup-files ()
  (dolist (name '("bash" "zsh"))
    (when-let* ((shell (executable-find name)))
      (let ((directory (make-temp-file "kei-tramp-startup-" t)))
        (unwind-protect
            (progn
              (dolist (file '(".bash_profile" ".zprofile"))
                (with-temp-file (expand-file-name file directory)
                  (insert "export KEI_TEST_LOGIN=login\n")
                  (when (equal file ".bash_profile")
                    (insert ". \"$HOME/.bashrc\"\n"))))
              (dolist (file '(".bashrc" ".zshrc"))
                (with-temp-file (expand-file-name file directory)
                  (insert "export KEI_TEST_INTERACTIVE=interactive\n")))
              (let* ((default-directory "/ssh:example:/work/")
                     (wrapped (kei-tramp-shell--async-command
                               #'identity
                               "printf '%s:%s' \"$KEI_TEST_LOGIN\" \"$KEI_TEST_INTERACTIVE\""))
                     (process-environment
                      (list (concat "HOME=" directory) (concat "SHELL=" shell)
                            (concat "ZDOTDIR=" directory) "PATH=/usr/bin:/bin")))
                (with-temp-buffer
                  (let ((default-directory directory))
                    (should (= 0 (call-process "/bin/sh" nil (list t nil) nil
                                               "-c" wrapped))))
                  (should (equal (buffer-string) "login:interactive")))))
          (dolist (file (directory-files directory t "^[^.].*\\|^\\.[^.].*"))
            (delete-file file))
          (delete-directory directory))))))

(ert-deftest kei-tramp-shell-expands-shell-remotely-and-preserves-command ()
  ;; A fake login shell records argv so startup files cannot affect this test.
  (let* ((directory (make-temp-file "kei-tramp-shell-" t))
         (shell (expand-file-name "login shell" directory))
         (command "printf '%s\\n' \"$HOME\"; echo 'a&b'\nexit 7")
         (process-environment (copy-sequence process-environment)))
    (unwind-protect
        (progn
          (with-temp-file shell
            (insert "#!/bin/sh\nprintf '%s\\n' \"$@\"\n"))
          (set-file-modes shell #o700)
          (setenv "SHELL" shell)
          (let* ((default-directory "/ssh:example:/work/")
                 (wrapped (kei-tramp-shell--async-command #'identity command)))
            (with-temp-buffer
              (let ((default-directory temporary-file-directory))
                (should (= 0 (call-process "/bin/sh" nil t nil "-c" wrapped))))
              (should (equal (buffer-string) (concat "-l\n-i\n-c\n" command "\n"))))))
      (delete-file shell)
      (delete-directory directory))))

(ert-deftest kei-tramp-shell-missing-shell-falls-back-to-sh ()
  (let* ((default-directory "/ssh:example:/work/")
         (wrapped (kei-tramp-shell--async-command #'identity "exit 7"))
         (process-environment (copy-sequence process-environment)))
    (setenv "SHELL" nil)
    (with-temp-buffer
      (let ((default-directory temporary-file-directory))
        (should (= 7 (call-process "/bin/sh" nil t nil "-c" wrapped)))))))

(provide 'kei-tramp-shell-tests)
;;; kei-tramp-shell-tests.el ends here
