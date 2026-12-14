;;; ghostel-tests.el --- Tests for Ghostel configuration -*- lexical-binding: t; -*-

(require 'ert)
(require 'org)
(require 'ghostel)

(with-temp-buffer
  (insert-file-contents
   (expand-file-name "../init.org"
                     (file-name-directory
                      (or load-file-name buffer-file-name))))
  (delay-mode-hooks (org-mode))
  (goto-char (point-min))
  (while (re-search-forward "^[ \t]*#\\+begin_src emacs-lisp" nil t)
    (let ((body (org-element-property :value (org-element-at-point))))
      (when (string-match-p "(with-eval-after-load 'ghostel" body)
        (eval (car (read-from-string (concat "(progn\n" body "\n)"))) t)))))

(ert-deftest ghostel-c-t-remains-other-window-in-input-modes ()
  "C-t falls through to the global window command in both input modes."
  (should (member "C-t" ghostel-keymap-exceptions))
  (dolist (map (list ghostel-semi-char-mode-map ghostel-char-mode-map))
    (should-not (lookup-key map (kbd "C-t")))
    (with-temp-buffer
      (use-local-map map)
      (should (eq (key-binding (kbd "C-t")) #'other-window)))))

(ert-deftest ghostel-c-c-bracket-toggles-copy-mode ()
  "C-c [ enters copy mode from semi-char mode and leaves it from copy mode."
  (dolist (map (list ghostel-semi-char-mode-map ghostel-readonly-mode-map))
    (with-temp-buffer
      (use-local-map map)
      (should (eq (key-binding (kbd "C-c [")) #'ghostel-copy-mode)))))

(ert-deftest ghostel-q-exits-copy-mode-without-fast-exit ()
  "q leaves copy mode even when fast exit is turned off."
  (with-temp-buffer
    (use-local-map ghostel-readonly-mode-map)
    (should (eq (key-binding (kbd "q")) #'ghostel-readonly-exit))))

(provide 'ghostel-tests)
;;; ghostel-tests.el ends here
