#!/usr/bin/env bash
set -euo pipefail

test_root=$(git rev-parse --show-toplevel)
export DOTFILES_TEST_ROOT="$test_root"

# *-tests.el をすべて読み込み、ファイル名から -tests.el を除いた接頭辞を
# 持つテストだけを走らせる。稼働中の Emacs に定義済みの他のテストは除く。
emacsclient --eval "$(cat <<'ELISP'
(progn
  (require 'subr-x)
  (require 'ert)
  (let* ((files (directory-files-recursively
                 (expand-file-name "home-manager/emacs/"
                                   (getenv "DOTFILES_TEST_ROOT"))
                 "-tests\\.el\\'"))
         (load-path (append (delete-dups (mapcar #'file-name-directory files))
                            load-path))
         (prefixes (mapcar (lambda (file)
                             (concat (string-remove-suffix
                                      "-tests.el" (file-name-nondirectory file))
                                     "-"))
                           files)))
    (dolist (file files)
      (load file nil t))
    ;; 現在のウィンドウを使うテストと外部プロセスを使う rsync テストは
    ;; 一括実行から除外し、必要時に個別実行する。
    (let ((stats (ert-run-tests-batch
                  `(and ,(concat "^" (regexp-opt prefixes))
                        (not (member
                              marimo-renderer-new-session-resolves-display-window
                              marimo-renderer-claim-window-keeps-overlay-in-one-window
                              marimo-renderer-integration-tables-plots-and-ui-roundtrip
                              agent-shell-provider-usage-click-acts-on-the-clicked-window))
                        (not "^rsync-mode-")))))
      (when (> (ert-stats-completed-unexpected stats) 0)
        (error "Emacs Lisp tests failed"))
      (ert-stats-total stats))))
ELISP
)"
