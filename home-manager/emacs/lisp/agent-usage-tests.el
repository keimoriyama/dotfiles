;;; agent-usage-tests.el --- Tests for agent usage display -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(require 'ert)

(let ((directory (file-name-directory (or load-file-name buffer-file-name))))
  (dolist (file '("agent-usage-format.el" "claude-usage.el"
                  "agent-usage-dashboard.el"))
    (load (expand-file-name file directory) nil t)))

(ert-deftest agent-usage-test-dashboard-shows-expired-window-as-reset ()
  (should (equal (substring-no-properties
                  (agent-usage-dashboard--format-window
                   '(:label "5h" :used 100 :reset 1000) 1000))
                 "5h リセット済み")))

(ert-deftest agent-usage-test-dashboard-keeps-window-before-reset ()
  (should (equal (substring-no-properties
                  (agent-usage-dashboard--format-window
                   '(:label "5h" :used 90 :reset 1030) 1000))
                 "5h 残り 10% (now)")))

(ert-deftest agent-usage-test-mode-line-hides-expired-share ()
  (should (equal (substring-no-properties
                  (agent-usage-format-windows
                   '((:label "5h" :used 100 :reset 1000)
                     (:label "7d" :used 16 :reset 4600000))
                   1000000))
                 " [5h --%↻reset · 7d 16%↻41d16h]")))

(ert-deftest agent-usage-test-expiry-accepts-milliseconds ()
  (should (equal (substring-no-properties
                  (agent-usage-dashboard--format-window
                   '(:label "5h" :used 40 :reset 1798620128000) 1798620129))
                 "5h リセット済み")))

(ert-deftest agent-usage-test-claude-zero-without-reset-is-unknown ()
  (let ((windows (claude-usage-windows
                  '(:five-hour 0 :five-hour-reset :null
                    :seven-day 1 :seven-day-reset 2000))))
    (should-not (plist-get (car windows) :used))
    (should (equal (plist-get (cadr windows) :used) 1))))

(ert-deftest agent-usage-test-claude-zero-with-reset-is-kept ()
  (should (equal (plist-get (car (claude-usage-windows
                                  '(:five-hour 0 :five-hour-reset 2000
                                    :seven-day 1 :seven-day-reset 2000)))
                            :used)
                 0)))

(provide 'agent-usage-tests)
;;; agent-usage-tests.el ends here
