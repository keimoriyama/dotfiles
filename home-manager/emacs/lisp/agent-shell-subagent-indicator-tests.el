;;; agent-shell-subagent-indicator-tests.el --- Tests for subagent counts -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(require 'ert)

(defconst my-agent-shell-subagent-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(load (expand-file-name "agent-shell-subagent-indicator.el"
                        my-agent-shell-subagent-test--directory)
      nil t)

(defconst my-agent-shell-subagent-test--completed-tool-calls
  '(("tool-1" . ((:title . "subagent")
                 (:status . "completed")
                 (:description . "Inspect the implementation")
                 (:content . [])
                 (:raw-input . ((agent . "general")
                                (description . "Inspect the implementation")
                                (prompt . "Inspect the implementation")))))))

(defconst my-agent-shell-subagent-test--running-tool-calls
  '(("tool-1" . ((:title . "subagent")
                 (:status . "running")
                 (:description . "Inspect the implementation")
                 (:content . [])
                 (:raw-input . ((agent . "general")
                                (description . "Inspect the implementation")
                                (prompt . "Inspect the implementation")))))))

(defconst my-agent-shell-subagent-test--jobs-json
  (concat
   "{\"data\":["
   "{\"id\":\"ses_child_running\",\"kind\":\"subagent\","
   "\"status\":\"running\",\"sessionID\":\"ses_parent\","
   "\"childSessionID\":\"ses_child_running\",\"agent\":\"general\","
   "\"title\":\"Current child\",\"description\":\"Current child\","
   "\"time\":{\"created\":1}},"
   "{\"id\":\"ses_child_completed\",\"kind\":\"subagent\","
   "\"status\":\"completed\",\"sessionID\":\"ses_parent\","
   "\"childSessionID\":\"ses_child_completed\",\"agent\":\"general\","
   "\"title\":\"Completed child\",\"description\":\"Completed child\","
   "\"time\":{\"created\":2}},"
   "{\"id\":\"job_shell\",\"kind\":\"shell\","
   "\"status\":\"running\",\"sessionID\":\"ses_parent\","
   "\"title\":\"Shell\",\"description\":\"Shell\","
   "\"time\":{\"created\":3}},"
   "{\"id\":\"ses_child_other\",\"kind\":\"subagent\","
   "\"status\":\"running\",\"sessionID\":\"ses_other\","
   "\"childSessionID\":\"ses_child_other\",\"agent\":\"general\","
   "\"title\":\"Other child\",\"description\":\"Other child\","
   "\"time\":{\"created\":4}}"
   "]}"))

(ert-deftest my-agent-shell-subagent-running-count-ignores-background-launch ()
  "A completed background launch is not a running tool call."
  (should (= 0 (my-agent-shell-subagent-running-count
                my-agent-shell-subagent-test--completed-tool-calls))))

(ert-deftest my-agent-shell-subagent-job-count-selects-only-running-children ()
  "Only running subagent jobs owned by the requested parent are counted."
  (should (= 1 (my-agent-shell-subagent--job-count-from-json
                my-agent-shell-subagent-test--jobs-json "ses_parent"))))

(ert-deftest my-agent-shell-subagent-effective-count-uses-job-after-launch ()
  "A running job counts even after its launching tool call has completed."
  (should (= 1 (my-agent-shell-subagent--effective-running-count
                my-agent-shell-subagent-test--completed-tool-calls
                my-agent-shell-subagent-test--jobs-json "ses_parent"))))

(ert-deftest my-agent-shell-subagent-effective-count-falls-back-without-json ()
  "An absent API response retains the existing tool-call behavior."
  (should (= 0 (my-agent-shell-subagent--effective-running-count
                my-agent-shell-subagent-test--completed-tool-calls
                nil "ses_parent"))))

(ert-deftest my-agent-shell-subagent-effective-count-falls-back-on-invalid-json ()
  "Malformed API output retains a genuinely running tool call."
  (should (= 1 (my-agent-shell-subagent--effective-running-count
                my-agent-shell-subagent-test--running-tool-calls
                "not json" "ses_parent"))))

(ert-deftest my-agent-shell-subagent-effective-count-keeps-valid-zero ()
  "A valid zero-job result overrides a stale running tool-call status."
  (should (= 0 (my-agent-shell-subagent--effective-running-count
                my-agent-shell-subagent-test--running-tool-calls
                "{\"data\":[]}" "ses_parent"))))

(provide 'agent-shell-subagent-indicator-tests)
;;; agent-shell-subagent-indicator-tests.el ends here
