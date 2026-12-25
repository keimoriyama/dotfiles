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

(defun my-agent-shell-subagent-test--state (identifier parent-id tool-calls)
  "Build an agent-shell state fixture with IDENTIFIER, PARENT-ID, TOOL-CALLS."
  (list (cons :agent-config (list (cons :identifier identifier)))
        (cons :session (list (cons :id parent-id)))
        (cons :tool-calls tool-calls)))

(ert-deftest my-agent-shell-subagent-busy-frame-uses-cached-opencode-jobs ()
  "The busy frame uses a valid OpenCode job result after tool completion."
  (with-temp-buffer
    (setq-local my-agent-shell-subagent--job-count 1)
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda ()
                 (my-agent-shell-subagent-test--state
                  'opencode "ses_parent"
                  my-agent-shell-subagent-test--completed-tool-calls)))
              ((symbol-function 'my-agent-shell-subagent--start-job-request)
               (lambda (_parent-id) nil)))
      (should (equal "Subagents: 1" (my-agent-shell-subagent-busy-frames))))))

(ert-deftest my-agent-shell-subagent-busy-frame-keeps-valid-api-zero ()
  "A valid zero-job result suppresses a stale running tool call."
  (with-temp-buffer
    (setq-local my-agent-shell-subagent--job-count 0)
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda ()
                 (my-agent-shell-subagent-test--state
                  'opencode "ses_parent"
                  my-agent-shell-subagent-test--running-tool-calls)))
              ((symbol-function 'my-agent-shell-subagent--start-job-request)
               (lambda (_parent-id) nil)))
      (should (eq 'wide (my-agent-shell-subagent-busy-frames))))))

(ert-deftest my-agent-shell-subagent-busy-frame-preserves-other-agents ()
  "Non-OpenCode agents keep the existing tool-call behavior."
  (with-temp-buffer
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda ()
                 (my-agent-shell-subagent-test--state
                  'claude-code "ses_parent"
                  my-agent-shell-subagent-test--running-tool-calls))))
      (should (equal "Subagents: 1" (my-agent-shell-subagent-busy-frames))))))

(ert-deftest my-agent-shell-subagent-store-job-result-stores-count ()
  "A successful response stores its parsed count in the current buffer."
  (with-temp-buffer
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda ()
                 (my-agent-shell-subagent-test--state
                  'opencode "ses_parent" nil))))
      (my-agent-shell-subagent--store-job-result
       my-agent-shell-subagent-test--jobs-json 0 "ses_parent"))
    (should (= 1 my-agent-shell-subagent--job-count))))

(ert-deftest my-agent-shell-subagent-store-job-result-ignores-stale-parent ()
  "A response for a previous parent leaves the current count unchanged."
  (with-temp-buffer
    (setq-local my-agent-shell-subagent--job-count 4)
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda ()
                 (my-agent-shell-subagent-test--state
                  'opencode "ses_new_parent" nil))))
      (my-agent-shell-subagent--store-job-result
       my-agent-shell-subagent-test--jobs-json 0 "ses_old_parent"))
    (should (= 4 my-agent-shell-subagent--job-count))))

(ert-deftest my-agent-shell-subagent-store-job-result-clears-on-nonzero-exit ()
  "A failed request clears the cached count and enables fallback."
  (with-temp-buffer
    (setq-local my-agent-shell-subagent--job-count 4)
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda ()
                 (my-agent-shell-subagent-test--state
                  'opencode "ses_parent" nil))))
      (my-agent-shell-subagent--store-job-result
       my-agent-shell-subagent-test--jobs-json 1 "ses_parent"))
    (should-not my-agent-shell-subagent--job-count)))

(ert-deftest my-agent-shell-subagent-store-job-result-clears-on-invalid-json ()
  "Malformed successful output clears the cached count and enables fallback."
  (with-temp-buffer
    (setq-local my-agent-shell-subagent--job-count 4)
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda ()
                 (my-agent-shell-subagent-test--state
                  'opencode "ses_parent" nil))))
      (my-agent-shell-subagent--store-job-result
       "not json" 0 "ses_parent"))
    (should-not my-agent-shell-subagent--job-count)))

(ert-deftest my-agent-shell-subagent-poll-due-respects-interval-and-live-process ()
  "Polling waits two seconds and never overlaps a live request."
  (let ((process (make-pipe-process :name " *subagent-poll-test*" :noquery t)))
    (unwind-protect
        (progn
          (should (my-agent-shell-subagent--poll-due-p nil nil 10.0))
          (should-not (my-agent-shell-subagent--poll-due-p 9.0 nil 10.0))
          (should-not (my-agent-shell-subagent--poll-due-p 9.0 process 10.0))
          (should-not (my-agent-shell-subagent--poll-due-p 8.0 process 10.0))
          (should (my-agent-shell-subagent--poll-due-p 8.0 nil 10.0)))
      (when (process-live-p process)
        (delete-process process)))))

(ert-deftest my-agent-shell-subagent-remote-buffer-does-not-start-process ()
  "A remote buffer does not launch an unintended local API process."
  (let (started)
    (with-temp-buffer
      (setq-local default-directory "/ssh:example.invalid:/tmp/")
      (cl-letf (((symbol-function 'make-process)
                 (lambda (&rest _args)
                   (setq started t)
                   (error "Unexpected process"))))
        (my-agent-shell-subagent--start-job-request "ses_parent")))
    (should-not started)))

(ert-deftest my-agent-shell-subagent-kill-buffer-cleans-request-resources ()
  "Killing a shell stops its pending request and removes its output buffer."
  (let ((shell (generate-new-buffer " *subagent-shell-test*"))
        (output (generate-new-buffer " *subagent-output-test*"))
        (process (make-pipe-process :name " *subagent-request-test*" :noquery t)))
    (unwind-protect
        (progn
          (with-current-buffer shell
            (my-agent-shell-subagent--track-request process output))
          (kill-buffer shell)
          (should-not (process-live-p process))
          (should-not (buffer-live-p output)))
      (when (buffer-live-p shell)
        (kill-buffer shell))
      (when (buffer-live-p output)
        (kill-buffer output))
      (when (process-live-p process)
        (delete-process process)))))

(provide 'agent-shell-subagent-indicator-tests)
;;; agent-shell-subagent-indicator-tests.el ends here
