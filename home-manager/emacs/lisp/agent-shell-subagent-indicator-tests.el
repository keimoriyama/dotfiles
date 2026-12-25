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

(ert-deftest my-agent-shell-subagent-effective-count-falls-back-on-invalid-shape ()
  "JSON without a valid data array is not an authoritative zero count."
  (dolist (json-text '("{}" "[]" "{\"error\":{}}" "{\"data\":{}}"))
    (should (= 1 (my-agent-shell-subagent--effective-running-count
                  my-agent-shell-subagent-test--running-tool-calls
                  json-text "ses_parent")))))

(defun my-agent-shell-subagent-test--state (identifier parent-id tool-calls)
  "Build an agent-shell state fixture with IDENTIFIER, PARENT-ID, TOOL-CALLS."
  (list (cons :agent-config (list (cons :identifier identifier)))
        (cons :session (list (cons :id parent-id)))
        (cons :tool-calls tool-calls)))

(ert-deftest my-agent-shell-subagent-busy-frame-uses-cached-opencode-jobs ()
  "The busy frame uses a valid OpenCode job result after tool completion."
  (with-temp-buffer
    (setq-local my-agent-shell-subagent--job-count 1)
    (setq-local my-agent-shell-subagent--job-owner "ses_parent")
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
    (setq-local my-agent-shell-subagent--job-owner "ses_parent")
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

(ert-deftest my-agent-shell-subagent-busy-frame-ignores-previous-parent-cache ()
  "A cached count is used only by the parent session that produced it."
  (with-temp-buffer
    (setq-local my-agent-shell-subagent--job-count 4)
    (setq-local my-agent-shell-subagent--job-owner "ses_old_parent")
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda ()
                 (my-agent-shell-subagent-test--state
                  'opencode "ses_new_parent"
                  my-agent-shell-subagent-test--completed-tool-calls)))
              ((symbol-function 'my-agent-shell-subagent--start-job-request)
               (lambda (_parent-id) nil)))
      (should (eq 'wide (my-agent-shell-subagent-busy-frames)))
      (should-not my-agent-shell-subagent--job-count)
      (should-not my-agent-shell-subagent--job-owner))))

(ert-deftest my-agent-shell-subagent-store-job-result-records-owner ()
  "A successful response stores the parent session that owns its count."
  (with-temp-buffer
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda ()
                 (my-agent-shell-subagent-test--state
                  'opencode "ses_parent" nil))))
      (my-agent-shell-subagent--store-job-result
       my-agent-shell-subagent-test--jobs-json 0 "ses_parent"))
    (should (= 1 my-agent-shell-subagent--job-count))
    (should (equal "ses_parent" my-agent-shell-subagent--job-owner))))

(ert-deftest my-agent-shell-subagent-missing-executable-clears-cache ()
  "If OpenCode cannot be found, a stale API count is not reused."
  (with-temp-buffer
    (setq-local my-agent-shell-subagent--job-count 1)
    (setq-local my-agent-shell-subagent--job-owner "ses_parent")
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda ()
                 (my-agent-shell-subagent-test--state
                  'opencode "ses_parent"
                  my-agent-shell-subagent-test--completed-tool-calls)))
              ((symbol-function 'executable-find)
               (lambda (_name) nil)))
      (should (eq 'wide (my-agent-shell-subagent-busy-frames)))
      (should-not my-agent-shell-subagent--job-count))))

(ert-deftest my-agent-shell-subagent-launch-error-clears-cache-and-output ()
  "A process launch error clears stale results and temporary output."
  (let ((real-generate-buffer (symbol-function 'generate-new-buffer))
        generated-buffers)
    (with-temp-buffer
      (setq-local my-agent-shell-subagent--job-count 1)
      (setq-local my-agent-shell-subagent--job-owner "ses_parent")
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda ()
                   (my-agent-shell-subagent-test--state
                    'opencode "ses_parent"
                    my-agent-shell-subagent-test--completed-tool-calls)))
                ((symbol-function 'executable-find)
                 (lambda (_name) "/usr/bin/opencode"))
                ((symbol-function 'generate-new-buffer)
                 (lambda (name)
                   (let ((buffer (funcall real-generate-buffer name)))
                     (push buffer generated-buffers)
                     buffer)))
                ((symbol-function 'make-process)
                 (lambda (&rest _args) (error "Launch failed"))))
        (should (eq 'wide (my-agent-shell-subagent-busy-frames)))
        (should-not my-agent-shell-subagent--job-count)))
    (dolist (buffer generated-buffers)
      (should-not (buffer-live-p buffer)))))

(ert-deftest my-agent-shell-subagent-init-error-cleans-created-process ()
  "An initialization error after process creation releases every resource."
  (let ((process (make-pipe-process :name " *subagent-launch-test*" :noquery t)))
    (unwind-protect
        (with-temp-buffer
          (setq-local my-agent-shell-subagent--job-count 1)
          (setq-local my-agent-shell-subagent--job-owner "ses_parent")
          (cl-letf (((symbol-function 'agent-shell--state)
                     (lambda ()
                       (my-agent-shell-subagent-test--state
                        'opencode "ses_parent"
                        my-agent-shell-subagent-test--completed-tool-calls)))
                    ((symbol-function 'executable-find)
                     (lambda (_name) "/usr/bin/opencode"))
                    ((symbol-function 'make-process)
                     (lambda (&rest _args) process))
                    ((symbol-function 'my-agent-shell-subagent--track-request)
                     (lambda (&rest _args) (error "Initialization failed"))))
            (should (eq 'wide (my-agent-shell-subagent-busy-frames)))
            (should-not my-agent-shell-subagent--job-count)
            (should-not (process-live-p process))))
      (when (process-live-p process)
        (delete-process process)))))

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
    (setq-local my-agent-shell-subagent--job-owner "ses_parent")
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
    (setq-local my-agent-shell-subagent--job-owner "ses_parent")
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
    (setq-local my-agent-shell-subagent--job-owner "ses_parent")
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda ()
                 (my-agent-shell-subagent-test--state
                  'opencode "ses_parent" nil))))
      (my-agent-shell-subagent--store-job-result
       "not json" 0 "ses_parent"))
    (should-not my-agent-shell-subagent--job-count)))

(ert-deftest my-agent-shell-subagent-timeout-cleans-falls-back-and-retries ()
  "A timed-out request is cleaned up and polling later resumes."
  (let ((now 11.0)
        attempted-at)
    (with-temp-buffer
      (let ((process (make-pipe-process :name " *subagent-timeout-test*" :noquery t))
            (output (generate-new-buffer " *subagent-timeout-output*")))
        (setq-local my-agent-shell-subagent--job-count 1)
        (setq-local my-agent-shell-subagent--job-owner "ses_parent")
        (setq-local my-agent-shell-subagent--last-job-request 1.0)
        (my-agent-shell-subagent--track-request process output)
        (cl-letf (((symbol-function 'agent-shell--state)
                   (lambda ()
                     (my-agent-shell-subagent-test--state
                      'opencode "ses_parent"
                      my-agent-shell-subagent-test--completed-tool-calls)))
                  ((symbol-function 'float-time)
                   (lambda () now))
                  ((symbol-function 'executable-find)
                   (lambda (_name)
                     (when (>= now 13.0) "/usr/bin/opencode")))
                  ((symbol-function 'make-process)
                   (lambda (&rest _args)
                     (setq attempted-at now)
                     (error "Simulated launch failure"))))
          (should (eq 'wide (my-agent-shell-subagent-busy-frames)))
          (should-not my-agent-shell-subagent--job-count)
          (should-not (process-live-p process))
          (should-not (buffer-live-p output))
          (setq now 12.0)
          (my-agent-shell-subagent-busy-frames)
          (should-not attempted-at)
          (setq now 13.0)
          (my-agent-shell-subagent-busy-frames)
          (should (= 13.0 attempted-at)))))))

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

(ert-deftest my-agent-shell-subagent-sentinel-preserves-newer-request ()
  "An old sentinel neither updates the cache nor untracks a newer request."
  (let ((old-process (make-pipe-process :name " *subagent-old-request*" :noquery t))
        (new-process (make-pipe-process :name " *subagent-new-request*" :noquery t))
        (old-output (generate-new-buffer " *subagent-old-output*"))
        (new-output (generate-new-buffer " *subagent-new-output*")))
    (unwind-protect
        (with-temp-buffer
          (setq-local my-agent-shell-subagent--job-count 7)
          (setq-local my-agent-shell-subagent--job-owner "ses_parent")
          (my-agent-shell-subagent--track-request old-process old-output)
          (process-put old-process 'my-agent-shell-subagent-parent "ses_parent")
          (my-agent-shell-subagent--track-request new-process new-output)
          (process-put new-process 'my-agent-shell-subagent-parent "ses_parent")
          (let ((real-process-status (symbol-function 'process-status)))
            (cl-letf (((symbol-function 'agent-shell--state)
                       (lambda ()
                         (my-agent-shell-subagent-test--state
                          'opencode "ses_parent" nil)))
                      ((symbol-function 'process-status)
                       (lambda (process)
                         (if (eq process old-process)
                             'exit
                           (funcall real-process-status process))))
                      ((symbol-function 'process-exit-status)
                       (lambda (_process) 0)))
              (my-agent-shell-subagent--job-process-sentinel old-process "finished")))
          (should (eq new-process my-agent-shell-subagent--job-process))
          (should (eq new-output my-agent-shell-subagent--job-output-buffer))
          (should (= 7 my-agent-shell-subagent--job-count))
          (should-not (buffer-live-p old-output))
          (should (buffer-live-p new-output)))
      (when (buffer-live-p old-output) (kill-buffer old-output))
      (when (buffer-live-p new-output) (kill-buffer new-output))
      (when (process-live-p old-process) (delete-process old-process))
      (when (process-live-p new-process) (delete-process new-process)))))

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

(ert-deftest my-agent-shell-subagent-idle-display-shows-running-cache ()
  "An idle parent still shows its running subagent count."
  (with-temp-buffer
    (setq-local my-agent-shell-subagent--job-count 1)
    (setq-local my-agent-shell-subagent--job-owner "ses_parent")
    (let ((agent-shell-show-busy-indicator t))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda ()
                   (my-agent-shell-subagent-test--state
                    'opencode "ses_parent" nil))))
        (should (equal " Subagents: 1"
                       (my-agent-shell-subagent--busy-frame-around
                        (lambda () nil))))))))

(ert-deftest my-agent-shell-subagent-idle-display-preserves-standard-frame ()
  "The native busy animation takes precedence over the idle count."
  (with-temp-buffer
    (setq-local my-agent-shell-subagent--job-count 1)
    (setq-local my-agent-shell-subagent--job-owner " Parent")
    (should (equal "native" (my-agent-shell-subagent--busy-frame-around
                             (lambda () "native"))))))

(ert-deftest my-agent-shell-subagent-idle-display-hides-zero-and-disabled-count ()
  "No idle count appears for a valid zero or a disabled busy indicator."
  (with-temp-buffer
    (let ((agent-shell-show-busy-indicator t))
      (setq-local my-agent-shell-subagent--job-count 0)
      (setq-local my-agent-shell-subagent--job-owner "ses_parent")
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda ()
                   (my-agent-shell-subagent-test--state
                    'opencode "ses_parent" nil))))
        (should-not (my-agent-shell-subagent--busy-frame-around
                     (lambda () nil)))
        (setq-local my-agent-shell-subagent--job-count 1)
        (let ((agent-shell-show-busy-indicator nil))
          (should-not (my-agent-shell-subagent--busy-frame-around
                       (lambda () nil))))))))

(ert-deftest my-agent-shell-subagent-store-result-refreshes-idle-display ()
  "A job response refreshes the display even without a parent heartbeat."
  (with-temp-buffer
    (let (redraw-count)
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda ()
                   (my-agent-shell-subagent-test--state
                    'opencode "ses_parent" nil)))
                ((symbol-function 'my-agent-shell-subagent--redraw)
                 (lambda () (setq redraw-count (1+ (or redraw-count 0))))))
        (my-agent-shell-subagent--store-job-result
         "{\"data\":[]}" 0 "ses_parent")
        (should (= 1 redraw-count))))))

(ert-deftest my-agent-shell-subagent-monitor-tick-polls-ready-parent ()
  "Continued monitoring polls and redraws while the parent is ready."
  (with-temp-buffer
    (let ((monitor-timer (run-at-time 3600 nil #'ignore))
          requested-parent
          redraw-count)
      (setq-local my-agent-shell-subagent--monitor-timer monitor-timer)
      (setq-local my-agent-shell-subagent--job-count 1)
      (setq-local my-agent-shell-subagent--job-owner "ses_parent")
      (setq-local my-agent-shell-subagent--watch-until 20.0)
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell--state)
                     (lambda ()
                       (my-agent-shell-subagent-test--state
                        'opencode "ses_parent" nil)))
                    ((symbol-function 'float-time) (lambda () 10.0))
                    ((symbol-function 'my-agent-shell-subagent--start-job-request)
                     (lambda (parent) (setq requested-parent parent)))
                    ((symbol-function 'my-agent-shell-subagent--redraw)
                     (lambda () (setq redraw-count (1+ (or redraw-count 0))))))
            (my-agent-shell-subagent--monitor-tick)
            (should (equal "ses_parent" requested-parent))
            (should (= 1 redraw-count))
            (should (timerp my-agent-shell-subagent--monitor-timer)))
        (cancel-timer monitor-timer)))))

(ert-deftest my-agent-shell-subagent-monitor-stops-after-finished-job ()
  "A zero count stops the idle timer after its observation window."
  (with-temp-buffer
    (let ((monitor-timer (run-at-time 3600 nil #'ignore)))
      (setq-local my-agent-shell-subagent--monitor-timer monitor-timer)
      (setq-local my-agent-shell-subagent--job-count 0)
      (setq-local my-agent-shell-subagent--job-owner "ses_parent")
      (setq-local my-agent-shell-subagent--watch-until 1.0)
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell--state)
                     (lambda ()
                       (my-agent-shell-subagent-test--state
                        'opencode "ses_parent" nil)))
                    ((symbol-function 'float-time) (lambda () 10.0))
                    ((symbol-function 'my-agent-shell-subagent--start-job-request)
                     (lambda (_parent) nil))
                    ((symbol-function 'my-agent-shell-subagent--redraw)
                     (lambda () nil)))
            (my-agent-shell-subagent--monitor-tick)
            (should-not my-agent-shell-subagent--monitor-timer))
        (cancel-timer monitor-timer)))))

(ert-deftest my-agent-shell-subagent-monitor-mode-toggles-advice ()
  "The global mode installs and removes the idle display integration."
  (let ((my-agent-shell-subagent-monitor-mode nil))
    (unwind-protect
        (cl-letf (((symbol-function 'my-agent-shell-subagent--setup-buffer)
                   (lambda (_buffer &optional _initial-watch) nil))
                  ((symbol-function 'my-agent-shell-subagent--redraw)
                   (lambda () nil)))
          (my-agent-shell-subagent-monitor-mode 1)
          (should (advice-member-p
                   #'my-agent-shell-subagent--busy-frame-around
                   'agent-shell--busy-indicator-frame))
          (my-agent-shell-subagent-monitor-mode 0)
          (should-not (advice-member-p
                       #'my-agent-shell-subagent--busy-frame-around
                       'agent-shell--busy-indicator-frame)))
      (when my-agent-shell-subagent-monitor-mode
        (my-agent-shell-subagent-monitor-mode 0)))))

(ert-deftest my-agent-shell-subagent-tool-event-starts-monitor ()
  "A subagent tool event starts polling even when its parent later becomes ready."
  (with-temp-buffer
    (let ((my-agent-shell-subagent-monitor-mode t)
          started)
      (cl-letf (((symbol-function 'my-agent-shell-subagent--ensure-monitor)
                 (lambda () (setq started t))))
        (my-agent-shell-subagent--tool-call-updated
         '((:data . ((:tool-call . ((:title . "subagent")
                                    (:status . "completed")))))))
        (should started)))))

(ert-deftest my-agent-shell-subagent-kill-buffer-stops-idle-monitor ()
  "Closing a monitored shell releases its idle timer."
  (let ((shell (generate-new-buffer " *subagent-monitor-cleanup*"))
        timer)
    (unwind-protect
        (with-current-buffer shell
          (cl-letf (((symbol-function 'agent-shell--state)
                     (lambda ()
                       (my-agent-shell-subagent-test--state
                        'opencode "ses_parent" nil)))
                    ((symbol-function 'agent-shell-subscribe-to)
                     (lambda (&rest _args) 'subscription))
                    ((symbol-function 'my-agent-shell-subagent--ensure-monitor)
                     (lambda ()
                       (setq-local my-agent-shell-subagent--monitor-timer
                                   (run-at-time 3600 nil #'ignore))
                       (setq timer my-agent-shell-subagent--monitor-timer))))
            (my-agent-shell-subagent--setup-buffer shell)
            (kill-buffer shell)
            (should-not (memq timer timer-list))))
      (when (buffer-live-p shell)
        (kill-buffer shell))
      (when (timerp timer)
        (cancel-timer timer)))))

(ert-deftest my-agent-shell-subagent-expired-watch-does-not-launch-request ()
  "An expired zero watch stops before it can create another process."
  (let ((process (make-pipe-process :name " *subagent-expired-request*" :noquery t))
        (output (generate-new-buffer " *subagent-expired-output*"))
        attempts)
    (unwind-protect
        (with-temp-buffer
          (let ((monitor-timer (run-at-time 3600 nil #'ignore)))
            (setq-local my-agent-shell-subagent--monitor-timer monitor-timer)
            (setq-local my-agent-shell-subagent--job-count 0)
            (setq-local my-agent-shell-subagent--job-owner "ses_parent")
            (setq-local my-agent-shell-subagent--watch-until 1.0)
            (cl-letf (((symbol-function 'agent-shell--state)
                       (lambda ()
                         (my-agent-shell-subagent-test--state
                          'opencode "ses_parent" nil)))
                      ((symbol-function 'float-time) (lambda () 10.0))
                      ((symbol-function 'my-agent-shell-subagent--start-job-request)
                       (lambda (_parent)
                         (setq attempts (1+ (or attempts 0)))
                         (my-agent-shell-subagent--track-request process output)))
                      ((symbol-function 'my-agent-shell-subagent--redraw)
                       (lambda () nil)))
              (my-agent-shell-subagent--monitor-tick)
              (should-not attempts)
              (should-not (memq monitor-timer timer-list)))))
      (when (buffer-live-p output) (kill-buffer output))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest my-agent-shell-subagent-header-redraw-does-not-restart-watch ()
  "Ordinary redraws do not resume a stopped watch for the same parent."
  (with-temp-buffer
    (let (starts)
      (setq-local my-agent-shell-subagent--subscribed-p t)
      (setq-local my-agent-shell-subagent--initialized-parent "ses_parent")
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda ()
                   (my-agent-shell-subagent-test--state
                    'opencode "ses_parent" nil)))
                ((symbol-function 'my-agent-shell-subagent--ensure-monitor)
                 (lambda () (setq starts (1+ (or starts 0))))))
        (my-agent-shell-subagent--setup-header)
        (should-not starts)
        (setq-local my-agent-shell-subagent--initialized-parent "ses_old_parent")
        (cl-letf (((symbol-function 'agent-shell--state)
                   (lambda ()
                     (my-agent-shell-subagent-test--state
                      'opencode "ses_restored_parent" nil))))
          (my-agent-shell-subagent--setup-header)
          (should (= 1 starts))
          (should (equal "ses_restored_parent"
                         my-agent-shell-subagent--initialized-parent)))))))

(ert-deftest my-agent-shell-subagent-disabled-mode-ignores-tool-events ()
  "No timer is restarted by events after monitor mode is disabled."
  (with-temp-buffer
    (let ((my-agent-shell-subagent-monitor-mode nil)
          started)
      (cl-letf (((symbol-function 'my-agent-shell-subagent--ensure-monitor)
                 (lambda () (setq started t))))
        (my-agent-shell-subagent--tool-call-updated
         '((:data . ((:tool-call . ((:title . "subagent")
                                    (:status . "completed")))))))
        (should-not started)))))

(ert-deftest my-agent-shell-subagent-disabled-mode-redraws-idle-count-away ()
  "Disabling monitor mode redraws shells to remove idle counts."
  (with-temp-buffer
    (setq-local major-mode 'agent-shell-mode)
    (let ((my-agent-shell-subagent-monitor-mode nil)
          (shell (current-buffer))
          updated-buffers)
      (unwind-protect
          (cl-letf (((symbol-function 'my-agent-shell-subagent--setup-buffer)
                     (lambda (_buffer &optional _initial-watch) nil))
                    ((symbol-function 'my-agent-shell-subagent--redraw)
                     (lambda ()
                       (push (current-buffer) updated-buffers))))
            (my-agent-shell-subagent-monitor-mode 1)
            (my-agent-shell-subagent-monitor-mode 0)
            (should (memq shell updated-buffers)))
        (when my-agent-shell-subagent-monitor-mode
          (my-agent-shell-subagent-monitor-mode 0))))))

(ert-deftest my-agent-shell-subagent-event-extends-existing-watch ()
  "A new subagent event extends the grace period of an existing timer."
  (with-temp-buffer
    (let ((my-agent-shell-subagent-monitor-mode t)
          (timer (run-at-time 3600 nil #'ignore)))
      (setq-local my-agent-shell-subagent--monitor-timer timer)
      (setq-local my-agent-shell-subagent--watch-until 100.0)
      (unwind-protect
          (cl-letf (((symbol-function 'float-time) (lambda () 100.0)))
            (my-agent-shell-subagent--tool-call-updated
             '((:data . ((:tool-call . ((:title . "subagent")
                                        (:status . "completed")))))))
            (should (>= my-agent-shell-subagent--watch-until 112.0)))
        (cancel-timer timer)))))

(ert-deftest my-agent-shell-subagent-busy-response-does-not-recurse-sentinel ()
  "A response redraw never recursively finalizes the same request."
  (let ((old-process (make-pipe-process :name " *subagent-recursion-old*" :noquery t))
        (new-process (make-pipe-process :name " *subagent-recursion-new*" :noquery t))
        (old-output (generate-new-buffer " *subagent-recursion-old-output*")))
    (unwind-protect
        (with-temp-buffer
          (setq-local major-mode 'agent-shell-mode)
          (setq-local agent-shell--state
                      (my-agent-shell-subagent-test--state 'opencode "ses_parent" nil))
          (with-current-buffer old-output
            (insert "{\"data\":[]}"))
          (my-agent-shell-subagent--track-request old-process old-output)
          (process-put old-process 'my-agent-shell-subagent-parent "ses_parent")
          (let ((real-process-status (symbol-function 'process-status))
                (max-lisp-eval-depth 50))
            (cl-letf (((symbol-function 'process-status)
                       (lambda (process)
                         (if (eq process old-process)
                             'exit
                           (funcall real-process-status process))))
                      ((symbol-function 'process-exit-status)
                       (lambda (_process) 0))
                      ((symbol-function 'agent-shell--update-header-and-mode-line)
                       (lambda (&rest _args)
                         (my-agent-shell-subagent-busy-frames)))
                      ((symbol-function 'executable-find)
                       (lambda (_name) "/usr/bin/opencode"))
                      ((symbol-function 'make-process)
                       (lambda (&rest _args) new-process)))
              (my-agent-shell-subagent--job-process-sentinel old-process "finished")
              (should (eq new-process my-agent-shell-subagent--job-process))
              (should-not (buffer-live-p old-output)))))
      (when (buffer-live-p old-output) (kill-buffer old-output))
      (when (process-live-p old-process) (delete-process old-process))
      (when (process-live-p new-process) (delete-process new-process)))))

(provide 'agent-shell-subagent-indicator-tests)
;;; agent-shell-subagent-indicator-tests.el ends here
