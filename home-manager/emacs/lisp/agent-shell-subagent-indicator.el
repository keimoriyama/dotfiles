;;; agent-shell-subagent-indicator.el --- Show running subagents in agent-shell -*- lexical-binding: t; -*-

;;; Commentary:

;; Show the number of running subagent tool calls in the existing
;; agent-shell busy indicator in its header and mode line.

;;; Code:

(require 'agent-shell)
(require 'json)
(require 'map)
(require 'seq)

(defcustom my-agent-shell-subagent-title-regexp
  "\\`\\(?:task\\|subagent\\|spawn_agent\\)\\(?:[[:space:]:.-]\\|\\'\\)"
  "Titles that identify a tool call as a subagent.
Matching ignores case and uses only the beginning of the title."
  :type 'regexp
  :group 'agent-shell)

(defcustom my-agent-shell-subagent-poll-interval 2
  "Seconds between OpenCode subagent job requests."
  :type 'number
  :group 'agent-shell)

(defcustom my-agent-shell-subagent-request-timeout 10
  "Maximum seconds an OpenCode job request may remain live."
  :type 'number
  :group 'agent-shell)

(defvar-local my-agent-shell-subagent--job-count nil
  "Latest valid OpenCode subagent count, or nil when unavailable.")

(defvar-local my-agent-shell-subagent--job-owner nil
  "Parent session ID that owns the cached job count.")

(defvar-local my-agent-shell-subagent--last-job-request nil
  "Time at which the current buffer last requested OpenCode jobs.")

(defvar-local my-agent-shell-subagent--job-process nil
  "Pending OpenCode job request for the current buffer.")

(defvar-local my-agent-shell-subagent--job-output-buffer nil
  "Temporary output buffer for the pending job request.")

(defconst my-agent-shell-subagent--input-keys
  '(subagent subagent_type subagentType agent_type agentType)
  "Raw input keys that identify a tool call as a subagent.")

(defun my-agent-shell-subagent--tool-call-p (tool-call)
  "Return non-nil when TOOL-CALL represents a subagent."
  (let ((title (map-elt tool-call :title))
        (raw-input (map-elt tool-call :raw-input))
        (case-fold-search t))
    (or (and (stringp title)
             (string-match-p my-agent-shell-subagent-title-regexp title))
        (seq-some (lambda (key) (map-elt raw-input key))
                  my-agent-shell-subagent--input-keys))))

(defun my-agent-shell-subagent-running-count (tool-calls)
  "Count the running subagent tool calls in TOOL-CALLS."
  (seq-count
   (lambda (entry)
     (let ((tool-call (cdr entry)))
       (and (member (map-elt tool-call :status)
                    '("pending" "in_progress" "running"))
            (my-agent-shell-subagent--tool-call-p tool-call))))
   tool-calls))

(defun my-agent-shell-subagent--job-count-from-json (json-text parent-session-id)
  "Count running subagent jobs for PARENT-SESSION-ID in JSON-TEXT.
Return nil when JSON-TEXT is absent or not a valid API response."
  (when json-text
    (condition-case nil
        (let* ((json-object-type 'alist)
               (json-array-type 'vector)
               (json-key-type 'symbol)
               (response (json-read-from-string json-text))
               (jobs (and (listp response)
                          (assq 'data response)
                          (alist-get 'data response))))
          (when (vectorp jobs)
            (seq-count
             (lambda (job)
               (and (equal (alist-get 'sessionID job) parent-session-id)
                    (equal (alist-get 'kind job) "subagent")
                    (equal (alist-get 'status job) "running")))
             (append jobs nil))))
      (error nil))))

(defun my-agent-shell-subagent--effective-running-count
    (tool-calls json-text parent-session-id)
  "Count subagents using an API response when available.
Use JSON-TEXT and PARENT-SESSION-ID to count jobs.  Fall back to
TOOL-CALLS when the API response cannot be decoded."
  (or (my-agent-shell-subagent--job-count-from-json
       json-text parent-session-id)
      (my-agent-shell-subagent-running-count tool-calls)))

(defun my-agent-shell-subagent--poll-due-p (last-started process now)
  "Return non-nil when a job request is due at NOW.
LAST-STARTED is the previous start time and PROCESS is its request."
  (and (not (and process (process-live-p process)))
       (or (null last-started)
           (>= (- now last-started) my-agent-shell-subagent-poll-interval))))

(defun my-agent-shell-subagent--request-timed-out-p (last-started process now)
  "Return non-nil when PROCESS started at LAST-STARTED timed out by NOW."
  (and last-started process (process-live-p process)
       (>= (- now last-started) my-agent-shell-subagent-request-timeout)))

(defun my-agent-shell-subagent--store-job-result
    (json-text exit-status parent-session-id)
  "Store a completed OpenCode response in the current buffer.
JSON-TEXT is the response body, EXIT-STATUS its process status, and
PARENT-SESSION-ID identifies the session that made the request."
  (when (equal parent-session-id
               (map-nested-elt (agent-shell--state) '(:session :id)))
    (let ((count (when (= exit-status 0)
                   (my-agent-shell-subagent--job-count-from-json
                    json-text parent-session-id))))
      (setq my-agent-shell-subagent--job-count count
            my-agent-shell-subagent--job-owner
            (when count parent-session-id))
      (my-agent-shell-subagent--redraw)
      (when (and my-agent-shell-subagent-monitor-mode count (> count 0))
        (my-agent-shell-subagent--ensure-monitor)))))

(defun my-agent-shell-subagent--job-process-sentinel (process _event)
  "Consume OpenCode job PROCESS output and release its resources."
  (when (memq (process-status process) '(exit signal))
    (let ((shell-buffer (process-get process 'my-agent-shell-subagent-shell))
          (output-buffer (process-get process 'my-agent-shell-subagent-output))
          (parent-session-id (process-get process 'my-agent-shell-subagent-parent)))
      (unwind-protect
          (let ((json-text (when (buffer-live-p output-buffer)
                             (with-current-buffer output-buffer
                               (buffer-string)))))
            (when (buffer-live-p shell-buffer)
              (with-current-buffer shell-buffer
                (when (eq process my-agent-shell-subagent--job-process)
                  (setq my-agent-shell-subagent--job-process nil
                        my-agent-shell-subagent--job-output-buffer nil)
                  (my-agent-shell-subagent--store-job-result
                   json-text (process-exit-status process) parent-session-id)))))
        (when (buffer-live-p output-buffer)
          (kill-buffer output-buffer))))))

(defun my-agent-shell-subagent--track-request (process output-buffer)
  "Track PROCESS and OUTPUT-BUFFER in the current shell buffer."
  (setq my-agent-shell-subagent--job-process process
        my-agent-shell-subagent--job-output-buffer output-buffer)
  (process-put process 'my-agent-shell-subagent-shell (current-buffer))
  (process-put process 'my-agent-shell-subagent-output output-buffer)
  (add-hook 'kill-buffer-hook
            #'my-agent-shell-subagent--cancel-request nil t))

(defun my-agent-shell-subagent--cancel-request ()
  "Cancel the current buffer's job request and delete its output."
  (let ((process my-agent-shell-subagent--job-process)
        (output-buffer my-agent-shell-subagent--job-output-buffer))
    (setq my-agent-shell-subagent--job-process nil
          my-agent-shell-subagent--job-output-buffer nil)
    (remove-hook 'kill-buffer-hook
                 #'my-agent-shell-subagent--cancel-request t)
    (when (processp process)
      (set-process-sentinel process nil)
      (when (process-live-p process)
        (delete-process process)))
    (when (buffer-live-p output-buffer)
      (kill-buffer output-buffer))))

(defun my-agent-shell-subagent--start-job-request (parent-session-id)
  "Start an OpenCode job request for PARENT-SESSION-ID when due."
  (let ((now (float-time)))
    (when (and my-agent-shell-subagent--job-process
               (not (process-live-p my-agent-shell-subagent--job-process)))
      (my-agent-shell-subagent--job-process-sentinel
       my-agent-shell-subagent--job-process nil))
    (when (my-agent-shell-subagent--request-timed-out-p
           my-agent-shell-subagent--last-job-request
           my-agent-shell-subagent--job-process now)
      (setq my-agent-shell-subagent--job-count nil
            my-agent-shell-subagent--job-owner nil)
      (my-agent-shell-subagent--cancel-request))
    (when (and (not (file-remote-p default-directory))
               (my-agent-shell-subagent--poll-due-p
                my-agent-shell-subagent--last-job-request
                my-agent-shell-subagent--job-process now))
      (setq my-agent-shell-subagent--last-job-request now)
      (if-let* ((opencode (executable-find "opencode")))
          (let (output-buffer process)
            (condition-case nil
                (progn
                  (setq output-buffer
                        (generate-new-buffer " *agent-shell-subagent-jobs*")
                        process
                        (make-process
                         :name (format "agent-shell-subagent-jobs-%s" (buffer-name))
                         :buffer output-buffer
                         :command (list opencode "api" "get" "/api/experimental/job")
                         :connection-type 'pipe
                         :noquery t
                         :sentinel #'my-agent-shell-subagent--job-process-sentinel))
                  (my-agent-shell-subagent--track-request process output-buffer)
                  (process-put process 'my-agent-shell-subagent-parent
                               parent-session-id)
                  process)
              (error
               (setq my-agent-shell-subagent--job-count nil
                     my-agent-shell-subagent--job-owner nil)
               (when (eq process my-agent-shell-subagent--job-process)
                 (my-agent-shell-subagent--cancel-request))
               (when (processp process)
                 (set-process-sentinel process nil)
                 (when (process-live-p process)
                   (delete-process process)))
               (when (buffer-live-p output-buffer)
                 (kill-buffer output-buffer))
               (setq my-agent-shell-subagent--job-process nil
                     my-agent-shell-subagent--job-output-buffer nil)
               nil)))
        (setq my-agent-shell-subagent--job-count nil
              my-agent-shell-subagent--job-owner nil)
        nil))))

(defun my-agent-shell-subagent-busy-frames ()
  "Return a subagent count for the busy indicator, or the standard wide frames."
  (let* ((state (agent-shell--state))
         (tool-calls (map-elt state :tool-calls))
         (opencode-p (eq (map-nested-elt state '(:agent-config :identifier))
                         'opencode))
         (parent-session-id (map-nested-elt state '(:session :id)))
         (count (my-agent-shell-subagent-running-count tool-calls)))
    (when (and opencode-p parent-session-id
               (not (file-remote-p default-directory)))
      (unless (equal my-agent-shell-subagent--job-owner parent-session-id)
        (setq my-agent-shell-subagent--job-count nil
              my-agent-shell-subagent--job-owner nil))
      (my-agent-shell-subagent--start-job-request parent-session-id)
      (when my-agent-shell-subagent--job-count
        (setq count my-agent-shell-subagent--job-count)))
    (if (> count 0)
        (format "Subagents: %d" count)
      'wide)))

(defvar-local my-agent-shell-subagent--monitor-timer nil
  "Repeating timer that checks running subagents while the parent is idle.")

(defvar-local my-agent-shell-subagent--watch-until nil
  "Earliest time at which an empty job watch may stop.")

(defvar-local my-agent-shell-subagent--initialized-parent nil
  "Parent session whose initial job check was already started.")

(defvar-local my-agent-shell-subagent--subscribed-p nil
  "Non-nil when subagent events are monitored in the current buffer.")

(defun my-agent-shell-subagent--idle-busy-frame ()
  "Return this buffer's subagent count while its parent is not busy."
  (when agent-shell-show-busy-indicator
    (when-let* ((state (ignore-errors (agent-shell--state)))
                (parent-id (map-nested-elt state '(:session :id)))
                ((eq (map-nested-elt state '(:agent-config :identifier)) 'opencode))
                ((equal my-agent-shell-subagent--job-owner parent-id))
                (count my-agent-shell-subagent--job-count)
                ((numberp count))
                ((> count 0)))
      (format " Subagents: %d" count))))

(defun my-agent-shell-subagent--busy-frame-around (original)
  "Add an idle subagent count when ORIGINAL produces no busy frame."
  (or (funcall original) (my-agent-shell-subagent--idle-busy-frame)))

(defun my-agent-shell-subagent--redraw ()
  "Refresh this shell's header and mode line after a job update."
  (when (derived-mode-p 'agent-shell-mode)
    (agent-shell--update-header-and-mode-line :cache-enabled nil)
    (when-let* ((viewport
                 (agent-shell-viewport--buffer
                  :shell-buffer (current-buffer) :existing-only t)))
      (with-current-buffer viewport
        (agent-shell-viewport--update-header)))))

(defun my-agent-shell-subagent--current-opencode-parent ()
  "Return the current buffer's OpenCode parent session ID."
  (when-let* ((state (ignore-errors (agent-shell--state)))
              (parent-id (map-nested-elt state '(:session :id)))
              ((eq (map-nested-elt state '(:agent-config :identifier)) 'opencode)))
    parent-id))

(defun my-agent-shell-subagent--stop-monitor ()
  "Stop repeating job checks for the current buffer."
  (when (timerp my-agent-shell-subagent--monitor-timer)
    (cancel-timer my-agent-shell-subagent--monitor-timer))
  (setq my-agent-shell-subagent--monitor-timer nil
        my-agent-shell-subagent--watch-until nil))

(defun my-agent-shell-subagent--ensure-monitor ()
  "Start or extend repeated job checks for the current buffer."
  (let ((buffer (current-buffer))
        (now (float-time)))
    (setq my-agent-shell-subagent--watch-until
          (max (or my-agent-shell-subagent--watch-until 0)
               (+ now my-agent-shell-subagent-request-timeout
                  my-agent-shell-subagent-poll-interval)))
    (unless my-agent-shell-subagent--monitor-timer
      (setq my-agent-shell-subagent--monitor-timer
            (run-at-time
             0 my-agent-shell-subagent-poll-interval
             (lambda ()
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (my-agent-shell-subagent--monitor-tick)))))))))

(defun my-agent-shell-subagent--monitor-tick ()
  "Poll jobs and update the display, including while the parent is ready."
  (let ((now (float-time)))
    (if-let* ((parent-id (my-agent-shell-subagent--current-opencode-parent)))
        (let ((live-request
               (and my-agent-shell-subagent--job-process
                    (process-live-p my-agent-shell-subagent--job-process)))
              (running-cache
               (and (equal my-agent-shell-subagent--job-owner parent-id)
                    (numberp my-agent-shell-subagent--job-count)
                    (> my-agent-shell-subagent--job-count 0)))
              (within-grace
               (and my-agent-shell-subagent--watch-until
                    (> my-agent-shell-subagent--watch-until now))))
          (if (and (not live-request)
                   (not running-cache)
                   (not within-grace))
              (progn
                (my-agent-shell-subagent--stop-monitor)
                (my-agent-shell-subagent--redraw))
            (my-agent-shell-subagent--start-job-request parent-id)
            (my-agent-shell-subagent--redraw)
            (unless (or (and my-agent-shell-subagent--job-process
                             (process-live-p my-agent-shell-subagent--job-process))
                        (and my-agent-shell-subagent--watch-until
                             (> my-agent-shell-subagent--watch-until now))
                        (and (equal my-agent-shell-subagent--job-owner parent-id)
                             (numberp my-agent-shell-subagent--job-count)
                             (> my-agent-shell-subagent--job-count 0)))
              (my-agent-shell-subagent--stop-monitor))))
      (my-agent-shell-subagent--stop-monitor))))

(defun my-agent-shell-subagent--tool-call-updated (event)
  "Watch jobs after a subagent tool call in EVENT starts or completes."
  (when (and my-agent-shell-subagent-monitor-mode
             (my-agent-shell-subagent--tool-call-p
              (map-nested-elt event '(:data :tool-call))))
    (my-agent-shell-subagent--ensure-monitor)))

(defun my-agent-shell-subagent--setup-buffer (buffer &optional initial-watch)
  "Install monitoring in BUFFER, optionally making an INITIAL-WATCH."
  (with-current-buffer buffer
    (when-let* ((parent-id (my-agent-shell-subagent--current-opencode-parent)))
      (unless my-agent-shell-subagent--subscribed-p
        (agent-shell-subscribe-to
         :shell-buffer buffer
         :event 'tool-call-update
         :on-event #'my-agent-shell-subagent--tool-call-updated)
        (setq-local my-agent-shell-subagent--subscribed-p t))
      (unless (memq #'my-agent-shell-subagent--teardown-buffer kill-buffer-hook)
        (add-hook 'kill-buffer-hook
                  #'my-agent-shell-subagent--teardown-buffer nil t))
      (when (or initial-watch
                (not (equal my-agent-shell-subagent--initialized-parent parent-id)))
        (setq-local my-agent-shell-subagent--initialized-parent parent-id)
        (my-agent-shell-subagent--ensure-monitor)))))

(defun my-agent-shell-subagent--setup-header (&rest _)
  "Set up monitoring before agent-shell draws its first header."
  (my-agent-shell-subagent--setup-buffer (current-buffer)))

(defun my-agent-shell-subagent--teardown-buffer ()
  "Release this buffer's monitoring resources."
  (my-agent-shell-subagent--stop-monitor)
  (my-agent-shell-subagent--cancel-request)
  (remove-hook 'kill-buffer-hook
               #'my-agent-shell-subagent--teardown-buffer t))

(defun my-agent-shell-subagent--stop-all-monitors ()
  "Stop idle monitoring without disturbing in-flight API responses."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (timerp my-agent-shell-subagent--monitor-timer)
        (my-agent-shell-subagent--stop-monitor)))))

(define-minor-mode my-agent-shell-subagent-monitor-mode
  "Show running OpenCode subagents even while the parent shell is ready."
  :global t
  :init-value nil
  :group 'agent-shell
  (if my-agent-shell-subagent-monitor-mode
      (progn
        (advice-add 'agent-shell--busy-indicator-frame :around
                    #'my-agent-shell-subagent--busy-frame-around)
        (advice-add 'agent-shell--update-header-and-mode-line :before
                    #'my-agent-shell-subagent--setup-header)
        (dolist (buffer (buffer-list))
          (when (with-current-buffer buffer
                  (derived-mode-p 'agent-shell-mode))
            (my-agent-shell-subagent--setup-buffer buffer t))))
    (advice-remove 'agent-shell--busy-indicator-frame
                   #'my-agent-shell-subagent--busy-frame-around)
    (advice-remove 'agent-shell--update-header-and-mode-line
                   #'my-agent-shell-subagent--setup-header)
    (my-agent-shell-subagent--stop-all-monitors)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (derived-mode-p 'agent-shell-mode)
          (my-agent-shell-subagent--redraw))))))

(provide 'agent-shell-subagent-indicator)
;;; agent-shell-subagent-indicator.el ends here
