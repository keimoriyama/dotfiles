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
               (json-array-type 'list)
               (json-key-type 'symbol)
               (response (json-read-from-string json-text))
               (jobs (alist-get 'data response)))
          (seq-count
           (lambda (job)
             (and (equal (alist-get 'sessionID job) parent-session-id)
                  (equal (alist-get 'kind job) "subagent")
                  (equal (alist-get 'status job) "running")))
           jobs))
      (error nil))))

(defun my-agent-shell-subagent--effective-running-count
    (tool-calls json-text parent-session-id)
  "Count subagents using an API response when available.
Use JSON-TEXT and PARENT-SESSION-ID to count jobs.  Fall back to
TOOL-CALLS when the API response cannot be decoded."
  (or (my-agent-shell-subagent--job-count-from-json
       json-text parent-session-id)
      (my-agent-shell-subagent-running-count tool-calls)))

(defun my-agent-shell-subagent-busy-frames ()
  "Return a subagent count for the busy indicator, or the standard wide frames."
  (let ((count (my-agent-shell-subagent-running-count
                (map-elt (agent-shell--state) :tool-calls))))
    (if (> count 0)
        (format "Subagents: %d" count)
      'wide)))

(provide 'agent-shell-subagent-indicator)
;;; agent-shell-subagent-indicator.el ends here
