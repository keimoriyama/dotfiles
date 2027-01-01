;;; agent-usage-dashboard.el --- Agent usage section for dashboard -*- lexical-binding: t; -*-

;;; Commentary:

;; A dashboard section that shows how much of each agent's quota is
;; still available:
;;
;;     Agent usage:
;;         Claude  5h 残り 68% (4h7m) · 7d 残り 53% (2d3h)
;;         Codex   5h 残り 90% (2h1m) · 7d 残り 81% (5d2h)
;;
;; The figure in parentheses is the time until the window resets.  A
;; window already past its reset reads "リセット済み" instead of a share.
;; Claude's windows come from `claude-usage', Codex's from its rollout
;; files.  The section is redrawn in place whenever `claude-usage'
;; finishes a fetch, so the rest of the dashboard is not rebuilt.
;;
;; Enable by adding `agent-usage' to `dashboard-items' after loading
;; this file.

;;; Code:

(require 'agent-usage-format)
(require 'claude-usage)
(require 'text-property-search)

(declare-function dashboard-insert-heading "dashboard-widgets")
(declare-function dashboard-heading-icon "dashboard-widgets")
(declare-function my-agent-shell--cached-codex-rate-limits
                  "agent-shell-provider-usage")
(defvar dashboard-buffer-name)
(defvar dashboard-item-generators)

(defconst agent-usage-dashboard--label-width 8
  "Column width of the agent name.")

(defun agent-usage-dashboard--format-window (window now)
  "Return WINDOW as the remaining share of its quota, relative to NOW."
  (let* ((used (plist-get window :used))
         (face (cond ((and used (>= used 90)) 'error)
                     ((and used (>= used 70)) 'warning)
                     (t 'success))))
    (if (agent-usage-format-expired-p window now)
        (format "%s %s" (plist-get window :label)
                (propertize "リセット済み" 'face 'shadow))
      (format "%s 残り %s%s (%s)"
              (plist-get window :label)
              (propertize (if used (format "%d%%" (max 0 (- 100 used))) "--%")
                          'face face)
              (or (plist-get window :detail) "")
              (agent-usage-format--countdown (plist-get window :reset) now)))))

(defun agent-usage-dashboard--format-line (label windows fallback &optional now)
  "Return the line for agent LABEL showing WINDOWS relative to NOW.
FALLBACK is shown instead when WINDOWS is nil."
  (let ((now (or now (float-time))))
    (concat (string-pad label agent-usage-dashboard--label-width)
            (if windows
                (mapconcat (lambda (window)
                             (agent-usage-dashboard--format-window window now))
                           windows " · ")
              (propertize fallback 'face 'shadow)))))

(defun agent-usage-dashboard--claude-fallback ()
  "Return why Claude's windows are missing."
  (if-let* ((message (plist-get claude-usage--state :error)))
      (format "取得できません (%s)" message)
    "取得中"))

(defun agent-usage-dashboard--codex-windows ()
  "Return Codex's windows, or nil when none are recorded."
  (when (require 'agent-shell-provider-usage nil t)
    (my-agent-shell--cached-codex-rate-limits)))

(defun agent-usage-dashboard--body ()
  "Return the section body, one line per agent, each led by a newline."
  (let ((indent (make-string (or standard-indent tab-width 4) ?\s)))
    (mapconcat
     (lambda (line) (concat "\n" indent line))
     (list (agent-usage-dashboard--format-line
            "Claude" (claude-usage-windows)
            (agent-usage-dashboard--claude-fallback))
           (agent-usage-dashboard--format-line
            "Codex" (agent-usage-dashboard--codex-windows)
            "使用量の記録がありません"))
     "")))

(defun agent-usage-dashboard-insert (_list-size)
  "Insert the agent usage section into the dashboard."
  (unless (or claude-usage-mode
              (plist-get claude-usage--state :updated-at))
    (claude-usage-refresh))
  (dashboard-insert-heading "Agent usage:" nil
                            (dashboard-heading-icon 'agent-usage))
  (insert (propertize (agent-usage-dashboard--body)
                      'agent-usage-dashboard t)))

(defun agent-usage-dashboard-update ()
  "Redraw the agent usage section of the dashboard in place."
  (when-let* ((buffer (and (boundp 'dashboard-buffer-name)
                           (get-buffer dashboard-buffer-name))))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (when-let* ((match (text-property-search-forward
                            'agent-usage-dashboard t t)))
          (let ((inhibit-read-only t))
            (delete-region (prop-match-beginning match)
                           (prop-match-end match))
            (goto-char (prop-match-beginning match))
            (insert (propertize (agent-usage-dashboard--body)
                                'agent-usage-dashboard t))))))))

(add-hook 'claude-usage-update-hook #'agent-usage-dashboard-update)

(with-eval-after-load 'dashboard-widgets
  (add-to-list 'dashboard-item-generators
               '(agent-usage . agent-usage-dashboard-insert)))

(provide 'agent-usage-dashboard)
;;; agent-usage-dashboard.el ends here
