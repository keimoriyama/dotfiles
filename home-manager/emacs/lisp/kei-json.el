;;; kei-json.el --- Formatted JSON views -*- lexical-binding: t; -*-

;;; Commentary:

;; Show JSON and JSON Lines with two-space indentation and keep the source
;; available for switching back to its raw representation.  A formatted
;; JSON Lines view is read-only because saving it would break the
;; one-value-per-line format.

;;; Code:

(require 'json)
(require 'subr-x)

(defvar-local kei/json--raw-source nil
  "Raw JSON text saved before displaying the formatted view.")

(defvar-local kei/json--formatted-view nil
  "Non-nil while the current buffer displays formatted JSON.")

(defvar-local kei/json--formatted-source nil
  "Formatted text from which edits can be detected before restoring raw JSON.")

(defvar-local kei/json--formatted-tick nil
  "`buffer-chars-modified-tick' right after the formatted view was inserted.")

(defvar-local kei/json--saved-read-only nil
  "`buffer-read-only' before a JSON Lines buffer was made read-only.")

(defvar kei/json-lines-format-max-size (* 10 1024 1024)
  "JSON Lines buffers larger than this many characters are opened raw.
Formatting multiplies the buffer size, which large datasets cannot afford.")

(defun kei/json--lines-p ()
  "Return non-nil when the current buffer visits a JSON Lines file."
  (and buffer-file-name (string-suffix-p ".jsonl" buffer-file-name)))

(defun kei/json--pretty-print-value (source)
  "Return the single JSON value SOURCE indented by Emacs's formatter."
  (with-temp-buffer
    (insert source)
    (let ((json-encoding-default-indentation "  "))
      (json-pretty-print-buffer))
    (goto-char (point-max))
    (skip-chars-backward " \t\n\r")
    (delete-region (point) (point-max))
    (insert "\n")
    (buffer-string)))

(defun kei/json--format-built-in (source)
  "Return each JSON value in SOURCE indented by Emacs's formatter.
SOURCE may hold several values, as JSON Lines does."
  ;; Reject empty input the way a single-value parse would.
  (when (string-blank-p source)
    (json-parse-string source))
  (with-temp-buffer
    (insert source)
    (goto-char (point-min))
    (let (values)
      (while (progn (skip-chars-forward " \t\n\r") (not (eobp)))
        (let ((start (point)))
          (json-parse-buffer)
          (push (buffer-substring-no-properties start (point)) values)))
      (mapconcat #'kei/json--pretty-print-value (nreverse values) ""))))

(defun kei/json--format (source)
  "Return SOURCE as two-space-indented JSON.
SOURCE may hold several values, as JSON Lines does.
Use jq when available, otherwise use Emacs's JSON formatter."
  (if-let* ((jq (executable-find "jq")))
      (with-temp-buffer
        (insert source)
        (let ((status (call-process-region (point-min) (point-max)
                                           jq t t nil "--indent" "2" ".")))
          (unless (and (integerp status) (zerop status))
            (error "jq failed with status %s" status))
          (buffer-string)))
    (kei/json--format-built-in source)))

;;;###autoload
(defun kei/json-toggle-raw ()
  "Toggle the current buffer between raw and formatted JSON."
  (interactive)
  ;; The views replace the whole buffer, so text outside a narrowing
  ;; would be erased while the restored modified flag hid the loss.
  (widen)
  (let ((modified (buffer-modified-p))
        (position (point))
        (inhibit-read-only t))
    (if kei/json--formatted-view
        (let ((current (buffer-substring-no-properties (point-min) (point-max))))
          (erase-buffer)
          (insert (if (equal current kei/json--formatted-source)
                      kei/json--raw-source
                    current))
          (when (kei/json--lines-p)
            (setq buffer-read-only kei/json--saved-read-only))
          (setq kei/json--formatted-view nil
                kei/json--formatted-source nil))
      (let* ((raw (buffer-substring-no-properties (point-min) (point-max)))
             (formatted (kei/json--format raw)))
        (setq kei/json--raw-source raw)
        (erase-buffer)
        (insert formatted)
        (setq kei/json--formatted-source formatted
              kei/json--formatted-tick (buffer-chars-modified-tick)
              kei/json--formatted-view t)
        (when (kei/json--lines-p)
          (setq kei/json--saved-read-only buffer-read-only
                buffer-read-only t))))
    (goto-char (min position (point-max)))
    (set-buffer-modified-p modified)
    (when (called-interactively-p 'interactive)
      (message "%s JSON" (if kei/json--formatted-view "Formatted" "Raw")))))

(defun kei/json--forget-formatted-tick ()
  "Make the next `kei/json-format-on-open' reformat whatever is reverted in.
A revert that finds the file equal to the formatted view leaves the
buffer untouched, so the tick alone cannot tell it was reverted."
  (setq kei/json--formatted-tick nil))

;;;###autoload
(defun kei/json-format-on-open ()
  "Format the current JSON file, leaving invalid and oversized files raw.
A plain `revert-buffer' runs this from both the major-mode hook and
`after-revert-hook'; the second run finds the view it just formatted and
leaves it alone, so the raw source stays the file's text."
  (when (and buffer-file-name
             (not (and (kei/json--lines-p)
                       (> (buffer-size) kei/json-lines-format-max-size))))
    (add-hook 'before-revert-hook #'kei/json--forget-formatted-tick nil t)
    (if (and kei/json--formatted-view
             (eql kei/json--formatted-tick (buffer-chars-modified-tick)))
        ;; Reverting resets `buffer-read-only' from the file's permissions.
        (when (kei/json--lines-p)
          (setq buffer-read-only t))
      (setq kei/json--raw-source nil
            kei/json--formatted-view nil
            kei/json--formatted-source nil)
      (condition-case err
          (kei/json-toggle-raw)
        (error
         (message "JSON formatting failed; keeping raw view: %s"
                  (error-message-string err)))))))

(provide 'kei-json)
;;; kei-json.el ends here
