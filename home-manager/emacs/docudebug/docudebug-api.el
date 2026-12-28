;;; docudebug-api.el --- Embedding and chat API calls for docudebug -*- lexical-binding: t; -*-

;;; Commentary:

;; Asynchronous calls to the Sarashina embedding API and the LLM-jp
;; Playground chat API.  Requests go through a single queue so that only
;; one is in flight at a time, rate-limit and server errors are retried with
;; growing delays, and successful results are cached on disk.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'url)
(require 'url-http)
(defvar url-http-response-status)

(defgroup docudebug nil
  "Debug the logic of long documents."
  :group 'tools)

(defcustom docudebug-embedding-url "https://api.sarashina.ai/v1/embeddings"
  "Endpoint of the embedding API."
  :type 'string)

(defcustom docudebug-embedding-model "sarashina3-embedding"
  "Embedding model."
  :type 'string)

(defcustom docudebug-embedding-key-variable "SARASHINA_API_KEY"
  "Environment variable that holds the embedding API key."
  :type 'string)

(defcustom docudebug-chat-url
  "https://llm-jp-playground.apps.llmc.nii.ac.jp/api/chat/completions"
  "Endpoint of the OpenAI-compatible chat completions API."
  :type 'string)

(defcustom docudebug-chat-model "llm-jp-4.2-8b-thinking"
  "Chat model used for every LLM step."
  :type 'string)

(defcustom docudebug-chat-key-variable "LLMJP_API_KEY"
  "Environment variable that holds the chat API key."
  :type 'string)

(defcustom docudebug-cache-directory
  (expand-file-name "docudebug" (or (getenv "XDG_CACHE_HOME") "~/.cache"))
  "Directory where API results are cached."
  :type 'directory)

(defcustom docudebug-api-timeout 180
  "Seconds to wait for one HTTP response."
  :type 'integer)

(defvar docudebug-api-retry-delays '(2 4 8)
  "Seconds to wait before each retry of a rate-limited or failed request.")

(defvar docudebug-api-request-function #'docudebug-api--url-request
  "Function that performs one HTTP POST.
Called with URL, HEADERS (an alist), BODY (a string) and CALLBACK.
CALLBACK receives the status code (0 when no response arrived) and the
response body.")

(defvar docudebug-api-last-error nil
  "Message describing the most recent failed request, or nil.")

(defvar docudebug-api--queue nil
  "Pending requests, oldest first.")

(defvar docudebug-api--in-flight 0
  "Number of requests being sent (0 or 1).")

(defun docudebug-api-pending ()
  "Return the number of requests waiting or being sent."
  (+ (length docudebug-api--queue) docudebug-api--in-flight))

(defun docudebug-api--url-request (url headers body callback)
  "POST BODY with HEADERS to URL and call CALLBACK with status and body."
  (let* ((url-request-method "POST")
         (url-request-extra-headers
          (mapcar (lambda (h) (cons (encode-coding-string (car h) 'utf-8)
                                    (encode-coding-string (cdr h) 'utf-8)))
                  headers))
         (url-request-data (encode-coding-string body 'utf-8))
         (done nil)
         (buffer nil)
         (finish (lambda (status text)
                   (unless done
                     (setq done t)
                     (funcall callback status text))))
         (timer nil))
    (setq buffer
          (url-retrieve
           url
           (lambda (status)
             (when timer (cancel-timer timer))
             (let ((code (if (plist-get status :error)
                             (or (and (boundp 'url-http-response-status) url-http-response-status) 0)
                           (or url-http-response-status 0)))
                   (text (progn
                           (goto-char (point-min))
                           (if (re-search-forward "\r?\n\r?\n" nil t)
                               (decode-coding-string
                                (buffer-substring-no-properties (point) (point-max)) 'utf-8)
                             ""))))
               (kill-buffer (current-buffer))
               (funcall finish code text)))
           nil t t))
    (setq timer
          (run-at-time docudebug-api-timeout nil
                       (lambda ()
                         (when (buffer-live-p buffer)
                           (let ((proc (get-buffer-process buffer)))
                             (when proc (delete-process proc)))
                           (kill-buffer buffer))
                         (funcall finish 0 ""))))))

(defun docudebug-api--key (variable)
  "Return the value of the environment VARIABLE, or nil if empty."
  (let ((v (getenv variable)))
    (and v (not (string-empty-p v)) v)))

(defun docudebug-api--cache-file (key)
  "Return the cache file for KEY."
  (expand-file-name (concat (secure-hash 'sha256 key) ".eld") docudebug-cache-directory))

(defun docudebug-api--cache-get (key)
  "Return (t . VALUE) for the cached KEY, or nil."
  (let ((file (docudebug-api--cache-file key)))
    (when (file-readable-p file)
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents file)
            (cons t (read (current-buffer))))
        (error nil)))))

(defun docudebug-api--cache-put (file value)
  "Store VALUE in the cache FILE."
  (condition-case err
      (progn
        (make-directory (file-name-directory file) t)
        (with-temp-file file
          (let ((print-length nil) (print-level nil))
            (prin1 value (current-buffer)))))
    (error (message "docudebug: キャッシュを書けませんでした: %s" (error-message-string err)))))

(defun docudebug-api--deliver (callback value)
  "Call CALLBACK with VALUE, reporting instead of propagating errors."
  (condition-case err
      (funcall callback value)
    (error (message "docudebug: 結果の処理でエラー: %s" (error-message-string err)))))

(cl-defun docudebug-api--enqueue (&key url key-variable body cache-key parse callback)
  "Queue a POST of BODY to URL authorised by KEY-VARIABLE.
PARSE turns the response body into the result.  CACHE-KEY, when non-nil,
caches the result.  CALLBACK receives the result or nil."
  (let ((cached (and cache-key (docudebug-api--cache-get cache-key)))
        (key (docudebug-api--key key-variable)))
    (cond
     (cached
      (run-at-time 0 nil #'docudebug-api--deliver callback (cdr cached)))
     ((not key)
      (setq docudebug-api-last-error
            (format "環境変数 %s が設定されていません" key-variable))
      (run-at-time 0 nil #'docudebug-api--deliver callback nil))
     (t
      (setq docudebug-api--queue
            (append docudebug-api--queue
                    (list (list :url url :key key :body body
                                :cache-file (and cache-key (docudebug-api--cache-file cache-key))
                                :parse parse :callback callback
                                :delays docudebug-api-retry-delays))))
      (docudebug-api--next)))))

(defun docudebug-api--next ()
  "Send the next queued request if none is in flight."
  (when (and (= docudebug-api--in-flight 0) docudebug-api--queue)
    (docudebug-api--send (pop docudebug-api--queue))))

(defun docudebug-api--send (req)
  "Send REQ and handle its response."
  (setq docudebug-api--in-flight 1)
  ;; The error data of url.el can contain the request headers, so only the
  ;; error symbol is reported to keep the API key out of messages.
  (condition-case err
      (funcall docudebug-api-request-function
               (plist-get req :url)
               `(("Content-Type" . "application/json")
                 ("Authorization" . ,(concat "Bearer " (plist-get req :key))))
               (plist-get req :body)
               (lambda (status text)
                 (docudebug-api--handle req status text)))
    (error
     (docudebug-api--handle (plist-put req :delays nil) 0
                            (format "リクエストを送れませんでした (%s)" (car err))))))

(defun docudebug-api--handle (req status text)
  "Handle the response STATUS and TEXT of REQ."
  (let ((delays (plist-get req :delays)))
    (cond
     ((and (or (= status 429) (>= status 500)) delays)
      (run-at-time (car delays) nil
                   (lambda ()
                     (docudebug-api--send (plist-put req :delays (cdr delays))))))
     (t
      (setq docudebug-api--in-flight 0)
      (let ((value (and (= status 200)
                        (condition-case nil (funcall (plist-get req :parse) text)
                          (error nil)))))
        (if (= status 200)
            (when (and value (plist-get req :cache-file))
              (docudebug-api--cache-put (plist-get req :cache-file) value))
          (setq docudebug-api-last-error
                (format "API がエラーを返しました (%s): %s" status
                        (truncate-string-to-width (or text "") 200))))
        (docudebug-api--deliver (plist-get req :callback) value))
      (run-at-time 0 nil #'docudebug-api--next)))))

(defun docudebug-api--parse-json (text)
  "Parse the JSON TEXT into a plist."
  (json-parse-string text :object-type 'plist :array-type 'list
                     :null-object nil :false-object nil))

(defun docudebug-api-embed (text callback)
  "Embed TEXT and call CALLBACK with a vector of floats, or nil."
  (let ((body (json-serialize (list :model docudebug-embedding-model
                                    :input text
                                    :task_type "SEMANTIC_SIMILARITY"))))
    (docudebug-api--enqueue
     :url docudebug-embedding-url
     :key-variable docudebug-embedding-key-variable
     :body body
     :cache-key (concat docudebug-embedding-model "\0embed\0" body)
     :parse (lambda (s)
              (let* ((json (docudebug-api--parse-json s))
                     (v (plist-get (car (plist-get json :data)) :embedding)))
                (and v (vconcat v))))
     :callback callback)))

(defun docudebug-api-chat (system user callback &optional no-cache)
  "Ask the chat model with SYSTEM and USER messages.
Call CALLBACK with the answer text, or nil.  NO-CACHE skips the cache."
  (let ((body (json-serialize
               (list :model docudebug-chat-model
                     :stream :false
                     :messages (vector (list :role "system" :content system)
                                       (list :role "user" :content user))))))
    (docudebug-api--enqueue
     :url docudebug-chat-url
     :key-variable docudebug-chat-key-variable
     :body body
     :cache-key (unless no-cache (concat docudebug-chat-model "\0chat\0" body))
     :parse (lambda (s)
              (let* ((json (docudebug-api--parse-json s))
                     (msg (plist-get (car (plist-get json :choices)) :message)))
                (plist-get msg :content)))
     :callback callback)))

(defun docudebug-api--json-end (string start)
  "Return the index after the object that opens at START in STRING, or nil."
  (let ((depth 0) (i start) (len (length string)) (in-string nil) (end nil))
    (while (and (< i len) (not end))
      (let ((c (aref string i)))
        (cond
         (in-string
          (cond ((eq c ?\\) (cl-incf i))
                ((eq c ?\") (setq in-string nil))))
         ((eq c ?\") (setq in-string t))
         ((eq c ?{) (cl-incf depth))
         ((eq c ?}) (cl-decf depth) (when (= depth 0) (setq end (1+ i))))))
      (cl-incf i))
    end))

(defun docudebug-api-extract-json (string)
  "Return the first JSON object in STRING as a plist, or nil."
  (when (stringp string)
    (let ((pos 0) (result nil))
      (while (and (not result) (setq pos (string-search "{" string pos)))
        (let ((end (docudebug-api--json-end string pos)))
          (when end
            (setq result (condition-case nil
                             (docudebug-api--parse-json (substring string pos end))
                           (error nil))))
          (cl-incf pos)))
      result)))

(provide 'docudebug-api)
;;; docudebug-api.el ends here
