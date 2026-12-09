;;; org-notion-sync.el --- Publish tagged Org files to Notion -*- lexical-binding: t; -*-

(require 'auth-source)
(require 'cl-lib)
(require 'diff)
(require 'generator)
(require 'json)
(require 'org-id)
(require 'org-notion-sync-render)

(defgroup org-notion-sync nil
  "Publish selected Org files to Notion."
  :group 'org)

(defcustom org-notion-sync-data-source-id nil
  "ID of the Notion data source used for publishing."
  :type '(choice (const nil) string))

(defcustom org-notion-sync-directory nil
  "Directory to scan.  Nil uses `org-directory'."
  :type '(choice (const nil) directory))

(defcustom org-notion-sync-org-id-property "Org ID"
  "Name or ID of the Notion rich text property holding the Org file ID."
  :type 'string)

(defcustom org-notion-sync-org-path-property nil
  "Optional name or ID of a rich text property for the relative Org path."
  :type '(choice (const nil) string))

(defcustom org-notion-sync-state-directory
  (locate-user-emacs-file "org-notion-sync/")
  "Directory for the per-data-source sync state."
  :type 'directory)

(defconst org-notion-sync--api-version "2026-12-01")
(defconst org-notion-sync--render-version 1)
(defconst org-notion-sync--dashboard "*Org Notion Sync*")
(defvar org-notion-sync--job nil)
(defvar-local org-notion-sync--plan nil)
(defvar-local org-notion-sync--plan-destination nil)

(define-error 'org-notion-sync-http-error "Notion API request failed")

(defun org-notion-sync--uuid (value)
  (when (and (stringp value)
             (string-match-p
              (rx string-start (= 8 hex) (? "-") (= 4 hex) (? "-") (= 4 hex)
                  (? "-") (= 4 hex) (? "-") (= 12 hex) string-end)
              value))
    (let ((hex (downcase (string-replace "-" "" value))))
      (mapconcat (lambda (range) (substring hex (car range) (cdr range)))
                 '((0 . 8) (8 . 12) (12 . 16) (16 . 20) (20 . 32)) "-"))))

(defun org-notion-sync--source ()
  (or (org-notion-sync--uuid org-notion-sync-data-source-id)
      (user-error "Set org-notion-sync-data-source-id to a Notion data source ID")))

(defun org-notion-sync--token ()
  (let ((token (or (getenv "NOTION_API_KEY")
                   (auth-source-pick-first-password
                    :host "api.notion.com" :user "org-notion-sync"))))
    (unless (and (stringp token) (string-match-p (rx string-start (+ (any alnum "_.-")) string-end) token))
      (user-error "Set NOTION_API_KEY or an auth-source entry for api.notion.com/org-notion-sync"))
    token))

(defun org-notion-sync--curl-quote (text)
  (concat "\"" (replace-regexp-in-string
		(rx (any "\\\"")) (lambda (char) (concat "\\" char)) text t t)
          "\""))

(defun org-notion-sync--curl-result (buffer process)
  (with-current-buffer buffer
    (goto-char (point-min))
    (let (status retry)
      (while (looking-at "HTTP/[^ ]+ \\([0-9]+\\)")
        (setq status (string-to-number (match-string 1)) retry nil)
        (unless (re-search-forward "\r?\n\r?\n" nil t)
          (error "Incomplete HTTP headers"))
        (let ((end (point))
              (case-fold-search t))
          (save-excursion
            (re-search-backward "^HTTP/" nil t)
            (when (re-search-forward "^Retry-After:[ \t]*\\([0-9]+\\)" end t)
              (setq retry (string-to-number (match-string 1)))))))
      (cond
       ((not (zerop (process-exit-status process)))
        (list :error (format "Transport error (curl %d)" (process-exit-status process))))
       ((and status (<= 200 status 299))
        (list :data (json-parse-buffer :object-type 'alist :array-type 'list)))
       (t (list :status status :retry retry
                :error (format "HTTP %s" (or status "response unavailable"))))))))

(defun org-notion-sync--request (token request callback &optional attempt)
  (pcase-let* ((`(,method ,path ,body ,read-only) request)
               (buffer (generate-new-buffer " *org-notion-sync-http*"))
               (attempt (or attempt 0))
               (config
                (concat "header = "
                        (org-notion-sync--curl-quote (concat "Authorization: Bearer " token))
                        "\n"
                        (when body
                          (concat "data-binary = "
                                  (org-notion-sync--curl-quote (json-serialize body))
                                  "\n"))))
               (process
                (condition-case err
                    (make-process
                     :name "org-notion-sync" :buffer buffer :noquery t
                     :connection-type 'pipe :coding '(utf-8-unix . utf-8-unix)
                     :command (list "curl" "--disable" "--config" "-" "--silent"
                                    "--include" "--suppress-connect-headers"
                                    "--connect-timeout" "15" "--max-time" "45"
                                    "--request" method
                                    "--header" "Content-Type: application/json"
                                    "--header" (concat "Notion-Version: " org-notion-sync--api-version)
                                    (concat "https://api.notion.com/v1" path))
                     :sentinel
                     (lambda (process _event)
                       (when (memq (process-status process) '(exit signal))
                         (let ((response
                                (unwind-protect
                                    (condition-case nil
                                        (org-notion-sync--curl-result buffer process)
                                      (error (list :error "Unreadable HTTP response")))
                                  (when (buffer-live-p buffer) (kill-buffer buffer)))))
                           (if (and (< attempt 2)
                                    (or (eq (plist-get response :status) 429)
                                        (and read-only (plist-get response :error)
                                             (>= (or (plist-get response :status) 500) 500))))
                               (run-at-time (or (plist-get response :retry) (expt 2 attempt))
                                            nil #'org-notion-sync--request token request
                                            callback (1+ attempt))
                             (funcall callback response))))))
                  (error (kill-buffer buffer) (signal (car err) (cdr err))))))
    (process-send-string process config)
    (process-send-eof process)))

(defmacro org-notion-sync--http (method path &optional body read-only)
  `(let ((response (iter-yield (list ,method ,path ,body ,read-only))))
     (if (plist-get response :error)
         (signal 'org-notion-sync-http-error
                 (list (plist-get response :error) (plist-get response :status)))
       (plist-get response :data))))

(defun org-notion-sync--step (iterator token finish &optional result)
  (condition-case err
      (let ((request (iter-next iterator result)))
        (org-notion-sync--request
         token request
         (lambda (response)
           (org-notion-sync--step iterator token finish response))))
    (iter-end-of-sequence (funcall finish nil))
    ((error quit) (funcall finish err))))

(defun org-notion-sync--state-file (source)
  (expand-file-name (concat source ".json") org-notion-sync-state-directory))

(defun org-notion-sync--read-state (file)
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (unless (eq (char-after (point-min)) ?\[)
        (error "Invalid Notion sync state"))
      (json-parse-buffer :object-type 'alist :array-type 'list))))

(defun org-notion-sync--save-state (file state)
  (let ((temp (make-temp-file (concat file "."))))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region (json-serialize (vconcat state)) nil temp nil 'silent))
          (rename-file temp file t))
      (when (file-exists-p temp) (delete-file temp)))))

(defun org-notion-sync--put (state-file state record)
  (let* ((id (alist-get 'id record))
         (new (cons record (cl-remove id state :key (lambda (item) (alist-get 'id item))
                                      :test #'equal))))
    (org-notion-sync--save-state state-file new)
    new))

(defun org-notion-sync--record (state id)
  (and id (cl-find id state :key (lambda (item) (alist-get 'id item)) :test #'equal)))

(defun org-notion-sync--run (source make-iterator)
  (when org-notion-sync--job (user-error "An Org Notion sync is already running"))
  (let* ((file (org-notion-sync--state-file source))
         (token (org-notion-sync--token))
         (iterator (funcall make-iterator file)))
    (unless (executable-find "curl") (user-error "curl is required"))
    (make-directory (file-name-directory file) t)
    (let ((create-lockfiles t)) (lock-file file))
    (setq org-notion-sync--job t)
    (org-notion-sync--step
     iterator token
     (lambda (err)
       (unwind-protect (let ((create-lockfiles t)) (unlock-file file))
         (setq org-notion-sync--job nil))
       (when err (message "Org Notion sync: %s" (error-message-string err)))))))

(defun org-notion-sync--root ()
  (let ((root (expand-file-name (or org-notion-sync-directory org-directory))))
    (when (file-remote-p root) (user-error "The Org sync directory must be local"))
    (file-name-as-directory (file-truename root))))

(defun org-notion-sync--visit (file function)
  (with-temp-buffer
    (insert-file-contents file)
    (when (eq buffer-file-coding-system 'no-conversion)
      (error "Cannot decode Org file"))
    (setq default-directory (file-name-directory file))
    (let ((source (buffer-string))
          (case-fold-search t)
          (org-inhibit-startup t)
          (org-element-use-cache nil))
      ;; Let Org read local TODO settings without following setup files.
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*#\\+SETUPFILE:" nil t)
        (replace-match "# Sync parser: " t t))
      (delay-mode-hooks (org-mode))
      (erase-buffer)
      (insert source)
      (funcall function (org-element-parse-buffer)))))

(defun org-notion-sync--file-id ()
  (goto-char (point-min))
  (org-entry-get nil "ID"))

(defun org-notion-sync--metadata (tree file)
  (let (tags title headers)
    (org-element-map tree 'keyword
		     (lambda (node)
		       (let ((parent (org-element-property :parent node)))
			 (when (and (eq (org-element-type parent) 'section)
				    (eq (org-element-type (org-element-property :parent parent)) 'org-data))
			   (pcase (org-element-property :key node)
			     ("FILETAGS" (setq tags (append tags (split-string
								  (org-element-property :value node)
								  "[:[:space:]]+" t))))
			     ("TITLE" (unless title (setq title (org-element-property :value node)))))))))
    (when (member "sync" tags)
      (org-element-map tree 'headline
		       (lambda (node)
			 (unless (or (org-element-property :commentedp node)
				     (member "noexport" (org-element-property :tags node)))
			   (when-let* ((id (org-element-property :ID node)))
			     (push id headers)))))
      (list :file file :id (org-notion-sync--file-id) :heading-ids headers
            :title (if (and title (not (string-blank-p title)))
                       title (file-name-base file))
            :fingerprint (secure-hash 'sha256 (current-buffer))))))

(defun org-notion-sync--scan (root)
  (unless (file-directory-p root) (user-error "Org sync directory does not exist"))
  (let (seen notes)
    (dolist (file (directory-files-recursively root "\\.org\\'" nil nil nil))
      (when (file-regular-p file)
        (let ((real (file-truename file)))
          (when (and (file-in-directory-p real root) (not (member real seen)))
            (push real seen)
            (condition-case err
                (when-let* ((note (org-notion-sync--visit
                                   real (lambda (tree) (org-notion-sync--metadata tree real)))))
                  (push note notes))
              (error (push (list :file real :scan-error (error-message-string err))
                           notes)))))))
    (nreverse notes)))

(defun org-notion-sync--url (page)
  (when-let* ((id (org-notion-sync--uuid page)))
    (concat "https://www.notion.so/" (string-replace "-" "" id))))

(defun org-notion-sync--targets (notes state)
  (let ((by-file (make-hash-table :test 'equal))
        (by-id (make-hash-table :test 'equal)))
    (dolist (note notes)
      (when-let* ((id (plist-get note :id))
                  (record (org-notion-sync--record state id))
                  (url (org-notion-sync--url (alist-get 'page record))))
        (puthash (plist-get note :file) url by-file)
        (dolist (key (cons id (plist-get note :heading-ids)))
          (puthash key (if (gethash key by-id) 'duplicate url) by-id))))
    (cons by-file by-id)))

(defun org-notion-sync--render (note targets)
  (let ((file (plist-get note :file)))
    (org-notion-sync--visit
     file
     (lambda (tree)
       (unless (equal (org-notion-sync--metadata tree file) note)
         (user-error "File changed while reading"))
       (org-notion-sync-render
        tree (lambda (type path)
               (let ((url
                      (if (equal type "id") (gethash path (cdr targets))
                        (let ((target (expand-file-name path (file-name-directory file))))
                          (unless (file-remote-p target)
                            (gethash (file-truename target) (car targets)))))))
                 (and (stringp url) url))))))))

(defun org-notion-sync--markers (id)
  (let ((key (secure-hash 'sha256 id)))
    (cons (concat "Org Sync Begin " key) (concat "Org Sync End " key))))

(defun org-notion-sync--wrap (id body)
  (pcase-let ((`(,start . ,end) (org-notion-sync--markers id)))
    (concat start "\n\n" (unless (string-empty-p body) (concat body "\n\n")) end)))

(defun org-notion-sync--range (response id)
  (let ((markdown (alist-get 'markdown response)))
    (unless (and (stringp markdown) (eq (alist-get 'truncated response) :false)
                 (not (alist-get 'unknown_block_ids response))
                 (not (alist-get 'warnings response)))
      (error "Incomplete Notion Markdown or update warnings"))
    (pcase-let* ((`(,start . ,end) (org-notion-sync--markers id))
                 (start-rx (concat "^" start "$"))
                 (end-rx (concat "^" end "$")))
      (unless (and (string-match start-rx markdown)
                   (let ((from (match-beginning 0))
                         (after (match-end 0)))
                     (and (not (string-match start-rx markdown after))
                          (string-match end-rx markdown)
                          (> (match-beginning 0) after)
                          (let ((to (match-end 0)))
                            (and (not (string-match end-rx markdown to))
                                 (setq markdown (substring markdown from to)))))))
        (error "Missing, duplicated or out-of-order sync markers"))
      markdown)))

(defun org-notion-sync--canonical (markdown)
  ;; Notion may emit CommonMark emphasis for equivalent v2 inline tags.
  ;; Preserve the precise returned text separately for compare-and-replace.
  (with-temp-buffer
    (insert (string-trim markdown))
    (goto-char (point-min))
    (let (fence)
      (while (not (eobp))
        (cond
         ((looking-at "\\([ \\t]*\\)\\(```+\\)")
          (let ((run (length (match-string 2))))
            (setq fence (if fence (and (< run fence) fence) run))))
         ((not fence)
          (let ((end (copy-marker (line-end-position)))
                inline)
            (while (re-search-forward
                    (rx (or (group (+ "`"))
                            (seq "<" (group (or "b" "i" "s")) ">"
                                 (group (+ (not (any "<>`\n"))))
                                 "</" (backref 2) ">")))
                    end t)
              (if-let* ((backticks (match-string 1)))
                  (cond ((not inline) (setq inline backticks))
                        ((equal inline backticks) (setq inline nil)))
                (unless inline
                  (let ((mark (pcase (match-string 2) ("b" "**") ("i" "*") ("s" "~~"))))
                    (replace-match (concat mark (match-string 3) mark) t t)))))
            (set-marker end nil))))
        (forward-line 1)))
    (buffer-string)))

(defun org-notion-sync--digest (text)
  (secure-hash 'sha256 text))

(defun org-notion-sync--local-digest (body)
  (org-notion-sync--digest (format "%d\n%s" org-notion-sync--render-version body)))

(defun org-notion-sync--find-property (properties key)
  (cl-find-if (lambda (field)
                (or (equal key (symbol-name (car field)))
                    (equal key (alist-get 'id (cdr field)))))
              properties))

(iter-defun org-notion-sync--schema (source property path-property)
	    (let* ((schema (org-notion-sync--http "GET" (concat "/data_sources/" source) nil t))
		   (properties (alist-get 'properties schema))
		   (title (cl-find "title" properties :key (lambda (field) (alist-get 'type (cdr field)))
				   :test #'equal))
		   (org-id (org-notion-sync--find-property properties property))
		   (path (and path-property (org-notion-sync--find-property properties path-property))))
	      (unless (and title org-id (equal (alist-get 'type (cdr org-id)) "rich_text")
			   (stringp (alist-get 'id (cdr title))) (stringp (alist-get 'id (cdr org-id))))
		(error "The Notion data source needs a Title and rich text %s property" property))
	      (when (and path-property
			 (or (not (equal (alist-get 'type (cdr path)) "rich_text"))
			     (not (stringp (alist-get 'id (cdr path))))
			     (equal (alist-get 'id (cdr path)) (alist-get 'id (cdr org-id)))))
		(error "The optional Notion path needs its own rich text property"))
	      (list (alist-get 'id (cdr title)) (alist-get 'id (cdr org-id)) (alist-get 'id (cdr path)))))

(iter-defun org-notion-sync--lookup (source property id)
	    (let ((path (concat "/data_sources/" source "/query"))
		  (filter `((property . ,property) (rich_text . ((equals . ,id)))))
		  pages next)
	      (while (let* ((body `((filter . ,filter) (page_size . 2)))
			    (response
			     (org-notion-sync--http
			      "POST" path (if next (cons (cons 'start_cursor next) body) body) t)))
		       (unless (and (equal (alist-get 'object response) "list")
				    (memq (alist-get 'has_more response) '(t :false)))
			 (error "Unexpected Notion query response"))
		       (setq pages (nconc pages (alist-get 'results response)))
		       (when (and (< (length pages) 2) (eq (alist-get 'has_more response) t))
			 (let ((cursor (alist-get 'next_cursor response)))
			   (unless (and (stringp cursor) (not (equal cursor next)))
			     (error "Invalid Notion query cursor"))
			   (setq next cursor)))))
	      (when (cdr pages) (error "Multiple Notion pages have this Org ID"))
	      (when-let* ((page (car pages)))
		(unless (and (equal (alist-get 'object page) "page")
			     (not (eq (alist-get 'in_trash page) t))
			     (not (eq (alist-get 'archived page) t))
			     (equal source (org-notion-sync--uuid
					    (alist-get 'data_source_id (alist-get 'parent page)))))
		  (error "Page unavailable or outside the configured data source"))
		(or (org-notion-sync--uuid (alist-get 'id page))
		    (error "Notion returned an invalid page ID")))))

(defun org-notion-sync--markdown-path (page)
  (concat "/pages/" page "/markdown"))

(iter-defun org-notion-sync--read-range (page id)
	    (org-notion-sync--range
	     (org-notion-sync--http "GET" (concat (org-notion-sync--markdown-path page)
						  "?markdown_version=v2") nil t)
	     id))

(defun org-notion-sync--page-path-value (page property)
  (let ((field (org-notion-sync--find-property (alist-get 'properties page) property)))
    (unless (and field (equal (alist-get 'type (cdr field)) "rich_text"))
      (error "Notion page is missing its Org path property"))
    (mapconcat (lambda (item)
                 (or (alist-get 'plain_text item)
                     (alist-get 'content (alist-get 'text item))
                     (error "Notion returned an invalid Org path property")))
               (alist-get 'rich_text (cdr field)) "")))

(iter-defun org-notion-sync--plan-note (source schema note notes state targets)
	    (let* ((id (plist-get note :id))
		   (record (org-notion-sync--record state id))
		   (file (plist-get note :file))
		   (row (list :file file :note note)))
	      (condition-case err
		  (progn
		    (when (plist-get note :scan-error) (error "%s" (plist-get note :scan-error)))
		    (when id
		      (let ((duplicates (cl-remove-if-not
					 (lambda (candidate) (equal id (plist-get candidate :id)))
					 notes)))
			(when (cdr duplicates)
			  (error "Duplicate file ID: %s"
				 (mapconcat (lambda (item) (plist-get item :file)) duplicates ", ")))))
		    (let* ((render (org-notion-sync--render note targets))
			   (issues (plist-get render :issues))
			   (body (plist-get render :body))
			   (local (org-notion-sync--local-digest body))
			   (wanted (and id (org-notion-sync--wrap id body)))
			   (known-page (alist-get 'page record))
			   (pending (alist-get 'pending record))
			   (expected (alist-get 'expected record))
			   (previous (alist-get 'remote record))
			   (path-property (nth 2 schema))
			   (local-path (and path-property (file-relative-name file (org-notion-sync--root))))
			   (page (and id (not issues)
				      (iter-yield-from (org-notion-sync--lookup source (cadr schema) id))))
			   (remote (and page (iter-yield-from (org-notion-sync--read-range page id))))
			   (remote-hash (and remote (org-notion-sync--digest remote)))
			   (action
			    (cond
			     (issues 'blocked)
			     ((and known-page (not page)) 'missing)
			     ((and known-page (not (equal page known-page))) 'rebind)
			     ((and pending (not page)) 'unknown-create)
			     ((not page) 'create)
			     ((and pending
				   (equal (org-notion-sync--canonical remote)
					  (org-notion-sync--canonical expected)))
			      'recover)
			     ((and pending (not (equal remote-hash previous))) 'adopt)
			     ((not previous) 'adopt)
			     ((not (equal remote-hash previous)) 'conflict)
			     ((equal local (alist-get 'local record)) 'unchanged)
			     (t 'update)))
			   (remote-path
			    (when (and path-property (eq action 'unchanged))
			      (org-notion-sync--page-path-value
			       (org-notion-sync--http "GET" (concat "/pages/" page) nil t)
			       path-property))))
		      (when remote-path
			(cond
			 ((not (equal remote-path local-path)) (setq action 'update-path))
			 ((alist-get 'pending-path record) (setq action 'recover-path))))
		      (when (and remote (memq action '(update conflict))
				 (string-match-p (rx "<span" (+ space) (* nonl) "discussion-urls=")
						 remote))
			(setq action 'blocked
			      issues (list "Notion comments are attached to the managed text")))
		      (append row (list :action action :page (or page known-page)
					:record record :remote remote :wanted wanted
					:body body :local local :issues issues
					:local-path local-path :remote-path remote-path
					:unresolved (plist-get render :unresolved)))))
		(error (append row (list :action 'blocked :page (alist-get 'page record)
					 :issues (list (error-message-string err))))))))

(defun org-notion-sync--read-current-note (note)
  (let* ((file (plist-get note :file))
         (buffer (find-buffer-visiting file)))
    (when (and buffer (buffer-modified-p buffer))
      (user-error "Save local edits and preview again"))
    (unless (and (equal file (file-truename file))
                 (equal note (org-notion-sync--visit
                              file (lambda (tree) (org-notion-sync--metadata tree file)))))
      (user-error "Org file changed. Preview again"))))

(defun org-notion-sync--assign-id (note)
  (org-notion-sync--read-current-note note)
  (let ((enable-local-variables nil)
        (enable-local-eval nil)
        (file (plist-get note :file)))
    (with-current-buffer (find-file-noselect file)
      (unless (and (not (buffer-modified-p)) (verify-visited-file-modtime)
                   (equal (plist-get note :fingerprint) (secure-hash 'sha256 (current-buffer))))
        (user-error "Org file changed. Preview again"))
      (save-restriction
        (widen)
        (save-excursion
          (goto-char (point-min))
          (let ((id (org-id-get-create)))
            (save-buffer)
            id))))))

(defun org-notion-sync--property (type value)
  (list (cons type (vector `((type . "text") (text . ((content . ,value))))))))

(defun org-notion-sync--create-body (source schema id title wanted path)
  (when (or (> (length title) 2000) (> (length id) 2000))
    (user-error "Notion title or Org ID is longer than 2000 characters"))
  (let ((properties (make-hash-table :test 'equal)))
    (puthash (car schema) (org-notion-sync--property 'title title) properties)
    (puthash (cadr schema) (org-notion-sync--property 'rich_text id) properties)
    (when path
      (when (> (length path) 2000) (user-error "Notion Org path is longer than 2000 characters"))
      (puthash (nth 2 schema) (org-notion-sync--property 'rich_text path) properties))
    `((parent . ((type . "data_source_id") (data_source_id . ,source)))
      (properties . ,properties) (markdown_version . "v2") (markdown . ,wanted))))

(defun org-notion-sync--confirmed (id file page local remote)
  `((id . ,id) (file . ,file) (page . ,page) (local . ,local)
    (remote . ,(org-notion-sync--digest remote))
    (synced . ,(format-time-string "%Y-%m-%d %H:%M:%S %z"))))

(iter-defun org-notion-sync--apply-path (schema state-file state row)
	    (let* ((record (copy-alist (plist-get row :record)))
		   (page (plist-get row :page))
		   (property (nth 2 schema))
		   (path (plist-get row :local-path))
		   (properties (make-hash-table :test 'equal)))
	      (when (> (length path) 2000) (user-error "Notion Org path is longer than 2000 characters"))
	      (puthash property (org-notion-sync--property 'rich_text path) properties)
	      (setf (alist-get 'pending-path record) path)
	      (setq state (org-notion-sync--put state-file state record))
	      (unless (equal path (org-notion-sync--page-path-value
				   (org-notion-sync--http "PATCH" (concat "/pages/" page)
							  `((properties . ,properties)))
				   property))
		(error "Notion returned a different Org path. Review the next preview"))
	      (setf (alist-get 'file record) (plist-get row :file))
	      (org-notion-sync--put state-file state (assq-delete-all 'pending-path record))))

(iter-defun org-notion-sync--apply-row (source schema state-file state row)
	    (let* ((note (plist-get row :note))
		   (file (plist-get row :file))
		   (action (plist-get row :action))
		   (record (plist-get row :record))
		   (remote (plist-get row :remote))
		   (page (plist-get row :page))
		   (local (plist-get row :local))
		   (id (plist-get note :id)))
	      (org-notion-sync--read-current-note note)
	      (cond
	       ((eq action 'update-path)
		(iter-yield-from (org-notion-sync--apply-path schema state-file state row)))
	       ((eq action 'recover-path)
		(let ((confirmed (assq-delete-all 'pending-path (copy-alist record))))
		  (setf (alist-get 'file confirmed) file)
		  (org-notion-sync--put state-file state confirmed)))
	       ((memq action '(adopt recover rebind))
		(org-notion-sync--put
		 state-file state
		 (org-notion-sync--confirmed
		  id file page
		  (if (eq action 'recover) (alist-get 'wanted-local record)
		    (when (equal (org-notion-sync--canonical remote)
				 (org-notion-sync--canonical (plist-get row :wanted)))
		      local))
		  remote)))
	       (t
		(unless id
		  (setq id (org-notion-sync--assign-id note))
		  (when (iter-yield-from (org-notion-sync--lookup source (cadr schema) id))
		    (error "New Org ID already exists on Notion. Preview again"))
		  (let ((saved (org-notion-sync--visit file (lambda (tree) (org-notion-sync--metadata tree file)))))
		    (unless (and (equal id (plist-get saved :id))
				 (equal (plist-get note :title) (plist-get saved :title)))
		      (error "Org file changed while saving. Preview again"))
		    (let* ((targets (org-notion-sync--targets (org-notion-sync--scan (org-notion-sync--root)) state))
			   (render (org-notion-sync--render saved targets)))
		      (unless (and (not (plist-get render :issues))
				   (equal local (org-notion-sync--local-digest (plist-get render :body))))
			(error "Org content changed while saving. Preview again")))
		    (org-notion-sync--read-current-note saved)))
		(let* ((wanted (org-notion-sync--wrap id (plist-get row :body)))
		       (creating (memq action '(create unknown-create)))
		       (body (if creating
				 (org-notion-sync--create-body source schema id (plist-get note :title) wanted
							       (plist-get row :local-path))
			       `((type . "update_content") (markdown_version . "v2")
				 (update_content
				  . ((content_updates
				      . [((old_str . ,remote) (new_str . ,wanted))]))))))
		       (pending `((id . ,id) (file . ,file) (page . ,page)
				  (local . ,(alist-get 'local record))
				  (remote . ,(and remote (org-notion-sync--digest remote)))
				  (pending . ,(if creating "create" "update"))
				  (wanted-local . ,local) (expected . ,wanted))))
		  (setq state (org-notion-sync--put state-file state pending))
		  (condition-case err
		      (if creating
			  (let ((created (org-notion-sync--http "POST" "/pages" body)))
			    (setq page (or (org-notion-sync--uuid (alist-get 'id created))
					   (error "Notion did not return a page ID")))
			    (setf (alist-get 'page pending) page)
			    (setq state (org-notion-sync--put state-file state pending))
			    (setq remote (iter-yield-from (org-notion-sync--read-range page id)))
			    (unless (equal (org-notion-sync--canonical wanted)
					   (org-notion-sync--canonical remote))
			      (error "Notion rendered different Markdown. Review the next preview")))
			(let ((updated
			       (org-notion-sync--range
				(org-notion-sync--http "PATCH" (org-notion-sync--markdown-path page) body)
				id)))
			  (when (and (equal updated remote)
				     (not (equal (org-notion-sync--canonical updated)
						 (org-notion-sync--canonical wanted))))
			    (error "Notion returned the previous Markdown. Review the next preview"))
			  (setq remote updated)))
		    (org-notion-sync-http-error
		     ;; Once creation returns a page ID, a failing verification read
		     ;; cannot establish whether the write succeeded.
		     (when (and (memq (nth 2 err) '(400 401 403 404 429))
				(or (not creating) (not page)))
		       (if record
			   (org-notion-sync--put state-file state record)
			 (org-notion-sync--save-state state-file (delq pending state))))
		     (signal (car err) (cdr err))))
		  (org-notion-sync--put state-file state
					(org-notion-sync--confirmed id file page local remote)))))))

(defun org-notion-sync--destination ()
  (list (org-notion-sync--source) (org-notion-sync--root)
        org-notion-sync-org-id-property org-notion-sync-org-path-property))

(defun org-notion-sync--usually-applicable-p (row)
  (memq (plist-get row :action) '(create update recover update-path recover-path)))

(define-derived-mode org-notion-sync-mode special-mode "Org-Notion-Sync"
  "Display the Org to Notion sync plan."
  (keymap-local-set "a" #'org-notion-sync-apply)
  (keymap-local-set "d" #'org-notion-sync-show-change)
  (keymap-local-set "RET" #'org-notion-sync-open-org)
  (keymap-local-set "n" #'org-notion-sync-open-notion)
  (keymap-local-set "g" #'org-notion-sync-preview))

(defun org-notion-sync--show (destination rows &optional status)
  (let ((buffer (get-buffer-create org-notion-sync--dashboard)))
    (with-current-buffer buffer
      (org-notion-sync-mode)
      (let ((inhibit-read-only t)
            (root (nth 1 destination)))
        (erase-buffer)
        (setq org-notion-sync--plan (unless status rows)
              org-notion-sync--plan-destination destination)
        (insert (format "Data source %s\n%s\n\n" (car destination) root))
        (insert (if status "g  Preview   RET  Open Org   n  Open Notion\n\n"
                  "a  Apply   d  View change   RET  Open Org   n  Open Notion   g  Refresh\n\n"))
        (unless rows (insert "No sync-tagged files or saved entries.\n"))
        (dolist (row rows)
          (let ((start (point)))
            (insert (format "%-16s %s\n" (plist-get row :action)
                            (file-relative-name (plist-get row :file) root)))
            (when (and (eq (plist-get row :action) 'create)
                       (not (plist-get (plist-get row :note) :id)))
              (insert "  A file-level Org ID will be added on apply.\n"))
            (when (memq (plist-get row :action) '(update-path recover-path))
              (insert (format "  Org path: %s → %s\n" (plist-get row :remote-path)
                              (plist-get row :local-path))))
            (dolist (issue (plist-get row :issues)) (insert "  " issue "\n"))
            (when (> (or (plist-get row :unresolved) 0) 0)
              (insert (format "  Unresolved links: %d\n" (plist-get row :unresolved))))
            (add-text-properties start (point) (list 'org-notion-sync-row row))))
        (goto-char (point-min))))
    (display-buffer buffer)))

(defun org-notion-sync--row-at-point ()
  (or (get-text-property (point) 'org-notion-sync-row)
      (user-error "Move point to a sync entry")))

(defun org-notion-sync-open-org ()
  "Open the Org file at point."
  (interactive)
  (let ((file (plist-get (org-notion-sync--row-at-point) :file)))
    (unless (file-regular-p file) (user-error "Org file is unavailable"))
    (find-file file)))

(defun org-notion-sync-open-notion ()
  "Open the Notion page at point."
  (interactive)
  (browse-url (or (org-notion-sync--url (plist-get (org-notion-sync--row-at-point) :page))
                  (user-error "No known Notion page"))))

(defun org-notion-sync-show-change ()
  "Display a unified Markdown diff for the entry at point."
  (interactive)
  (let* ((row (org-notion-sync--row-at-point))
         (old (make-temp-file "notion-current-"))
         (new (make-temp-file "org-proposed-"))
         (buffer (get-buffer-create "*Org Notion Sync Change*"))
         (coding-system-for-write 'utf-8-unix))
    (unwind-protect
        (progn
          (write-region (concat (plist-get row :remote) "\n") nil old nil 'silent)
          (write-region (concat (or (plist-get row :wanted) (plist-get row :body)) "\n")
                        nil new nil 'silent)
          (diff-no-select old new '("-u" "-L" "Notion" "-L" "Org") t buffer)
          (with-current-buffer buffer
            (let ((inhibit-read-only t))
              (goto-char (point-min))
              (insert (format "%s  %s\n\n" (plist-get row :action) (plist-get row :file)))
              (special-mode)))
          (display-buffer buffer))
      (delete-file old)
      (delete-file new))))

(iter-defun org-notion-sync--preview-job (destination state-file)
	    (pcase-let* ((`(,source ,root ,property ,path-property) destination)
			 (state (org-notion-sync--read-state state-file))
			 (notes (org-notion-sync--scan root))
			 (schema (and notes (iter-yield-from (org-notion-sync--schema source property path-property))))
			 (targets (org-notion-sync--targets notes state))
			 (rows nil))
	      (dolist (note notes)
		(push (iter-yield-from (org-notion-sync--plan-note source schema note notes state targets))
		      rows))
	      (org-notion-sync--show destination (nreverse rows))))

(defun org-notion-sync-preview ()
  "Preview the Org files with the sync FILETAGS tag."
  (interactive)
  (let ((destination (org-notion-sync--destination)))
    (org-notion-sync--run
     (car destination)
     (lambda (file) (org-notion-sync--preview-job destination file)))))

(iter-defun org-notion-sync--apply-job (destination state-file selected)
	    (pcase-let* ((`(,source ,root ,property ,path-property) destination)
			 (schema (iter-yield-from (org-notion-sync--schema source property path-property)))
			 (state (org-notion-sync--read-state state-file))
			 (notes (org-notion-sync--scan root))
			 ;; Keep the same link resolutions that the preview showed.
			 (targets (org-notion-sync--targets notes state))
			 (count 0)
			 (results nil)
			 (failed 0))
	      (dolist (expected selected)
		(let* ((file (plist-get expected :file))
		       (note (cl-find file notes :key (lambda (item) (plist-get item :file)) :test #'equal)))
		  (condition-case err
		      (progn
			(unless (equal destination (org-notion-sync--destination))
			  (user-error "Sync destination changed. Preview again"))
			(unless note (user-error "File no longer has the sync tag"))
			(let ((row (iter-yield-from
				    (org-notion-sync--plan-note source schema note notes state targets))))
			  (unless (equal row expected) (user-error "Sync plan changed. Preview again"))
			  (setq state (iter-yield-from
				       (org-notion-sync--apply-row source schema state-file state row)))
			  (push (list :file file :action 'applied
				      :page (alist-get 'page
						       (cl-find file state
								:key (lambda (item) (alist-get 'file item))
								:test #'equal)))
				results)
			  (cl-incf count)))
		    (error
		     (setq state (org-notion-sync--read-state state-file))
		     (push (list :file file :action 'failed :page (plist-get expected :page)
				 :issues (list (error-message-string err)))
			   results)
		     (cl-incf failed)))))
	      (org-notion-sync--show destination (nreverse results) t)
	      (message "Org Notion sync: %d applied, %d failed" count failed)))

(defun org-notion-sync-apply ()
  "Apply a reviewed sync plan for one file or all ready files."
  (interactive)
  (let* ((buffer (get-buffer org-notion-sync--dashboard))
         (rows (and buffer (buffer-local-value 'org-notion-sync--plan buffer)))
         (destination (org-notion-sync--destination))
         (current (and (eq (current-buffer) buffer)
                       (get-text-property (point) 'org-notion-sync-row)))
         (choices (cl-remove-if-not
                   (lambda (row) (or (org-notion-sync--usually-applicable-p row)
                                     (memq (plist-get row :action)
                                           '(adopt rebind conflict unknown-create))))
                   rows))
         (ready (cl-remove-if-not #'org-notion-sync--usually-applicable-p choices)))
    (unless (and buffer (equal destination (buffer-local-value 'org-notion-sync--plan-destination buffer)))
      (user-error "Run org-notion-sync-preview first"))
    (unless choices (user-error "There are no changes ready for review"))
    (let* ((menu (mapcar (lambda (row) (cons (file-relative-name (plist-get row :file)
								 (nth 1 destination)) row))
                         choices))
           (all "All ready files")
           (choice (unless (memq current choices)
                     (completing-read "Apply to: " (if ready (cons all menu) menu) nil t)))
           (selected (cond ((memq current choices) (list current))
                           ((equal choice all) ready)
                           (t (list (cdr (assoc choice menu))))))
           (action (plist-get (car selected) :action)))
      (unless (yes-or-no-p
               (pcase action
                 ('adopt "Use the displayed Notion content as the sync baseline? ")
                 ('rebind "Link the Org file to the displayed Notion page and use it as the baseline? ")
                 ('conflict "Replace the displayed Notion edits with the Org version? ")
                 ('unknown-create "The previous creation is unconfirmed. Retry creating this page? ")
                 (_ (format "Apply %d reviewed sync change(s) to %s? "
                            (length selected) (car destination)))))
        (user-error "Sync cancelled"))
      (org-notion-sync--run
       (car destination)
       (lambda (file) (org-notion-sync--apply-job destination file selected))))))

(defun org-notion-sync-status ()
  "Display local sync records and their known Notion pages."
  (interactive)
  (pcase-let* ((`(,source ,root . ,_) (org-notion-sync--destination))
               (state (org-notion-sync--read-state (org-notion-sync--state-file source)))
               (notes (org-notion-sync--scan root))
               (rows
                (mapcar (lambda (record)
                          (let* ((id (alist-get 'id record))
                                 (note (cl-find id notes :key (lambda (item) (plist-get item :id))
                                                :test #'equal)))
                            (list :file (or (plist-get note :file) (alist-get 'file record))
                                  :page (alist-get 'page record)
                                  :action (cond ((not note) 'inactive)
                                                ((or (alist-get 'pending record)
                                                     (alist-get 'pending-path record)) 'pending)
                                                (t 'synced))
                                  :issues (when-let* ((date (alist-get 'synced record)))
                                            (list (concat "Last verified: " date))))))
                        state)))
    (org-notion-sync--show (org-notion-sync--destination) rows t)))

(provide 'org-notion-sync)
;;; org-notion-sync.el ends here
