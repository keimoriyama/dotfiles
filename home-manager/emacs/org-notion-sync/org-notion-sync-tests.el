;;; org-notion-sync-tests.el --- Tests for Org Notion sync -*- lexical-binding: t; -*-

(require 'ert)
(require 'org-notion-sync)

(defconst org-notion-sync-test--source "11111111-1111-1111-1111-111111111111")
(defconst org-notion-sync-test--page "22222222-2222-2222-2222-222222222222")
(defconst org-notion-sync-test--schema '("title" "org-id"))

(defmacro org-notion-sync-test--with-root (&rest body)
  `(let ((root (make-temp-file "org-notion-sync-test-" t))
         (org-id-track-globally nil))
     (unwind-protect (progn ,@body)
       (dolist (file (directory-files root t directory-files-no-dot-files-regexp))
         (when-let* ((buffer (find-buffer-visiting file)))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer))
         (delete-file file))
       (delete-directory root))))

(defun org-notion-sync-test--write (root name content)
  (let ((file (expand-file-name name root)))
    (write-region content nil file nil 'silent)
    file))

(defun org-notion-sync-test--record-note (root)
  (car (org-notion-sync--scan root)))

(defun org-notion-sync-test--run (iterator reply)
  (let (result)
    (condition-case end
        (while t (setq result (funcall reply (iter-next iterator result))))
      (iter-end-of-sequence (cdr end)))))

(defun org-notion-sync-test--markdown (value)
  `(:data ((markdown . ,value) (truncated . :false) (unknown_block_ids))))

(defun org-notion-sync-test--page ()
  `((object . "page") (id . ,org-notion-sync-test--page)
    (parent . ((data_source_id . ,org-notion-sync-test--source)))))

(defun org-notion-sync-test--query (&rest pages)
  `(:data ((object . "list") (results . ,pages) (has_more . :false))))

(defun org-notion-sync-test--plan (note notes state reply)
  (org-notion-sync-test--run
   (org-notion-sync--plan-note org-notion-sync-test--source
                             org-notion-sync-test--schema note notes state
                             (org-notion-sync--targets notes state))
   reply))

(ert-deftest org-notion-sync-only-explicit-file-tags-are-selected ()
  (org-notion-sync-test--with-root
   (let ((selected (org-notion-sync-test--write root "実験.org"
                                               "#+FILETAGS: :research:sync:\n本文\n")))
     (org-notion-sync-test--write root "similar.org" "#+FILETAGS: :syncing:\n")
     (org-notion-sync-test--write root "heading.org" "* Heading :sync:\n")
     (org-notion-sync-test--write root "quoted.org"
                                 "#+begin_src org\n#+FILETAGS: :sync:\n#+end_src\n")
     (org-notion-sync-test--write root "blockquote.org"
                                 "#+begin_quote\n#+FILETAGS: :sync:\n#+end_quote\n")
     (org-notion-sync-test--write root "external.org" "#+SETUPFILE: 実験.org\n")
     (should (equal (mapcar (lambda (item) (plist-get item :file))
                           (org-notion-sync--scan root))
                    (list (file-truename selected)))))))

(ert-deftest org-notion-sync-renders-and-excludes-notes ()
  (org-notion-sync-test--with-root
   (org-notion-sync-test--write
    root "work.org"
    (concat ":PROPERTIES:\n:ID: work\n:END:\n#+FILETAGS: :sync:\n"
            "#+TODO: DOING | DONE\n#+TITLE: 実験\n\n"
            "* DOING [#A] 実験 :work:\nDEADLINE: <2026-12-07 Mon>\n"
            ":LOGBOOK:\nsecret log\n:END:\n"
            "日本語 *太字* /斜体/ =code= [[https://example.com][参照]] "
            "[[file:/private/not-synced.org]]\n\n"
            "- [X] First\n  - Nested\n\n"
            "#+begin_src emacs-lisp :eval yes\n(error \"must not run\")\n#+end_src\n"
            "* COMMENT Private\nsecret comment\n* Hidden :noexport:\nsecret subtree\n"))
   (let* ((notes (org-notion-sync--scan root))
          (render (org-notion-sync--render (car notes) (org-notion-sync--targets notes nil)))
          (body (plist-get render :body)))
     (should (equal (plist-get (car notes) :id) "work"))
     (should-not (plist-get render :issues))
     (should (= (plist-get render :unresolved) 1))
     (dolist (part '("DOING" "DEADLINE" "日本語 <b>太字</b> <i>斜体</i> `code`"
                     "[参照](https://example.com)" "- [x] First\n  - Nested"
                     "(error \"must not run\")"))
       (should (string-search part body)))
     (dolist (part '("secret" "/private/" ":PROPERTIES:" "FILETAGS"))
       (should-not (string-search part body))))))

(ert-deftest org-notion-sync-refuses-unsupported-and-duplicate-ids ()
  (org-notion-sync-test--with-root
   (let ((text ":PROPERTIES:\n:ID: repeated\n:END:\n#+FILETAGS: :sync:\n"))
     (org-notion-sync-test--write root "table.org" (concat text "\n| a | b |\n"))
     (let* ((notes (org-notion-sync--scan root))
            (row (org-notion-sync-test--plan (car notes) notes nil #'ignore)))
       (should (eq (plist-get row :action) 'blocked))
       (should (string-match-p "unsupported table" (car (plist-get row :issues)))))
     (org-notion-sync-test--write root "copy.org" (concat text "\nCopy\n"))
     (let* ((notes (org-notion-sync--scan root))
            (row (org-notion-sync-test--plan (car notes) notes nil #'ignore)))
       (should (eq (plist-get row :action) 'blocked))
       (should (string-match-p "Duplicate file ID" (car (plist-get row :issues))))))))

(ert-deftest org-notion-sync-first-apply-assigns-id-and-writes-once ()
  (org-notion-sync-test--with-root
   (let* ((org-notion-sync-directory root)
          (file (org-notion-sync-test--write root "first.org"
                                             "#+FILETAGS: :sync:\n#+TITLE: 初回\n\n本文\n"))
          (notes (org-notion-sync--scan root))
          (row (org-notion-sync-test--plan (car notes) notes nil
                                          (lambda (_) (ert-fail "Unexpected query"))))
          (state-file (expand-file-name "state.json" root))
          sent)
     (should (eq (plist-get row :action) 'create))
     (should-not (plist-get (car notes) :id))
     (let ((state
            (org-notion-sync-test--run
             (org-notion-sync--apply-row org-notion-sync-test--source org-notion-sync-test--schema
                                        state-file nil row)
             (lambda (request)
               (pcase request
                 (`("POST" ,(pred (string-suffix-p "/query")) . ,_)
                  (org-notion-sync-test--query))
                 (`("POST" "/pages" ,body ,_)
                  (should-not sent)
                  (should (org-notion-sync--read-state state-file))
                  (setq sent (alist-get 'markdown body))
                  (should (string-search "本文" sent))
                  (list :data (org-notion-sync-test--page)))
                 (`("GET" . ,_) (org-notion-sync-test--markdown sent))
                 (_ (ert-fail request)))))))
       (let* ((notes (org-notion-sync--scan root))
              (note (car notes))
              (row (org-notion-sync-test--plan
                    note notes state
                    (lambda (request)
                      (if (equal (car request) "POST")
                          (org-notion-sync-test--query (org-notion-sync-test--page))
                        (org-notion-sync-test--markdown sent))))))
         (should (equal (plist-get note :id) (alist-get 'id (car state))))
         (should (eq (plist-get row :action) 'unchanged))))
     (when-let* ((buffer (find-buffer-visiting file))) (kill-buffer buffer)))))

(ert-deftest org-notion-sync-observes-remote-edits-and-updates-only-managed-range ()
  (org-notion-sync-test--with-root
   (let* ((file (org-notion-sync-test--write root "work.org"
                                             ":PROPERTIES:\n:ID: note\n:END:\n#+FILETAGS: :sync:\n\nNew\n"))
          (notes (org-notion-sync--scan root))
          (old (org-notion-sync--wrap "note" "Old"))
          (new (org-notion-sync--wrap "note" "New"))
          (record (org-notion-sync--confirmed
                   "note" file org-notion-sync-test--page
                   (org-notion-sync--local-digest "Old") old))
          (state (list record))
          (state-file (expand-file-name "state.json" root))
          (remote old)
          (reply (lambda (request)
                   (if (equal (car request) "POST")
                       (org-notion-sync-test--query (org-notion-sync-test--page))
                     (org-notion-sync-test--markdown (concat "Human notes\n\n" remote)))))
          (row (org-notion-sync-test--plan (car notes) notes state reply)))
     (should (eq (plist-get row :action) 'update))
     (setq remote (org-notion-sync--wrap "note" "External edit"))
     (should (eq (plist-get (org-notion-sync-test--plan (car notes) notes state reply) :action)
                 'conflict))
     (org-notion-sync-test--run
      (org-notion-sync--apply-row org-notion-sync-test--source org-notion-sync-test--schema
                                state-file state row)
      (lambda (request)
        (should (equal (car request) "PATCH"))
        (let* ((body (nth 2 request))
               (patch (elt (alist-get 'content_updates (alist-get 'update_content body)) 0)))
          (should (equal (alist-get 'old_str patch) old))
          (should (equal (alist-get 'new_str patch) new)))
        (org-notion-sync-test--markdown (concat "Human notes\n\n" new))))
     (org-notion-sync-test--write root "work.org" "No tag\n")
     (should-error (org-notion-sync--read-current-note (plist-get row :note)) :type 'user-error))))

(ert-deftest org-notion-sync-recovers-an-ambiguous-create ()
  (org-notion-sync-test--with-root
   (org-notion-sync-test--write root "note.org"
                               ":PROPERTIES:\n:ID: note\n:END:\n#+FILETAGS: :sync:\n\nText\n")
   (let* ((notes (org-notion-sync--scan root))
          (note (car notes))
          (state-file (expand-file-name "state.json" root))
          (row (org-notion-sync-test--plan note notes nil
                                         (lambda (_) (org-notion-sync-test--query))))
          created)
     (should-error
      (org-notion-sync-test--run
       (org-notion-sync--apply-row org-notion-sync-test--source org-notion-sync-test--schema
                                 state-file nil row)
       (lambda (request)
         (setq created (alist-get 'markdown (nth 2 request)))
         '(:error "Lost response")))
      :type 'org-notion-sync-http-error)
     (let ((state (org-notion-sync--read-state state-file)))
       (should (eq (plist-get (org-notion-sync-test--plan
                               note notes state (lambda (_) (org-notion-sync-test--query)))
                              :action)
                   'unknown-create))
       (should (eq (plist-get (org-notion-sync-test--plan
                               note notes state
                               (lambda (request)
                                 (if (equal (car request) "POST")
                                     (org-notion-sync-test--query (org-notion-sync-test--page))
                                   (org-notion-sync-test--markdown created))))
                              :action)
                   'recover))))))

(ert-deftest org-notion-sync-checks-markers-and-api-warnings ()
  (let ((text (org-notion-sync--wrap "note" "body")))
    (should (equal text (org-notion-sync--range
                         (plist-get (org-notion-sync-test--markdown
                                     (concat "unmanaged\n\n" text "\n\nunmanaged")) :data)
                         "note")))
    (should-error (org-notion-sync--range
                   (plist-get (org-notion-sync-test--markdown (concat text "\n" text)) :data)
                   "note"))
    (should-error (org-notion-sync--range
                   `((markdown . ,text) (truncated . :false) (warnings . (warning)))
                   "note"))))

(ert-deftest org-notion-sync-curl-sends-json-and-keeps-token-off-argv ()
  (org-notion-sync-test--with-root
   (let* ((curl (org-notion-sync-test--write
                 root "curl"
                 (concat "#!/bin/sh\n"
                         "case \"$*\" in *fake_token*) exit 1 ;; esac\n"
                         "config=$(cat)\n"
                         "case \"$config\" in *'Authorization: Bearer fake_token'*'日本語'*) ;; *) exit 2 ;; esac\n"
                         "printf 'HTTP/1.1 100 Continue\\r\\n\\r\\nHTTP/2 200\\r\\n"
                         "content-type: application/json\\r\\n\\r\\n{\"markdown\":\"日本語\"}'\n")))
          (exec-path (cons root exec-path))
          (process-environment (copy-sequence process-environment))
          response)
     (set-file-modes curl #o700)
     (setenv "PATH" (concat root ":" (getenv "PATH")))
     (org-notion-sync--request "fake_token" '("POST" "/pages" ((markdown . "日本語")))
                               (lambda (result) (setq response result)))
     (let ((deadline (+ (float-time) 5)))
       (while (and (not response) (< (float-time) deadline))
         (accept-process-output nil 0.05)))
     (should (equal (alist-get 'markdown (plist-get response :data)) "日本語")))))

(ert-deftest org-notion-sync-preview-diff-compares-the-reviewed-text ()
  (let ((row '(:file "/tmp/example.org" :action update :remote "Old" :wanted "New"))
        (dashboard (generate-new-buffer " *org-notion-sync-test-dashboard*")))
    (unwind-protect
        (progn
          (with-current-buffer dashboard
            (insert (propertize "entry" 'org-notion-sync-row row))
            (goto-char (point-min))
            (org-notion-sync-show-change))
          (with-current-buffer "*Org Notion Sync Change*"
            (should (string-search "-Old\n+New" (buffer-string)))))
      (kill-buffer dashboard)
      (when-let* ((diff-buffer (get-buffer "*Org Notion Sync Change*")))
        (kill-buffer diff-buffer)))))

(ert-deftest org-notion-sync-updates-an-opted-in-relative-path ()
  (org-notion-sync-test--with-root
   (let* ((org-notion-sync-directory root)
          (file (org-notion-sync-test--write root "moved.org"
                                             ":PROPERTIES:\n:ID: note\n:END:\n#+FILETAGS: :sync:\n\nText\n"))
          (notes (org-notion-sync--scan root))
          (remote (org-notion-sync--wrap "note" "Text"))
          (schema '("title" "org-id" "path-id"))
          (state-file (expand-file-name "state.json" root))
          (state (list (org-notion-sync--confirmed
                        "note" file org-notion-sync-test--page
                        (org-notion-sync--local-digest "Text") remote)))
          (page-result
           (lambda (path)
             `(:data ((properties
                       . ((Org\ Path . ((id . "path-id") (type . "rich_text")
                                       (rich_text . (((plain_text . ,path))))))))))))
          (row
           (org-notion-sync-test--run
            (org-notion-sync--plan-note org-notion-sync-test--source schema (car notes) notes state
                                      (org-notion-sync--targets notes state))
            (lambda (request)
              (cond ((equal (car request) "POST")
                     (org-notion-sync-test--query (org-notion-sync-test--page)))
                    ((string-search "/markdown" (cadr request))
                     (org-notion-sync-test--markdown remote))
                    (t (funcall page-result "previous.org")))))))
     (should (eq (plist-get row :action) 'update-path))
     (org-notion-sync-test--run
      (org-notion-sync--apply-row org-notion-sync-test--source schema state-file state row)
      (lambda (request)
        (should (equal (car request) "PATCH"))
        (should-not (string-search "/markdown" (cadr request)))
        (should (string-search "moved.org" (json-serialize (nth 2 request))))
        (should-not (string-search root (json-serialize (nth 2 request))))
        (funcall page-result "moved.org")))
     (should-not (alist-get 'pending-path (car (org-notion-sync--read-state state-file)))))))

(provide 'org-notion-sync-tests)
;;; org-notion-sync-tests.el ends here
