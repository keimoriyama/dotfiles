;;; marimo-tests.el --- Marimo Org contract tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(eval-and-compile
  (let ((directory (file-name-directory (or load-file-name buffer-file-name byte-compile-current-file))))
    (add-to-list 'load-path directory)
    ;; Load sources so a stale .elc never shadows the code under test.
    (load (expand-file-name "marimo-renderer.el" directory) nil t)
    (load (expand-file-name "marimo.el" directory) nil t)))

(defmacro marimo-test--buffer (&rest body)
  "Run BODY in a disposable notebook projection."
  (declare (indent 0))
  `(with-temp-buffer
     (marimo-mode)
     (setq-local buffer-file-name "/tmp/marimo-test.py")
     (setq marimo--document '(:version "1" :metadata #s(hash-table)
                                       :appOptions #s(hash-table) :header "" :cells []))
     (let ((inhibit-modification-hooks t))
       (marimo--insert '(:id "a" :name "first" :code "x = 41"))
       (marimo--insert '(:id "b" :name "second" :code "x + 1")))
     (unwind-protect (progn ,@body)
       (set-buffer-modified-p nil)
       (setq buffer-file-name nil))))

(ert-deftest marimo-mode-activation-renders-org-and-preserves-unsaved-edits ()
  (dolist (modified '(nil t))
    (with-temp-buffer
      (unwind-protect
          (progn
            (insert "import marimo\napp = marimo.App()\n")
            (setq buffer-file-name "/tmp/marimo-mode-entry.py")
            (set-buffer-modified-p modified)
            (let (synchronized)
              (cl-letf (((symbol-function 'marimo--connect) #'ignore)
                        ((symbol-function 'marimo--command)
                         (lambda (params)
                           (should (equal (plist-get params :source)
                                          "import marimo\napp = marimo.App()\n"))
                           '(:kind "success" :document
                                   (:version "1" :cells [(:id "a" :name "first" :code "x = 41")]))))
                        ((symbol-function 'marimo--sync) (lambda () (setq synchronized t))))
                (marimo-mode)
                (should synchronized)
                (should (derived-mode-p 'org-mode))
                (should (equal (plist-get (car (marimo--cells)) :code) "x = 41\n"))
                (should (eq modified (buffer-modified-p)))
                (goto-char (point-min))
                (search-forward "x = 41")
                (should-not (org-invisible-p))
                (goto-char (point-min))
                (search-forward "#+attr_marimo:")
                (should (org-invisible-p)))))
        (set-buffer-modified-p nil)
        (setq buffer-file-name nil)))))

(ert-deftest marimo-mode-invalid-notebook-preserves-source ()
  (with-temp-buffer
    (unwind-protect
        (progn
          (insert "not a notebook")
          (setq buffer-file-name "/tmp/marimo-invalid.py")
          (cl-letf (((symbol-function 'marimo--connect) #'ignore)
                    ((symbol-function 'marimo--command) (lambda (_) '(:kind "invalid-syntax"))))
            (should-error (marimo-mode) :type 'user-error)
            (should (equal (buffer-string) "not a notebook"))
            (should-not marimo--document)
            (fundamental-mode)
            (should (equal (buffer-string) "not a notebook"))))
      (set-buffer-modified-p nil)
      (setq buffer-file-name nil))))

(ert-deftest marimo-open-initializes-an-existing-unrendered-mode-buffer-once ()
  (with-temp-buffer
    (unwind-protect
        (progn
          (marimo-mode)
          (setq buffer-file-name "/tmp/marimo-recover.py")
          (insert "import marimo\napp = marimo.App()\n")
          (let ((buffer (current-buffer)) (connections 0))
            (cl-letf (((symbol-function 'find-file-noselect) (lambda (_) buffer))
                      ((symbol-function 'pop-to-buffer) #'ignore)
                      ((symbol-function 'marimo--connect) (lambda () (cl-incf connections)))
                      ((symbol-function 'marimo--command)
                       (lambda (_) '(:kind "success" :document
                                            (:version "1" :cells [(:id "a" :name "first" :code "42")]))))
                      ((symbol-function 'marimo--sync) #'ignore))
              (marimo-open buffer-file-name)
              (should (= (length (marimo--cells)) 1))
              (let ((ui (buffer-string)))
                (marimo-open buffer-file-name)
                (should (equal ui (buffer-string))))
              (should (= connections 1)))))
      (set-buffer-modified-p nil)
      (setq buffer-file-name nil))))

(ert-deftest marimo-cells-roundtrip-and-reject-duplicate-ids ()
  (marimo-test--buffer
    (should-not (org-element-map (org-element-parse-buffer) 'headline #'identity))
    (let ((cells (marimo--cells)))
      (should (equal (mapcar (lambda (c) (plist-get c :id)) cells) '("a" "b")))
      (should (equal (plist-get (car cells) :code) "x = 41\n"))
      (should (equal (plist-get (cadr cells) :name) "second")))
    (should (hash-table-p (plist-get (car (marimo--cells)) :config)))
    (goto-char (plist-get (cadr (marimo--cells)) :begin))
    (search-forward "\"id\":\"b\"")
    (let ((inhibit-read-only t))
      (replace-match "\"id\":\"a\"" t t))
    (should-error (marimo--cells) :type 'user-error)))

(ert-deftest marimo-source-quotes-org-delimiters ()
  (marimo-test--buffer
    (let ((inhibit-modification-hooks t))
      (marimo--insert '(:id "c" :name "strings" :code "text = '''\n#+end_src\n* heading\n'''")))
    (should (= (length (marimo--cells)) 3))
    (should (string-match-p "\n#\\+end_src\n" (plist-get (car (last (marimo--cells))) :code)))))

(ert-deftest marimo-wire-sync-retains-identity-without-saving ()
  (marimo-test--buffer
    (let ((marimo--connection 'fake) sent)
      (cl-letf (((symbol-function 'jsonrpc-notify)
                 (lambda (_ method params) (push (cons method params) sent))))
        (marimo--sync)
        (should (eq (caar sent) 'notebookDocument/didOpen))
        (should (= (length (plist-get (cdar sent) :cellTextDocuments)) 2))
        (marimo--sync)
        (should (= (length sent) 1))
        (let ((inhibit-modification-hooks t))
          (goto-char (point-min)) (search-forward "41") (replace-match "42"))
        (marimo--sync)
        (should (eq (caar sent) 'notebookDocument/didChange))
        (should (equal (plist-get (car (marimo--cells)) :id) "a"))
        (let ((buffer-file-name "/ssh:host:/tmp/a.py"))
          (should-error (marimo--uri) :type 'user-error))))))

(ert-deftest marimo-sync-deletion-reaches-live-kernel ()
  (marimo-test--buffer
    (let ((marimo--connection 'fake) command)
      (cl-letf (((symbol-function 'jsonrpc-notify) #'ignore)
                ((symbol-function 'marimo--command) (lambda (p) (setq command p))))
        (marimo--sync)
        (setq marimo--session "session")
        (let ((inhibit-read-only t)
              (inhibit-modification-hooks t))
          (goto-char (plist-get (cadr (marimo--cells)) :begin))
          (delete-region (point) (point-max)))
        (marimo--sync)
        (should (equal (plist-get command :kind) "delete-cell"))
        (should (equal (plist-get command :cellId) "b"))))))

(ert-deftest marimo-output-updates-replace-drawer-without-dirtying-source ()
  (marimo-test--buffer
    (set-buffer-modified-p nil)
    (puthash "a" '(:submitted "x = 41\n") marimo--outputs)
    (marimo--cell-output '(:cell_id "a" :status "running" :console []))
    (marimo--cell-output '(:cell_id "a" :output (:mimetype "text/plain" :data "old")))
    (marimo--cell-output '(:cell_id "a" :output (:mimetype "text/plain" :data "new") :status "idle"))
    (should-not (buffer-modified-p))
    (should (= (length (marimo--cells)) 2))
    (should-not (string-match-p "old" (buffer-string)))
    (should (= (how-many "^#\\+RESULTS:" (point-min) (point-max)) 1))
    (should (string-match-p "new" (buffer-string))))
  (marimo-test--buffer
    (set-buffer-modified-p t)
    (marimo--render "missing" nil)
    (should (buffer-modified-p))))

(ert-deftest marimo-rerender-removes-stray-result-drawers ()
  "Native rerendering removes complete and partial drawers left by earlier errors."
  (marimo-test--buffer
    (let ((state '(:output (:mimetype "text/plain" :data "new"))))
      (marimo--render "a" state)
      (goto-char (plist-get (cadr (marimo--cells)) :begin))
      (let ((inhibit-read-only t))
        (insert ":results:\n:results:\n"))
      (marimo--render "a" state)
      (should (= (how-many "^#\\+RESULTS:" (point-min) (point-max)) 1))
      (should (= (how-many "^:results:" (point-min) (point-max)) 1))
      (should (= (length (marimo--cells)) 2)))))

(ert-deftest marimo-console-reset-append-and-ignore-null-output ()
  (marimo-test--buffer
    (marimo--cell-output '(:cell_id "a" :output (:mimetype "text/plain" :data "value")))
    (marimo--cell-output '(:cell_id "a" :output nil :console (:mimetype "text/plain" :data "one")))
    (marimo--cell-output '(:cell_id "a" :console (:mimetype "text/plain" :data "two")))
    (should (= (length (plist-get (gethash "a" marimo--outputs) :console)) 2))
    (should (equal (plist-get (plist-get (gethash "a" marimo--outputs) :output) :data) "value"))
    (marimo--cell-output '(:cell_id "a" :console [] :stale_inputs t))
    (should-not (plist-get (gethash "a" marimo--outputs) :console))
    (should (plist-get (gethash "a" marimo--outputs) :stale))
    (marimo--cell-output '(:cell_id "a" :stale_inputs :json-false))
    (should-not (plist-get (gethash "a" marimo--outputs) :stale))))

(ert-deftest marimo-results-do-not-corrupt-undo-of-following-cell ()
  (marimo-test--buffer
    (buffer-enable-undo)
    (setq buffer-undo-list nil)
    (goto-char (plist-get (cadr (marimo--cells)) :begin))
    (search-forward "x + 1")
    (replace-match "x + 2")
    (undo-boundary)
    (marimo--render "a" '(:status "idle" :output (:mimetype "text/plain" :data "result")))
    (let ((records buffer-undo-list) (buffer-undo-list t))
      (when (null (car records)) (pop records))
      (setq records (primitive-undo 1 records))
      (should (equal (plist-get (cadr (marimo--cells)) :code) "x + 2\n"))
      (when (null (car records)) (pop records))
      (primitive-undo 1 records)
      (should (equal (plist-get (cadr (marimo--cells)) :code) "x + 1\n")))))

(ert-deftest marimo-notifications-are-isolated-by-notebook-and-session ()
  (marimo-test--buffer
    (setq marimo--session "current" marimo--retired-sessions '("old"))
    (dolist (params (list
                     (list :notebookUri "file:///other.py" :sessionId "current")
                     (list :notebookUri (marimo--uri) :sessionId "old")
                     (list :notebookUri (marimo--uri) :sessionId "unrelated")))
      (marimo--notification 'marimo/kernelNotification
                            (append params '(:notification (:op "cell-op" :cell_id "a" :status "running")))))
    (should (= (hash-table-count marimo--outputs) 0))
    (marimo--notification 'marimo/kernelNotification
                          (list :notebookUri (marimo--uri) :sessionId "current"
                                :notification '(:op "cell-op" :cell_id "a" :status "running")))
    (should (equal (plist-get (gethash "a" marimo--outputs) :status) "running"))))

(defun marimo-test--table-html (rows)
  "Return mo.ui.table HTML whose first page is ROWS."
  (let ((attribute (lambda (value)
                     (replace-regexp-in-string
                      "'" "&#39;"
                      (replace-regexp-in-string
                       "\"" "&quot;" (replace-regexp-in-string "&" "&amp;" value))))))
    (format "<marimo-ui-element object-id='a-0' random-id='r1'><marimo-table data-initial-value='[]' data-label='%s' data-data='%s' data-total-rows='3' data-page-size='2' data-selection='&quot;single&quot;'></marimo-table></marimo-ui-element>"
            (funcall attribute (json-serialize "<span>Pick | one</span>"))
            (funcall attribute (json-serialize (json-serialize (vconcat rows)))))))

(ert-deftest marimo-multiple-tables-use-official-renderer ()
  "Multiple table elements are all shown by the official renderer."
  (let* ((html (marimo-test--table-html '((:name "one" :n 1))))
         (start (string-match "<marimo-table " html))
         (table (progn
                  (string-match "</marimo-table>" html)
                  (substring html start (match-end 0))))
         (data (replace-regexp-in-string
                "</marimo-ui-element>\\'" (concat table "</marimo-ui-element>") html))
         (output (list :mimetype "text/html" :data data)))
    (marimo-test--buffer
      (let (rendered native)
        (cl-letf (((symbol-function 'marimo-renderer-render)
                   (lambda (id state) (setq rendered (list id state))))
                  ((symbol-function 'marimo--render-native)
                   (lambda (&rest _) (setq native t))))
          (marimo--render "a" (list :output output))
          (should (equal rendered (list "a" (list :output output))))
          (should-not native))))))

(ert-deftest marimo-single-table-uses-official-renderer ()
  "A single mo.ui.table also uses the official interactive renderer."
  (let ((output (list :mimetype "text/html"
                      :data (marimo-test--table-html '((:name "one" :n 1))))))
    (marimo-test--buffer
      (let (rendered native)
        (cl-letf (((symbol-function 'marimo-renderer-render)
                   (lambda (id state) (setq rendered (list id state))))
                  ((symbol-function 'marimo--render-native)
                   (lambda (&rest _) (setq native t))))
          (marimo--render "a" (list :output output))
          (should (equal rendered (list "a" (list :output output))))
          (should-not native))))))

(ert-deftest marimo-formatting-is-safe-and-supports-html-tables ()
  (should (equal (marimo--format-output nil) ""))
  (should (string-match-p ",#\\+end_example" (marimo--example "#+end_example\n* attack")))
  (should (equal (marimo--example "\n") ""))
  (should (string-match-p ",:END:" (marimo--example ":END:")))
  (when (fboundp 'libxml-parse-html-region)
    (should (string-match-p "| a | 42 |"
                            (marimo--format-output
                             '(:mimetype "text/html" :data "<table><tr><td>a</td><td>42</td></tr></table>")))))
  (should (string-match-p "division" (marimo--format-output
                                      '(:channel "marimo-error" :data [(:msg "division by zero")])))))

(ert-deftest marimo-images-are-local-and-content-addressed ()
  (marimo-test--buffer
    (unwind-protect
        (let ((link (marimo--image "image/png" "aGVsbG8=")))
          (should (equal link (marimo--image "image/png" "aGVsbG8=")))
          (should (equal link (marimo--image "image/png" "data:image/png;base64,aGVsbG8%3D")))
          (should (= (length (directory-files marimo--assets nil "\\.png$")) 1))
          (should-error (marimo--image "image/png" "data:image/png;base64"))
          (should-error (marimo--image "image/unknown" "AA=="))
          (should-error (marimo--image "image/png" "%%%")))
      (when marimo--assets (delete-directory marimo--assets t)))))

(ert-deftest marimo-save-writes-python-and-preserves-source-on-failure ()
  (marimo-test--buffer
    (let ((buffer-file-name (make-temp-file "marimo-save-" nil ".py")) command)
      (unwind-protect
          (progn
            (set-visited-file-modtime)
            (cl-letf (((symbol-function 'marimo--command)
                       (lambda (p) (setq command p) '(:source "# native Python\n"))))
              (should (marimo--save))
              (should (equal (plist-get command :kind) "print-notebook"))
              (should (= (length (plist-get (plist-get command :document) :cells)) 2))
              (let ((file buffer-file-name))
                (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                               "# native Python\n"))))
            (cl-letf (((symbol-function 'verify-visited-file-modtime) (lambda (_) nil)))
              (should-error (marimo--save) :type 'user-error)))
        (delete-file buffer-file-name)))))

(ert-deftest marimo-execution-uses-cells-and-preserves-python-environment ()
  (marimo-test--buffer
    (let ((marimo--connection 'fake) payload)
      (cl-letf (((symbol-function 'marimo--python) (lambda () "/venv/bin/python"))
                ((symbol-function 'marimo--ensure-connected) #'ignore)
                ((symbol-function 'jsonrpc-async-request)
                 (lambda (_ method params &rest _callbacks)
                   (should (eq method 'marimo/command)) (setq payload params))))
        (marimo--execute (list (car (marimo--cells))))
        (should (equal (plist-get payload :executable) "/venv/bin/python"))
        (should (= (length (plist-get payload :cells)) 1))
        (should-error (marimo--execute nil) :type 'user-error)))
    (goto-char (point-min))
    (let ((inhibit-read-only t))
      (insert "Outside cell\n\n"))
    (goto-char (point-min))
    (should-error (marimo-run-cell) :type 'user-error)
    (should-error (marimo-interrupt) :type 'user-error)))

(ert-deftest marimo-server-uses-kernel-marimo-version ()
  (let* ((user-emacs-directory (make-temp-file "marimo-emacs-" t))
         (process-environment '("PATH=/bin")))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'marimo--kernel-marimo-version) (lambda () "0.25.2")))
            (let ((override (string-remove-prefix
                             "UV_OVERRIDE=" (car (marimo--server-environment)))))
              (should (equal (with-temp-buffer (insert-file-contents override) (buffer-string))
                             "marimo-base==0.25.2\n"))))
          (cl-letf (((symbol-function 'marimo--kernel-marimo-version) #'ignore))
            (should (equal (marimo--server-environment) '("PATH=/bin")))))
      (delete-directory user-emacs-directory t))))

(ert-deftest marimo-kernel-lifecycle-does-not-conflate-interrupt-and-restart ()
  (marimo-test--buffer
    (let ((marimo--session "old") commands)
      (cl-letf (((symbol-function 'marimo--command)
                 (lambda (p) (push p commands) '(:sessions [])))
                ((symbol-function 'marimo--sync) #'ignore)
                ((symbol-function 'marimo--python) (lambda () "/python")))
        (marimo-interrupt)
        (should (equal marimo--session "old"))
        (should (equal (plist-get (car commands) :kind) "interrupt"))
        (marimo-restart-kernel)
        (should (member "old" marimo--retired-sessions))
        (should (cl-find "restart-session" commands :key (lambda (p) (plist-get p :kind)) :test #'equal))
        (setq marimo--session "new")
        (marimo-stop)
        (should-not marimo--session)
        (should (member "new" marimo--retired-sessions))))))

(ert-deftest marimo-server-shutdown-disposes-rich-output ()
  "Server shutdown disposes rich output and marks the kernel disconnected."
  (marimo-test--buffer
    (setq marimo--status "running"
          marimo--executing t
          marimo-renderer--widgets (make-hash-table :test #'equal))
    (puthash "a" nil marimo-renderer--widgets)
    (let (disposed)
      (cl-letf (((symbol-function 'marimo-renderer--dispose)
                 (lambda (id) (push id disposed))))
        (marimo--on-server-shutdown))
      (should (equal disposed '("a")))
      (should-not marimo--executing)
      (should (equal marimo--status "disconnected")))))

(ert-deftest marimo-source-and-mode-exit-preserve-python-or-fail-without-erasing ()
  (marimo-test--buffer
    (cl-letf (((symbol-function 'marimo--command) (lambda (_) '(:source "x = 1\n"))))
      (let ((modified (buffer-modified-p)))
        (marimo--leave)
        (should (equal (buffer-string) "x = 1\n"))
        (should (eq modified (buffer-modified-p))))))
  (marimo-test--buffer
    (let ((before (buffer-string)))
      (cl-letf (((symbol-function 'marimo--command) (lambda (_) '(:source nil))))
        (should-error (marimo--leave) :type 'user-error)
        (should (equal before (buffer-string)))))))

(ert-deftest marimo-only-code-body-is-user-editable ()
  "Direct writes outside a Python body fail, while result replacement keeps working."
  (marimo-test--buffer
    (let ((before (buffer-string)))
      (goto-char (point-min))
      (should-error (insert "outside") :type 'error)
      (goto-char (plist-get (car (marimo--cells)) :begin))
      (should-error (insert "outside") :type 'error)
      (should (equal (buffer-string) before)))
    (goto-char (point-min))
    (search-forward "x = 41")
    (goto-char (match-beginning 0))
    (insert "prefix ")
    (should (string-match-p "prefix x = 41" (buffer-string)))
    (marimo--render "a" '(:output (:mimetype "text/plain" :data "42")))
    (should (= (how-many "^#\\+RESULTS:" (point-min) (point-max)) 1))))

(ert-deftest marimo-new-cell-body-is-editable ()
  "A newly inserted cell leaves point where Python code can be written."
  (marimo-test--buffer
    (marimo-insert-cell)
    (insert "z = 1")
    (should (equal (plist-get (car (last (marimo--cells))) :code) "z = 1\n"))))

(ert-deftest marimo-insertion-and-execution-guards ()
  (marimo-test--buffer
    (marimo-insert-cell)
    (should (= (length (marimo--cells)) 3))
    (should (= (length (delete-dups (mapcar (lambda (c) (plist-get c :id)) (marimo--cells)))) 3))
    (let ((marimo--executing t))
      (should-error (marimo--execute (marimo--cells)) :type 'user-error))
    (let ((marimo-python-command "/missing/marimo-python"))
      (should-error (marimo--python) :type 'user-error))))

(ert-deftest marimo-old-headings-migrate-without-changing-code-or-results ()
  (with-temp-buffer
    (marimo-mode)
    (insert "* first\n:PROPERTIES:\n:MARIMO_ID: a\n:MARIMO_NAME: first\n:MARIMO_CONFIG: {}\n:END:\n#+begin_src python\nx = 41\n#+end_src\n\n* second\n:PROPERTIES:\n:MARIMO_ID: b\n:MARIMO_NAME: second\n:MARIMO_CONFIG: {}\n:END:\n#+begin_src python\nx + 1\n#+end_src\n\n#+RESULTS:\n:results:\n42\n:end:\n")
    (goto-char (point-min))
    (search-forward "42")
    (let* ((marker (copy-marker (- (point) 2)))
           (overlay (make-overlay marker (+ marker 2))))
      (overlay-put overlay 'display '(space :width 10))
      (set-buffer-modified-p nil)
      (let ((cells (marimo--cells)))
        (should (equal (mapcar (lambda (cell) (plist-get cell :id)) cells) '("a" "b")))
        (should (equal (mapcar (lambda (cell) (plist-get cell :code)) cells) '("x = 41\n" "x + 1\n")))
        (should-not (org-element-map (org-element-parse-buffer) 'headline #'identity))
        (should-not (buffer-modified-p))
        (should (equal (buffer-substring-no-properties marker (+ marker 2)) "42"))
        (should (overlay-buffer overlay))
        (let ((before (buffer-string)))
          (marimo--cells)
          (should (equal before (buffer-string))))))))

(ert-deftest marimo-metadata-hiding-does-not-hide-previous-results ()
  (marimo-test--buffer
    (marimo--render "a" '(:output (:mimetype "text/plain" :data "visible result")))
    (goto-char (point-min))
    (search-forward "visible result")
    (should-not (invisible-p (1- (point))))
    (should (= (length (marimo--cells)) 2))))

(ert-deftest marimo-narrowing-does-not-delete-other-cells ()
  (marimo-test--buffer
    (goto-char (point-min))
    (narrow-to-region (point-min) (plist-get (cadr (marimo--cells)) :begin))
    (should (= (length (marimo--cells)) 2))
    (marimo--render "b" '(:status "idle" :output (:mimetype "text/plain" :data "42")))
    (should (buffer-narrowed-p))
    (widen)
    (should (= (length (marimo--cells)) 2))
    (should (string-match-p "42" (buffer-string)))))

(ert-deftest marimo-json-null-empty-options-and-file-uri-remain-distinct ()
  (marimo-test--buffer
    (let ((inhibit-modification-hooks t))
      (marimo--insert '(:id "c" :name "third" :code "" :config (:column nil :disabled :json-false))))
    (let ((config (plist-get (car (last (marimo--cells))) :config)))
      (should (hash-table-p config))
      (should-not (gethash "column" config))
      (should (eq (gethash "disabled" config) :json-false)))
    (let ((buffer-file-name "/tmp/a #?.py"))
      (should (equal (marimo--uri) "file:///tmp/a%20%23%3F.py")))
    (goto-char (plist-get (car (marimo--cells)) :begin))
    (search-forward "\"config\":{}")
    (let ((inhibit-read-only t))
      (replace-match "\"config\":[]" t t))
    (should-error (marimo--cells) :type 'user-error)))

(ert-deftest marimo-revert-rejects-invalid-source-without-erasing ()
  (marimo-test--buffer
    (let ((file (make-temp-file "marimo-revert-" nil ".py"))
          (before (buffer-string)) events)
      (unwind-protect
          (let ((buffer-file-name file))
            (cl-letf (((symbol-function 'marimo--command) (lambda (_) '(:kind "invalid-syntax")))
                      ((symbol-function 'marimo--cleanup) (lambda () (push "cleanup" events)))
                      ((symbol-function 'marimo--connect) (lambda () (push "connect" events))))
              (should-error (marimo--revert nil nil) :type 'user-error)
              (should (equal before (buffer-string)))
              (should-not events)))
        (delete-file file)))))

(ert-deftest marimo-revert-recreates-server-with-fresh-runtime ()
  "A valid revert recreates the LSP connection before syncing new runtime state."
  (marimo-test--buffer
    (let ((file (make-temp-file "marimo-revert-" nil ".py"))
          events synced-at-connect connection-at-connect)
      (unwind-protect
          (progn
            (with-temp-file file (insert "import marimo\n"))
            (setq buffer-file-name file
                  marimo--connection 'old
                  marimo--synced '(:old t))
            (cl-letf (((symbol-function 'marimo--command)
                       (lambda (params)
                         (when (equal (plist-get params :kind) "parse-notebook")
                           (push "parse" events)
                           '(:kind "success"
                             :document (:cells [(:id "new" :name "_" :code "new = 1")])))))
                      ((symbol-function 'marimo-stop)
                       (lambda () (interactive) (push "stop" events)))
                      ((symbol-function 'marimo--cleanup)
                       (lambda () (push "cleanup" events)))
                      ((symbol-function 'marimo--connect)
                       (lambda ()
                         (setq synced-at-connect marimo--synced
                               connection-at-connect marimo--connection)
                         (push "connect" events)))
                      ((symbol-function 'marimo--sync)
                       (lambda () (push "sync" events))))
              (marimo--revert nil nil)
              (should (equal (nreverse events)
                             '("parse" "stop" "cleanup" "connect" "sync")))
              (should-not synced-at-connect)
              (should-not connection-at-connect))
            (should (equal (mapcar (lambda (cell) (plist-get cell :code))
                                   (marimo--cells))
                           '("new = 1\n"))))
        (setq buffer-file-name nil)
        (delete-file file)))))

(defun marimo-test--server (name)
  "Return a jsonrpc connection NAME backed by a short-lived local process."
  (make-instance 'jsonrpc-process-connection :name name
                 :process (lambda ()
                            (make-process :name name :command '("sleep" "30")
                                          :connection-type 'pipe :noquery t
                                          :stderr (get-buffer-create (format "*%s stderr*" name))))))

(ert-deftest marimo-unusable-images-become-notices-without-dropping-output ()
  "An undecodable or unsupported image is replaced by a notice, keeping other output."
  (marimo-test--buffer
    (unwind-protect
        (progn
          (should (string-prefix-p "[[file:" (marimo--format-output
                                              '(:mimetype "image/png" :data "aGVsbG8="))))
          (should (string-match-p "\\[Image not shown: Invalid base64"
                                  (marimo--format-output '(:mimetype "image/png" :data "%%%"))))
          (when (fboundp 'libxml-parse-html-region)
            (marimo--cell-output
             '(:cell_id "a" :status "idle"
                        :output (:mimetype "text/html"
                                           :data "<p>caption</p><img src='data:image/gif;base64,R0lGODlh'>")))
            (should (string-match-p "caption" (buffer-string)))
            (should (string-match-p "\\[Image not shown: Unsupported image output: image/gif"
                                    (buffer-string)))))
      (when marimo--assets (delete-directory marimo--assets t)))))

(ert-deftest marimo-execute-on-a-disconnected-server-keeps-the-notebook-runnable ()
  "Executing without a live server signals a user error and leaves execution idle."
  (marimo-test--buffer
    (cl-letf (((symbol-function 'marimo--python) (lambda () "/venv/bin/python")))
      (should-error (marimo--execute (marimo--cells)) :type 'user-error)
      (should-not marimo--executing)
      (should (equal marimo--status "ready"))
      (setq marimo--connection (marimo-test--server "marimo-test-dead"))
      (delete-process (jsonrpc--process marimo--connection))
      (should-error (marimo--execute (marimo--cells)) :type 'user-error)
      (should-not marimo--executing)
      (marimo--cleanup)
      (setq marimo--connection nil))))

(ert-deftest marimo-cleanup-stops-the-server-and-kills-its-log-buffers ()
  "Killing a notebook releases the server process and its output, stderr, and events buffers."
  (marimo-test--buffer
    (marimo--cleanup)
    (let* ((name "marimo-test-cleanup")
           (connection (marimo-test--server name))
           (process (jsonrpc--process connection))
           (buffers (list (process-buffer process) (jsonrpc-stderr-buffer connection)
                          (jsonrpc-events-buffer connection))))
      (setq marimo--connection connection)
      (cl-letf (((symbol-function 'jsonrpc-request) #'ignore))
        (marimo--cleanup))
      (should-not (process-live-p process))
      (should-not (cl-some #'buffer-live-p buffers))
      (setq marimo--connection nil))))

(ert-deftest marimo-failed-initialization-restores-the-python-source ()
  "A failure after the Org projection is built restores the source, flag, and plain save."
  (with-temp-buffer
    (unwind-protect
        (progn
          (insert "import marimo\n# unsaved edit\n")
          (setq buffer-file-name "/tmp/marimo-failed-init.py")
          (set-buffer-modified-p t)
          (cl-letf (((symbol-function 'marimo--connect) #'ignore)
                    ((symbol-function 'marimo--command)
                     (lambda (_) '(:kind "success" :document (:cells [(:id "a" :name "_" :code "1")]))))
                    ((symbol-function 'marimo--sync) (lambda () (error "Sync failed"))))
            (should-error (marimo-mode))
            (should (equal (buffer-string) "import marimo\n# unsaved edit\n"))
            (should (buffer-modified-p))
            (should-not marimo--document)
            (should-not (marimo--save))))
      (set-buffer-modified-p nil)
      (setq buffer-file-name nil))))

(defun marimo-test--wait (predicate)
  "Wait for asynchronous kernel output until PREDICATE succeeds."
  (let ((deadline (+ (float-time) 20)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (unless (funcall predicate)
      (ert-fail (list :kernel marimo--status :executing marimo--executing
                      :outputs marimo--outputs :document (buffer-substring-no-properties (point-min) (point-max)))))))

(ert-deftest marimo-integration-persistent-kernel-org-save-and-errors ()
  (skip-unless (getenv "MARIMO_TEST_SERVER"))
  (let* ((marimo-server-command (list (getenv "MARIMO_TEST_SERVER")))
         (marimo-python-command (getenv "MARIMO_TEST_PYTHON"))
         (file (make-temp-file "marimo-live-" nil ".py"))
         buffer assets)
    (unwind-protect
        (save-window-excursion
          (write-region "import marimo\napp = marimo.App(width='medium')\n\n@app.cell\ndef first():\n    import uuid\n    token = str(uuid.uuid4())\n    x = 41\n    return token, x\n\n@app.cell\ndef second(token, x):\n    print(token)\n    x + 1\n    return\n\nif __name__ == '__main__':\n    app.run()\n" nil file nil 'silent)
          (setq buffer (find-file-noselect file))
          (set-buffer buffer)
          (marimo-mode)
          (let ((connection marimo--connection))
            (marimo-open file)
            (should (eq connection marimo--connection)))
          (let* ((cells (marimo--cells)) (a (plist-get (car cells) :id))
                 (b (plist-get (cadr cells) :id)) session token)
            (marimo-run-all)
            (marimo-test--wait
             (lambda () (let ((s (gethash b marimo--outputs)))
                          (and (equal (plist-get s :status) "idle")
                               (plist-get s :output) (plist-get s :console)))))
            (setq session marimo--session
                  token (plist-get (car (plist-get (gethash b marimo--outputs) :console)) :data))
            (should (string-match-p "42" (buffer-string)))
            (marimo-test--wait (lambda () (not marimo--executing)))
            (goto-char (plist-get (cadr (marimo--cells)) :begin))
            (search-forward "x + 1") (replace-match "x + 2")
            (marimo-run-cell)
            (marimo-test--wait
             (lambda () (let ((s (gethash b marimo--outputs)))
                          (and (equal (plist-get s :status) "idle")
                               (string-match-p "43" (format "%S" (plist-get s :output)))))))
            (should (equal session marimo--session))
            (should (equal token (plist-get (car (plist-get (gethash b marimo--outputs) :console)) :data)))
            (marimo-test--wait (lambda () (not marimo--executing)))
            (should (gethash a marimo--outputs))
            (save-buffer)
            (let ((source (with-temp-buffer (insert-file-contents file) (buffer-string))))
              (should (string-match-p "@app.cell" source))
              (should (string-match-p "width=\"medium\"" source))
              (should-not (string-match-p "RESULTS\\|MARIMO_ID\\|begin_src" source)))
            (goto-char (plist-get (cadr (marimo--cells)) :begin))
            (search-forward "x + 2") (replace-match "1 / 0")
            (marimo-run-cell)
            (marimo-test--wait
             (lambda () (string-match-p "division by zero" (buffer-string))))
            (should (equal session marimo--session))
            (marimo-test--wait (lambda () (not marimo--executing)))
            (goto-char (plist-get (cadr (marimo--cells)) :begin))
            (org-babel-update-block-body
             "import marimo as mo\nmo.Html(\"<table><tr><td>value</td><td>42</td></tr></table><img src='data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+aL1sAAAAASUVORK5CYII='>\")")
            (marimo-run-cell)
            (marimo-test--wait (lambda () (and marimo--assets (not marimo--executing))))
            (should (string-match-p "| value | 42 |" (buffer-string)))
            (should (directory-files marimo--assets nil "\\.png$"))
            (marimo-insert-cell)
            (org-babel-update-block-body "z = x * 2\nz")
            (let ((c (plist-get (car (last (marimo--cells))) :id)))
              (marimo-run-cell)
              (marimo-test--wait
               (lambda () (and (not marimo--executing)
                               (string-match-p "82" (format "%S" (plist-get (gethash c marimo--outputs) :output))))))
              (goto-char (plist-get (car (last (marimo--cells))) :begin))
                  (delete-region (point) (point-max))
              (marimo--sync)
              (should (= (length (marimo--cells)) 2)))
            (goto-char (plist-get (cadr (marimo--cells)) :begin))
            (org-babel-update-block-body "import time\nwhile True:\n    time.sleep(0.05)")
            (marimo-run-cell)
            (marimo-test--wait (lambda () (equal (plist-get (gethash b marimo--outputs) :status) "running")))
            (marimo-interrupt)
            (marimo-test--wait (lambda () (not marimo--executing)))
            (should (equal session marimo--session))
            (goto-char (plist-get (cadr (marimo--cells)) :begin))
            (org-babel-update-block-body "x + 3")
            (marimo-restart-kernel)
            (should (not (equal session marimo--session)))
            (marimo-run-all)
            (marimo-test--wait
             (lambda () (and (not marimo--executing)
                             (string-match-p "44" (format "%S" (plist-get (gethash b marimo--outputs) :output))))))
            (save-buffer)
            (revert-buffer t t)
            (should (derived-mode-p 'marimo-mode))
            (should (= (length (marimo--cells)) 2))
            (should-not (buffer-modified-p))
            (setq assets marimo--assets)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (when assets (delete-directory assets t))
      (delete-file file))))


(defun marimo-test--javascript (widget script)
  "Evaluate SCRIPT in WIDGET while pumping WebKit callbacks."
  (let ((done nil) value deferred (deadline (+ (float-time) 10)))
    (unwind-protect
        (progn
          (redisplay t)
          (xwidget-webkit-execute-script widget
                                         (format "try { eval(%s) } catch (error) { String(error) }"
                                                 (json-serialize script))
                                         (lambda (result) (setq value result done t)))
          (while (and (not done) (< (float-time) deadline))
            (when-let* ((event (read-event nil nil 0.05)))
              (if (and (consp event) (eq (car event) 'xwidget-event))
                  (let ((last-input-event event)) (xwidget-event-handler))
                (push event deferred))))
          (unless done (ert-fail "WebKit JavaScript callback timed out"))
          value)
      (setq unread-command-events (append (nreverse deferred) unread-command-events)))))

(defun marimo-test--web-ready (widget pattern &optional script)
  "Wait for WIDGET to render text matching PATTERN."
  (maphash (lambda (_id record)
             (when (eq widget (plist-get record :widget))
               (goto-char (plist-get record :marker))))
           marimo-renderer--widgets)
  (recenter)
  (redisplay t)
  (let ((deadline (+ (float-time) 25)) value)
    (while (and (< (float-time) deadline)
                (not (and (stringp value) (string-match-p pattern value))))
      (sit-for 0.1)
      (setq value (marimo-test--javascript
                   widget (or script "window.marimoHost ? (window.marimoHost.error || window.marimoHost.text()) : document.body.innerText"))))
    (unless (and (stringp value) (string-match-p pattern value))
      (ert-fail (list :text value :page (marimo-test--javascript widget
                    "JSON.stringify({url: location.href, ready: document.readyState, html: document.documentElement.outerHTML.slice(0, 3000)})"))))
    (should (stringp value))
    (should (string-match-p pattern value))))

(ert-deftest marimo-renderer-selects-rich-output-and-preserves-native-images ()
  (dolist (output '((:mimetype "text/html" :data "<marimo-table></marimo-table>")
                    (:mimetype "text/markdown" :data "<marimo-plotly></marimo-plotly>")
                    (:mimetype "application/vnd.marimo+mimebundle" :data (:foo "bar"))))
    (should (marimo-renderer-needed-p (list :output output))))
  (dolist (output '(nil (:mimetype "text/html" :data "<table><tr><td>42</td></tr></table>")
                       (:mimetype "image/png" :data "AAAA")))
    (should-not (marimo-renderer-needed-p (list :output output))))
  (when (featurep 'xwidget-internal)
    (marimo-test--buffer
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t)))
        (let ((marimo-renderer-assets-directory "/missing/marimo-renderer"))
          (marimo--render "b" '(:output (:mimetype "text/html" :data "<marimo-table></marimo-table>")))
          (should (string-match-p "marimo-install-renderer" (buffer-string)))))))
  (marimo-test--buffer
    (cl-letf (((symbol-function 'display-graphic-p) #'ignore))
      (marimo--render "b" '(:output (:mimetype "text/html" :data "<marimo-table></marimo-table>")))
      (should (string-match-p "Rich output: Rich output requires" (buffer-string)))))
  (let ((marimo-renderer-assets-directory "/missing/marimo-renderer"))
    (should-error (marimo-renderer--start) :type 'user-error)))

(ert-deftest marimo-renderer-rerender-removes-stray-result-drawers ()
  "Rich rerendering removes result fragments left around an existing xwidget."
  (marimo-test--buffer
    (let ((state '(:output (:mimetype "text/html" :data "<marimo-table/>"))))
      (cl-letf (((symbol-function 'marimo-renderer--start) #'ignore)
                ((symbol-function 'marimo-renderer--new-session)
                 (lambda (_) (list :session nil :widget 'fake :window nil
                                   :ready nil :pending nil)))
                ((symbol-function 'xwidget-live-p) (lambda (_) nil))
                ((symbol-function 'set-xwidget-query-on-exit-flag) #'ignore)
                ((symbol-function 'xwidget-resize) #'ignore))
        (marimo--render "a" state)
        (goto-char (plist-get (cadr (marimo--cells)) :begin))
        (let ((inhibit-read-only t))
          (insert ":results:\n:results:\n"))
        (marimo--render "a" state)
        (should (= (how-many "^#\\+RESULTS:" (point-min) (point-max)) 1))
        (should (= (how-many "^:results:" (point-min) (point-max)) 1))
        (should (= (length (marimo--cells)) 2))))))

(ert-deftest marimo-renderer-new-session-resolves-display-window ()
  "Creating a renderer resolves the display window before computing its width."
  (marimo-test--buffer
    (let (resized)
      (cl-letf (((symbol-function 'marimo-renderer--start) #'ignore)
                ((symbol-function 'marimo-renderer--new-session)
                 (lambda (_) (list :session nil :widget 'fake :window nil
                                   :ready nil :pending nil)))
                ((symbol-function 'set-xwidget-query-on-exit-flag) #'ignore)
                ((symbol-function 'xwidget-resize)
                 (lambda (_ width height) (setq resized (list width height)))))
        (marimo-renderer-render "a" '(:output (:mimetype "text/html" :data "<marimo-table/>")))
        (should (= (car resized) (max 200 (- (window-body-width (selected-window) t) 32))))
        (should (= (cadr resized) 320))
        (should (= (hash-table-count marimo-renderer--widgets) 1))))))

(ert-deftest marimo-renderer-claim-window-keeps-overlay-in-one-window ()
  "An xwidget overlay belongs to one window and moves only after that window closes."
  (with-temp-buffer
    (save-window-excursion
      (delete-other-windows)
      (set-window-buffer (selected-window) (current-buffer))
      (let* ((owner (selected-window))
             (other (split-window-horizontally))
             (overlay (make-overlay (point-min) (point-min)))
             (record (list :window nil :overlay overlay)))
        (should (eq (marimo-renderer--claim-window record owner) owner))
        (should (eq (plist-get record :window) owner))
        (should (eq (overlay-get overlay 'window) owner))
        (should (eq (marimo-renderer--claim-window record other) owner))
        (should (eq (overlay-get overlay 'window) owner))
        (delete-window owner)
        (should (eq (marimo-renderer--claim-window record other) other))
        (should (eq (plist-get record :window) other))
        (should (eq (overlay-get overlay 'window) other))))))

(ert-deftest marimo-renderer-layout-stays-above-minibuffer ()
  (with-temp-buffer
    (let ((marimo-renderer--widgets (make-hash-table :test #'equal))
          (top 480) resized)
      (puthash "cell" (list :window 'window :widget 'fake :marker (point-marker)
                            :width 768 :height 600)
               marimo-renderer--widgets)
      (cl-letf (((symbol-function 'window-live-p) (lambda (_) t))
                ((symbol-function 'window-buffer) (lambda (_) (current-buffer)))
                ((symbol-function 'window-body-height) (lambda (&rest _) 500))
                ((symbol-function 'window-body-width) (lambda (&rest _) 800))
                ((symbol-function 'pos-visible-in-window-p) (lambda (&rest _) (list 0 top)))
                ((symbol-function 'xwidget-info) (lambda (_) [webkit "test" 768 600]))
                ((symbol-function 'xwidget-resize) (lambda (_ width height) (setq resized (list width height)))))
        (marimo-renderer--layout 'window)
        (should (equal resized '(768 18)))
        (setq top 520)
        (marimo-renderer--layout 'window)
        (should (equal resized '(768 0)))
        (setq top 0)
        (marimo-renderer--layout 'window)
        (should (equal resized '(768 498)))))))

(ert-deftest marimo-renderer-reset-all-disposes-every-notebook ()
  "The reset command disposes widgets across notebooks and returns their count."
  (let ((first (generate-new-buffer " *marimo-reset-first*"))
        (second (generate-new-buffer " *marimo-reset-second*"))
        disposed)
    (unwind-protect
        (progn
          (dolist (entry (list (cons first "a") (cons second "b")))
            (with-current-buffer (car entry)
              (setq marimo-renderer--widgets (make-hash-table :test #'equal))
              (puthash (cdr entry) nil marimo-renderer--widgets)))
          (cl-letf (((symbol-function 'buffer-list) (lambda () (list first second)))
                    ((symbol-function 'marimo-renderer--dispose)
                     (lambda (id) (push (cons (current-buffer) id) disposed))))
            (should (= (marimo-renderer-reset-all) 2))
            (should (equal (sort (mapcar #'cdr disposed) #'string<) '("a" "b")))
            (should (cl-every (lambda (item) (memq (car item) (list first second)))
                              disposed))))
      (mapc #'kill-buffer (list first second)))))

(ert-deftest marimo-renderer-reset-all-handles-no-widgets ()
  "The reset command is a no-op when no notebook has rich output."
  (with-temp-buffer
    (setq marimo-renderer--widgets (make-hash-table :test #'equal))
    (let (disposed)
      (cl-letf (((symbol-function 'buffer-list) (lambda () (list (current-buffer))))
                ((symbol-function 'marimo-renderer--dispose)
                 (lambda (id) (push id disposed))))
        (should (= (marimo-renderer-reset-all) 0))
        (should-not disposed)))))

(ert-deftest marimo-renderer-start-prepares-egui-app ()
  (skip-unless (featurep 'xwidget-internal))
  (with-temp-buffer
    (let (prepared)
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                ((symbol-function 'file-exists-p) (lambda (_) t))
                ((symbol-function 'marimo-renderer--prepare-app)
                 (lambda () (setq prepared t))))
        (marimo-renderer--start)
        (should prepared)))))

(ert-deftest marimo-renderer-egui-queues-and-routes-state ()
  (with-temp-buffer
    (let ((marimo-renderer--widgets (make-hash-table :test #'equal))
          (record (list :session 'a :ready nil :pending nil))
          sent)
      (puthash "a" record marimo-renderer--widgets)
      (puthash "b" '(:session b :ready t :pending nil) marimo-renderer--widgets)
      (cl-letf (((symbol-function 'emacs-egui-send-state)
                 (lambda (session message) (push (list session message) sent))))
        (marimo-renderer--send '(:type "state" :cellId "a"))
        (should-not sent)
        (should (= 1 (length (plist-get record :pending))))
        (plist-put record :ready t)
        (marimo-renderer--flush record)
        (should (equal '((a (:type "state" :cellId "a"))) sent))
        (setq sent nil)
        (marimo-renderer-notify '(:op "function-call-result"))
        (should (= 2 (length sent)))
        (marimo-renderer--flush record)
        (should (= 2 (length sent)))))))

(ert-deftest marimo-renderer-converts-egui-json-payloads ()
  (should (equal '(:cellId "b" :params (:values [1 (:ok t)]))
                 (marimo-renderer--json-plist
                  '((cellId . "b") (params . ((values . [1 ((ok . t))])))))))
  (should (equal '(1 2) (marimo-renderer--json-plist '(1 2))))
  (should-not (marimo-renderer--json-plist nil)))

(ert-deftest marimo-renderer-routes-ui-only-to-own-kernel ()
  (marimo-test--buffer
    (let ((marimo-renderer--widgets (make-hash-table :test #'equal))
          (marimo--session "own-session") payload replies)
      (puthash "b" '(:widget fake :session session :ready t) marimo-renderer--widgets)
      (cl-letf (((symbol-function 'emacs-egui-send-state)
                 (lambda (_ message) (push message replies)))
                ((symbol-function 'jsonrpc-async-request)
                 (lambda (_ _method params &rest callbacks)
                   (setq payload params)
                   (funcall (plist-get callbacks :success-fn) nil))))
        (marimo-renderer--request
         '(:cellId "b" :sessionId "own-session" :requestId 1 :command "update-ui-element"
                   :params (:kind "execute" :notebookUri "other" :kernelSessionId "other"
                                  :objectIds ["selector"] :values [["beta"]])))
        (should (equal (plist-get payload :kind) "update-ui-element"))
        (should (equal (plist-get payload :notebookUri) (marimo--uri)))
        (should (equal (plist-get payload :kernelSessionId) "own-session"))
        (setq payload nil)
        (marimo-renderer--request
         '(:cellId "b" :sessionId "retired" :requestId 2 :command "update-ui-element"))
        (should-not payload)
        (should (equal "Stale renderer session" (plist-get (car replies) :error))))
      (clrhash marimo-renderer--widgets))))

(ert-deftest marimo-renderer-integration-tables-plots-and-ui-roundtrip ()
  (skip-unless (and (getenv "MARIMO_TEST_SERVER") (getenv "MARIMO_TEST_RENDERER_ASSETS")))
  (let* ((marimo-server-command (list (getenv "MARIMO_TEST_SERVER")))
         (marimo-python-command (getenv "MARIMO_TEST_PYTHON"))
         (marimo-renderer-assets-directory (getenv "MARIMO_TEST_RENDERER_ASSETS"))
         (file (make-temp-file "marimo-rich-" nil ".py")) buffer assets)
    (unwind-protect
        (save-window-excursion
          (write-region
           (concat "import marimo\napp = marimo.App()\n"
                   "\n@app.cell\ndef setup():\n    import marimo as mo\n    import pandas as pd\n    import matplotlib.pyplot as plt\n    import plotly.express as px\n    import altair as alt\n    data = pd.DataFrame({'category': ['alpha', 'beta'], 'value': [1, 2]})\n    return mo, data, plt, px, alt\n"
                   "\n@app.cell\ndef table(mo, data):\n    selector = mo.ui.multiselect(['alpha', 'beta'], value=['alpha'], label='Pick category')\n    dropdown = mo.ui.dropdown(['alpha', 'beta'], value='alpha', label='Choose category', searchable=True)\n    mo.vstack([selector, dropdown, data])\n    return selector, dropdown\n"
                   "\n@app.cell\ndef selected(mo, selector, dropdown):\n    mo.md('Selected: ' + ','.join(selector.value) + ' Dropdown: ' + dropdown.value)\n    return\n"
                   "\n@app.cell\ndef matplotlib_plot(plt):\n    figure, axes = plt.subplots()\n    axes.plot([0, 1], [1, 2])\n    figure\n    return\n"
                   "\n@app.cell\ndef plotly_plot(px, data):\n    px.bar(data, x='category', y='value')\n    return\n"
                   "\n@app.cell\ndef altair_plot(alt, data):\n    alt.Chart(data).mark_bar().encode(x='category:N', y='value:Q')\n    return\n"
                   "\nif __name__ == '__main__':\n    app.run()\n")
           nil file nil 'silent)
          (setq buffer (find-file-noselect file))
          (pop-to-buffer buffer)
          (marimo-mode)
          (marimo-run-all)
          (marimo-test--wait
           (lambda () (and (not marimo--executing) (= (hash-table-count marimo--outputs) 6)
                           (cl-every (lambda (cell) (equal (plist-get (gethash (plist-get cell :id) marimo--outputs) :status) "idle"))
                                     (marimo--cells)))))
          (let* ((cells (marimo--cells))
                 (id (plist-get (nth 1 cells) :id))
                 (widget (plist-get (gethash id marimo-renderer--widgets) :widget))
                 (session marimo--session))
            (should widget)
            (marimo-test--web-ready widget "alpha")
            (marimo-test--web-ready widget "Pick category")
            (marimo-test--web-ready widget "2 rows, 2 columns")
            (should-not marimo-renderer--error)
            (dolist (index '(3 4 5))
              (let* ((plot-id (plist-get (nth index cells) :id))
                     (plot-widget (plist-get (gethash plot-id marimo-renderer--widgets) :widget)))
                (should plot-widget)
                (marimo-test--web-ready plot-widget "true"
                 "window.marimoHost?.error || String((function find(root) { if([...root.querySelectorAll('svg,canvas,img')].some(el => { const r = el.getBoundingClientRect(); return r.width > 20 && r.height > 80 && r.width * r.height > 5000; })) return true; return [...root.querySelectorAll('*')].some(el => el.shadowRoot && find(el.shadowRoot)); })(document.querySelector('#output')))")
                (should-not (marimo-test--javascript plot-widget "window.marimoHost.error"))))
            ;; Fontification must not erase the native display or its mouse target.
            (font-lock-flush)
            (font-lock-ensure)
            (let* ((record (gethash id marimo-renderer--widgets))
                   (marker (plist-get record :marker)))
              (should (overlay-buffer (plist-get record :overlay)))
              (should (eq widget (plist-get (cdr (get-char-property marker 'display)) :xwidget)))
              (goto-char marker)
              (recenter 2)
              (redisplay t)
              (marimo-renderer--layout (selected-window))
              (redisplay t)
              (let* ((view (xwidget-view-lookup widget (selected-window)))
                     (geometry (and view (xwidget-view-info view))))
                (should view)
                (should (<= (+ (aref geometry 1) (aref (xwidget-info widget) 3))
                            (nth 3 (window-inside-pixel-edges))))))
            ;; Use the actual component buttons and options, not a synthetic RPC.
            (dolist (tag '("marimo-dropdown" "marimo-multiselect"))
              (should (equal "opened"
               (marimo-test--javascript widget
                (format "(() => { const root = document.querySelector('%s').shadowRoot; const b = root.querySelector('button,[role=combobox],select'); if(!b) return root.innerHTML.slice(-3000); b.focus(); b.click(); return 'opened'; })()" tag))))
              (when (eq window-system 'ns)
                (should (marimo-test--javascript widget "xwHasFocus()")))
              (let ((option-script
                     "(() => { function find(root) { const option = [...root.querySelectorAll('[role=option]')].find(el => el.textContent.trim() === 'beta'); if(option) return option; for(const el of root.querySelectorAll('*')) { if(el.shadowRoot) { const found = find(el.shadowRoot); if(found) return found; } } } const option = find(document); return option; })()"))
                (marimo-test--web-ready widget "true" (concat "String(!!" option-script ")"))
                (should (marimo-test--javascript widget (concat option-script ".click(); true"))))
              (marimo-test--wait
               (lambda () (string-match-p (if (equal tag "marimo-dropdown") "Dropdown: beta" "Selected: alpha,beta")
                                          (buffer-string)))))
            (should (equal session marimo--session))
            (marimo--render id (gethash id marimo--outputs))
            (should (eq widget (plist-get (gethash id marimo-renderer--widgets) :widget)))
            (save-buffer)
            (let ((source (with-temp-buffer (insert-file-contents file) (buffer-string))))
              (should-not (string-match-p "RESULTS\\|marimoHost\\|begin_src" source)))
            (marimo-renderer--reset)
            (should-not (memq widget xwidget-list))
            (should-not (buffer-live-p (xwidget-buffer widget)))
            (should (= (hash-table-count marimo-renderer--widgets) 0)))
          (setq assets marimo--assets))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (when assets (delete-directory assets t))
      (delete-file file))))

(provide 'marimo-tests)
;;; marimo-tests.el ends here
