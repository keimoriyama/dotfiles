;;; parquet-view.el --- Read-only Parquet browsing via DuckDB -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; A lightweight viewer that only asks DuckDB for one page at a time.  Unlike
;; converting the whole Parquet file or sending it to WebAssembly, this keeps
;; just the current page in Emacs.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'tabulated-list)

(defgroup parquet-view nil
  "Read-only Parquet browsing through DuckDB."
  :group 'tools
  :prefix "parquet-view-")

(defcustom parquet-view-program "duckdb"
  "DuckDB executable used to read Parquet files."
  :type 'string)

(defcustom parquet-view-page-size 100
  "Rows requested per page."
  :type 'natnum)

(defcustom parquet-view-sqlite-program "sqlite3"
  "SQLite executable used to read SQLite database files."
  :type 'string)

(defvar-local parquet-view--engine 'duckdb)
(defvar-local parquet-view--file nil)
(defvar-local parquet-view--sql nil)
(defvar-local parquet-view--columns nil)
(defvar-local parquet-view--total nil)
(defvar-local parquet-view--offset 0)
(defvar-local parquet-view--process nil)
(defvar-local parquet-view--revision 0)

(defconst parquet-view--total-key '__parquet_view_total)

(defun parquet-view--duckdb ()
  "Return the DuckDB executable, or explain how to install it."
  (or (executable-find parquet-view-program)
      (user-error "DuckDB not found. Rebuild the Emacs configuration to install it")))

(defun parquet-view--sql-literal (text)
  "Quote TEXT as a DuckDB string literal, without using a shell."
  (replace-regexp-in-string "'" "''" text))

(defun parquet-view--query (file offset &optional sql)
  "Return a query for FILE at OFFSET, optionally from SQL, with its row count."
  (format
   "SELECT *, count(*) OVER () AS %s FROM %s LIMIT %d OFFSET %d"
   parquet-view--total-key
   (if sql
       (format "(%s) AS __parquet_view_source" sql)
     (format "read_parquet('%s')" (parquet-view--sql-literal file)))
   parquet-view-page-size
   offset))

(defun parquet-view--validated-sql (sql)
  "Return a trimmed SELECT or WITH query from SQL, or signal a user error."
  (let ((query (string-trim sql))
        (case-fold-search t))
    (unless (string-match-p "\\`\\(?:select\\|with\\)[ \t\n\r]" query)
      (user-error "Only SELECT and WITH queries are supported"))
    (string-remove-suffix ";" query)))

(defun parquet-view--engine-program ()
  "Return the executable for the current database engine."
  (pcase parquet-view--engine
    ('duckdb (parquet-view--duckdb))
    ('sqlite (or (executable-find parquet-view-sqlite-program)
                 (user-error "sqlite3 not found. Rebuild the Emacs configuration to install it")))
    (_ (user-error "Unsupported database engine: %s" parquet-view--engine))))

(defun parquet-view--command (engine program file query)
  "Return a read-only command to evaluate QUERY against FILE."
  (pcase engine
    ('duckdb
     ;; DuckDB refuses -readonly for its in-memory database, which a
     ;; Parquet query runs in, so only a database file is opened read-only.
     (append (list program "-batch" "-no-stdin" "-json")
             (and parquet-view--sql (list "-readonly" file))
             (list "-c" query)))
    ('sqlite
     (append (list program "-json" "-batch" "-noinit" "-readonly")
             (and parquet-view--sql (list file))
             (list query)))
    (_ (user-error "Unsupported database engine: %s" engine))))

(defun parquet-view--parse-output (output engine)
  "Decode OUTPUT from ENGINE into a list of row alists."
  (pcase engine
    ('duckdb (append (json-read-from-string output) nil))
    ('sqlite (append (json-read-from-string output) nil))
    (_ (user-error "Unsupported database engine: %s" engine))))

(defun parquet-view--bounded-offset (offset total)
  "Clamp OFFSET to a valid page inside TOTAL, when TOTAL is known."
  (let ((offset (max 0 offset)))
    (if (and total (> total 0))
        (min offset
             (* parquet-view-page-size
                (floor (1- total) parquet-view-page-size)))
      offset)))

(defun parquet-view--cell (value)
  "Render VALUE as a single-line table cell."
  (let ((text (cond
               ((null value) "")
               ((eq value t) "true")
               ((eq value :json-false) "false")
               ((stringp value) value)
               (t (format "%S" value)))))
    (replace-regexp-in-string "[\n\r\t]+" " " text)))

(defun parquet-view--header ()
  "Return a header describing the current file and page."
  (format " %s | %s | %d rows/page"
          parquet-view--file
          (cond
           ((null parquet-view--total) "loading")
           ((zerop parquet-view--total) "0 rows | empty")
           (t (format "%s rows | %d-%d"
                      parquet-view--total
                      (1+ parquet-view--offset)
                      (min parquet-view--total
                           (+ parquet-view--offset (length tabulated-list-entries))))))
          parquet-view-page-size))

(defun parquet-view--show-error (text)
  "Show a DuckDB or JSON decoding error as TEXT."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert text "\n"))
  (setq header-line-format
        (format " %s | error" parquet-view--file)))

(defun parquet-view--refresh-table ()
  "Print the current rows without changing the buffer's read-only policy."
  (setq-local
   tabulated-list-format
   (vconcat
    (list (list "row" 7 nil))
    (mapcar (lambda (column) (list (symbol-name column) 24 nil))
            parquet-view--columns)))
  (setq
   tabulated-list-entries
   (cl-loop for row in tabulated-list-entries
            for index from (1+ parquet-view--offset)
            collect
            (list (number-to-string index)
                  (apply #'vector (number-to-string index)
                         (mapcar (lambda (column)
                                   (parquet-view--cell
                                    (alist-get column row)))
                                 parquet-view--columns)))))
  (tabulated-list-init-header)
  (tabulated-list-print t)
  (setq header-line-format (parquet-view--header))
  (goto-char (point-min)))

(defun parquet-view--apply (output)
  "Parse DuckDB OUTPUT and print its rows and total row count."
  (let* ((rows (parquet-view--parse-output output parquet-view--engine))
         (total (and rows
                     (alist-get parquet-view--total-key (car rows))))
         (columns (and rows
                       (cl-remove-if
                        (lambda (column) (eq column parquet-view--total-key))
                        (mapcar #'car (car rows))))))
    (if (null rows)
        (setq parquet-view--total 0
              parquet-view--columns nil)
      (when total (setq parquet-view--total total))
      (when columns (setq parquet-view--columns columns)))
    (setq tabulated-list-entries rows)
    (parquet-view--refresh-table)))

(defun parquet-view--finish (revision offset status output errors)
  "Consume a completed page request if it is still the current request."
  (when (and (buffer-live-p (current-buffer))
             (= revision parquet-view--revision))
    (if (zerop status)
        (condition-case err
            (parquet-view--apply
             (with-current-buffer output (buffer-string)))
          (error
           (parquet-view--show-error
            (with-current-buffer output
              (format "Could not parse the page:\n%s"
                      (error-message-string err))))))
      (parquet-view--show-error
       (format "%s exited with status %d\n\n%s"
               (if (eq parquet-view--engine 'sqlite) "sqlite3" "DuckDB")
               status
               (if (buffer-live-p errors)
                   (with-current-buffer errors (buffer-string))
                 "")))))
  (when (buffer-live-p output)
    (kill-buffer output))
  (when (buffer-live-p errors)
    (kill-buffer errors)))

(defun parquet-view--load-page ()
  "Fetch the current page asynchronously."
  (let* ((buffer (current-buffer))
         (file parquet-view--file)
         (revision (cl-incf parquet-view--revision))
         (offset (parquet-view--bounded-offset
                  parquet-view--offset parquet-view--total))
          (query (parquet-view--query file offset parquet-view--sql))
         (output (generate-new-buffer " *parquet-view output*"))
         (errors (generate-new-buffer " *parquet-view errors*"))
          (program (parquet-view--engine-program)))
    (setq parquet-view--offset offset
          header-line-format (format " %s | loading" file))
    (when (process-live-p parquet-view--process)
      (delete-process parquet-view--process))
    (setq
     parquet-view--process
     (make-process
      :name (format "parquet-view:%s" (file-name-nondirectory file))
      :buffer output
      :stderr errors
      :connection-type 'pipe
      :noquery t
      :command (parquet-view--command parquet-view--engine program file query)
      :sentinel
      (lambda (process _event)
        (unless (process-live-p process)
          (if (buffer-live-p buffer)
              (with-current-buffer buffer
                (parquet-view--finish revision offset
                                      (process-exit-status process)
                                      output errors))
            (dolist (temp (list output errors))
              (when (buffer-live-p temp)
                (kill-buffer temp))))))))))

(defun parquet-view-next-page ()
  "Show the next page of rows."
  (interactive)
  (unless (and parquet-view--total
               (< (+ parquet-view--offset parquet-view-page-size)
                  parquet-view--total))
    (user-error "No next page"))
  (cl-incf parquet-view--offset parquet-view-page-size)
  (parquet-view--load-page))

(defun parquet-view-previous-page ()
  "Show the previous page of rows."
  (interactive)
  (setq parquet-view--offset
        (max 0 (- parquet-view--offset parquet-view-page-size)))
  (parquet-view--load-page))

(defun parquet-view-refresh ()
  "Reload the current page from the source file."
  (interactive)
  (parquet-view--load-page))

(defun parquet-view-close ()
  "Stop loading and close the view."
  (interactive)
  (when (process-live-p parquet-view--process)
    (delete-process parquet-view--process))
  (quit-window t))

(defvar-keymap parquet-view-mode-map
  :parent tabulated-list-mode-map
  "]" #'parquet-view-next-page
  "[" #'parquet-view-previous-page
  "g" #'parquet-view-refresh
  "q" #'parquet-view-close)

(define-derived-mode parquet-view-mode tabulated-list-mode "Parquet-View"
  "Browse Parquet files page by page through DuckDB.")

;;;###autoload
(defun parquet-view-open (file)
  "Open Parquet FILE and show its first page without loading the whole file."
  (interactive "fParquet file: ")
  (let ((file (expand-file-name file)))
    (unless (file-readable-p file)
      (user-error "Cannot read %s" file))
    (parquet-view--duckdb)
    (let ((buffer (generate-new-buffer
                   (format "*parquet: %s*" (file-name-nondirectory file)))))
      (with-current-buffer buffer
        (parquet-view-mode)
        (setq-local parquet-view--file file
                    parquet-view--offset 0)
        (parquet-view--load-page))
      (pop-to-buffer buffer))))

;;;###autoload
(defun parquet-view-open-db (file sql)
  "Open DuckDB database FILE read-only and display SQL's result one page at a time.
SQL must be a SELECT or WITH query; SQL is wrapped in paging and count queries."
  (interactive
   (list
    (read-file-name "DuckDB database: " nil nil t)
    (read-string "SQL (SELECT or WITH): ")))
  (let ((file (expand-file-name file))
        (sql (parquet-view--validated-sql sql)))
    (unless (file-readable-p file)
      (user-error "Cannot read %s" file))
    (parquet-view--duckdb)
    (let ((buffer (generate-new-buffer
                   (format "*duckdb: %s*" (file-name-nondirectory file)))))
      (with-current-buffer buffer
        (parquet-view-mode)
        (setq-local parquet-view--file file
                    parquet-view--sql sql
                    parquet-view--offset 0)
        (parquet-view--load-page))
      (pop-to-buffer buffer))))

;;;###autoload
(defun parquet-view-open-sqlite (file sql)
  "Open SQLite database FILE read-only and page SQL's result asynchronously.
SQL must be a SELECT or WITH query."
  (interactive
   (list
    (read-file-name "SQLite database: " nil nil t)
    (read-string "SQL (SELECT or WITH): ")))
  (let ((file (expand-file-name file))
        (sql (parquet-view--validated-sql sql)))
    (unless (file-readable-p file)
      (user-error "Cannot read %s" file))
    (unless (executable-find parquet-view-sqlite-program)
      (user-error "sqlite3 not found. Rebuild the Emacs configuration to install it"))
    (let ((buffer (generate-new-buffer
                   (format "*sqlite: %s*" (file-name-nondirectory file)))))
      (with-current-buffer buffer
        (parquet-view-mode)
        (setq-local parquet-view--engine 'sqlite
                    parquet-view--file file
                    parquet-view--sql sql
                    parquet-view--offset 0)
        (parquet-view--load-page))
      (pop-to-buffer buffer))))

(provide 'parquet-view)
;;; parquet-view.el ends here
