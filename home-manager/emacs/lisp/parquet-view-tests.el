;;; parquet-view-tests.el --- Tests for parquet-view -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(load (expand-file-name "parquet-view.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

(defmacro parquet-view-test--with-process (json status &rest body)
  "Mock one DuckDB process returning JSON with STATUS, then evaluate BODY."
  (declare (indent 2))
  `(with-temp-buffer
     (parquet-view-mode)
     (setq-local parquet-view--file "values.parquet")
     (let ((parquet-view-page-size 2) command sentinel)
       (cl-letf (((symbol-function 'parquet-view--duckdb) (lambda () "/duckdb"))
                 ((symbol-function 'make-process)
                  (lambda (&rest args)
                    (setq command (plist-get args :command)
                          sentinel (plist-get args :sentinel))
                    (with-current-buffer (plist-get args :buffer)
                      (insert ,json))
                    (with-current-buffer (plist-get args :stderr)
                      (insert "duckdb failed"))
                    'fake-process))
                 ((symbol-function 'process-live-p) (lambda (_) nil))
                 ((symbol-function 'process-exit-status) (lambda (_) ,status)))
         (parquet-view--load-page)
         ,@body))))

(ert-deftest parquet-view-query-escapes-path-literals-and-offsets ()
  "A query escapes its file argument and offsets stay within result bounds."
  (let ((parquet-view-page-size 2))
    (should (equal (parquet-view--sql-literal "a'b") "a''b"))
    (should (string-match-p
             "read_parquet('/tmp/it''s.parquet') LIMIT 2 OFFSET 4"
             (parquet-view--query "/tmp/it's.parquet" 4)))
    (should (= (parquet-view--bounded-offset -1 6) 0))
    (should (= (parquet-view--bounded-offset 100 6) 4))
    (should (= (parquet-view--bounded-offset 20 nil) 20))))

(ert-deftest parquet-view-db-query-is-paginated-and-read-only ()
  "Database SQL is normalized, wrapped for paging, and restricted to reads."
  (let ((parquet-view-page-size 2))
    (should (equal (parquet-view--validated-sql "  SELECT * FROM things;  ")
                   "SELECT * FROM things"))
    (should (string-match-p
             (regexp-quote "WITH result AS (SELECT 1 AS n) SELECT * FROM result")
             (parquet-view--validated-sql
              "WITH result AS (SELECT 1 AS n) SELECT * FROM result;")))
    (should (string-match-p
             (regexp-quote "AS __parquet_view_source LIMIT 2 OFFSET 4")
             (parquet-view--query "/tmp/sample.duckdb" 4
                                  "SELECT * FROM sample"))))
  (should-error (parquet-view--validated-sql "DELETE FROM things")
                :type 'user-error)
  (should-error (parquet-view--validated-sql "  ") :type 'user-error))

(ert-deftest parquet-view-db-process-opens-named-file-in-read-only-mode ()
  "DuckDB opens the named database while querying a page asynchronously."
  (parquet-view-test--with-process
      "[{\"name\":\"alpha\",\"n\":1,\"__parquet_view_total\":4}]"
      0
    (setq parquet-view--sql "SELECT * FROM things"
          parquet-view--file "/tmp/sample.duckdb")
    (parquet-view--load-page)
    (funcall sentinel 'fake-process "finished")
    (should (member "-readonly" command))
    (should (member "/tmp/sample.duckdb" command))
    (should (= parquet-view--total 4))
    (should (string-match-p "LIMIT 2 OFFSET 0" (car (last command))))))

(ert-deftest parquet-view-sqlite-decodes-json-array-and-opens-read-only ()
  "SQLite emits one JSON array and opens the database in read-only mode."
  (parquet-view-test--with-process
      "[{\"name\":\"alpha\",\"n\":1,\"__parquet_view_total\":4},\n{\"name\":\"beta\",\"n\":2,\"__parquet_view_total\":4}]\n"
      0
    (cl-letf (((symbol-function 'executable-find) (lambda (_) "/sqlite3")))
      (setq parquet-view--engine 'sqlite
            parquet-view--sql "SELECT * FROM items"
            parquet-view--file "/tmp/sample.sqlite")
      (parquet-view--load-page)
      (funcall sentinel 'fake-process "finished")
      (should (equal (cl-subseq command 0 5)
                     '("/sqlite3" "-json" "-batch" "-noinit" "-readonly")))
      (should (member "/tmp/sample.sqlite" command))
      (should-not (member "-c" command))
      (should (= parquet-view--total 4))
      (should (equal (mapcar #'car tabulated-list-entries) '("1" "2")))
      (should (= (length (parquet-view--parse-output
                          "[{\"id\":1},\n{\"id\":2}]" 'sqlite))
                 2)))))

(ert-deftest parquet-view-cells-are-single-line-text ()
  "Cells keep their value while removing content that breaks table layout."
  (should (equal (parquet-view--cell nil) ""))
  (should (equal (parquet-view--cell t) "true"))
  (should (equal (parquet-view--cell "a\nb\tc") "a b c"))
  (should (equal (parquet-view--cell 42) "42")))

(ert-deftest parquet-view-loads-and-navigates-pages-asynchronously ()
  "A result arrives asynchronously and forward/backward paging stays bounded."
  (parquet-view-test--with-process
      "[{\"name\":\"alpha\",\"n\":1,\"__parquet_view_total\":6},{\"name\":\"beta\",\"n\":2,\"__parquet_view_total\":6}]"
      0
    (funcall sentinel 'fake-process "finished")
    (should (= parquet-view--total 6))
    (should (equal (mapcar #'car tabulated-list-entries) '("1" "2")))
    (should (string-match-p "6 rows | 1-2" header-line-format))
    (should (equal (cl-subseq command 0 4)
                   '("/duckdb" "-batch" "-no-stdin" "-json")))
    (should (member "-readonly" command))
    (parquet-view-next-page)
    (funcall sentinel 'fake-process "finished")
    (should (equal (mapcar #'car tabulated-list-entries) '("3" "4")))
    (should (string-match-p "6 rows | 3-4" header-line-format))
    (parquet-view-next-page)
    (funcall sentinel 'fake-process "finished")
    (should (string-match-p "LIMIT 2 OFFSET 4" (car (last command))))
    (should (equal (mapcar #'car tabulated-list-entries) '("5" "6")))
    (should-error (parquet-view-next-page) :type 'user-error)
    (parquet-view-previous-page)
    (funcall sentinel 'fake-process "finished")
    (parquet-view-previous-page)
    (funcall sentinel 'fake-process "finished")
    (should (= parquet-view--offset 0))))

(ert-deftest parquet-view-empty-result-is-not-still-loading ()
  "An empty result completes as an empty table without a misleading loading status."
  (parquet-view-test--with-process "[]" 0
    (funcall sentinel 'fake-process "finished")
    (should (= parquet-view--total 0))
    (should (string-match-p "empty" header-line-format))
    (should-not tabulated-list-entries)))

(ert-deftest parquet-view-failed-process-shows-stderr ()
  "A nonzero DuckDB exit is visible instead of being interpreted as data."
  (parquet-view-test--with-process "not-json" 1
    (funcall sentinel 'fake-process "finished")
    (should (string-match-p "DuckDB exited with status 1" (buffer-string)))
    (should (string-match-p "duckdb failed" (buffer-string)))))

(ert-deftest parquet-view-stale-result-is-discarded ()
  "An old response cannot replace a newer page or feed it stale data."
  (with-temp-buffer
    (parquet-view-mode)
    (setq-local parquet-view--revision 2
                parquet-view--file "values.parquet")
    (let ((output (generate-new-buffer " *parquet-test output*"))
          (errors (generate-new-buffer " *parquet-test errors*")))
      (with-current-buffer output
        (insert "[{\"n\":1,\"__parquet_view_total\":1}]"))
      (parquet-view--finish 1 0 0 output errors)
      (should-not tabulated-list-entries)
      (should-not (buffer-live-p output))
      (should-not (buffer-live-p errors)))))

(ert-deftest parquet-view-requires-duckdb ()
  "A missing DuckDB gives an actionable error."
  (cl-letf (((symbol-function 'executable-find) #'ignore))
    (should-error (parquet-view--duckdb) :type 'user-error)))

;;; parquet-view-tests.el ends here
