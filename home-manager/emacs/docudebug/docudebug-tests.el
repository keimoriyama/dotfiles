;;; docudebug-tests.el --- Tests for docudebug -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded from source on every run so that stale definitions do not linger.
;; The HTTP layer is replaced by stubs; no test talks to a real API.

;;; Code:

(require 'ert)
(require 'cl-lib)

(defconst docudebug-tests--dir
  (file-name-directory (or load-file-name buffer-file-name)))

(dolist (f '("docudebug-parse" "docudebug-api" "docudebug-graph"
             "docudebug-llm" "docudebug-analyze" "docudebug"))
  (let ((path (expand-file-name (concat f ".el") docudebug-tests--dir)))
    (when (file-exists-p path)
      (load path nil t))))

(require 'docudebug)

(defmacro docudebug-tests--with-dir (var &rest body)
  "Bind VAR to a fresh temporary directory while running BODY."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "docudebug-test" t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defun docudebug-tests--write (dir name content)
  "Write CONTENT to NAME under DIR and return the absolute path."
  (let ((path (expand-file-name name dir)))
    (make-directory (file-name-directory path) t)
    (with-temp-file path (insert content))
    path))

;;;; Parse

(ert-deftest docudebug-parse-latex-paragraphs ()
  (let* ((text "\\documentclass{x}\n\\begin{document}\n\\section{序論}\n本研究は A を示す~\\cite{a,b}。\n\n% comment\n\n\\begin{figure}\n図\n\\end{figure}\n\n手法 B を\n定義する。\n\\end{document}")
         (ps (docudebug-parse-paragraphs 'latex text)))
    (should (= (length ps) 2))
    (should (equal (plist-get (nth 0 ps) :text) "本研究は A を示す~\\cite{a,b}。"))
    (should (equal (plist-get (nth 0 ps) :heading) "序論"))
    (should (equal (plist-get (nth 0 ps) :cites) '("a" "b")))
    (should (equal (plist-get (nth 1 ps) :text) "手法 B を\n定義する。"))
    (dolist (p ps)
      (should (equal (substring text (1- (plist-get p :start)) (1- (plist-get p :end)))
                     (plist-get p :text)))
      (should (equal (plist-get p :id) (secure-hash 'sha256 (plist-get p :text)))))))

(ert-deftest docudebug-parse-latex-no-document-env ()
  (let ((ps (docudebug-parse-paragraphs 'latex "\\section{はじめに}\n一つ目。\n\n二つ目。\n")))
    (should (equal (mapcar (lambda (p) (plist-get p :text)) ps) '("一つ目。" "二つ目。")))
    (should (equal (plist-get (nth 1 ps) :heading) "はじめに"))))

(ert-deftest docudebug-parse-org-paragraphs ()
  (let* ((text "#+title: t\n* 見出し\n:PROPERTIES:\n:ID: x\n:END:\n本文 [cite:@k1;@k2] です。\n\n#+begin_src sh\necho\n#+end_src\n\n二つ目。")
         (ps (docudebug-parse-paragraphs 'org text)))
    (should (= (length ps) 2))
    (should (equal (plist-get (nth 0 ps) :text) "本文 [cite:@k1;@k2] です。"))
    (should (equal (plist-get (nth 0 ps) :heading) "見出し"))
    (should (equal (plist-get (nth 0 ps) :cites) '("k1" "k2")))
    (should (equal (plist-get (nth 1 ps) :text) "二つ目。"))))

(ert-deftest docudebug-parse-citations-variants ()
  (should (equal (docudebug-parse-citations
                  'latex "\\citep[p.~3]{a} \\citet{b, c} \\citealp*{d} \\cite{a}")
                 '("a" "b" "c" "d"))))

(ert-deftest docudebug-parse-latex-root-from-child ()
  (docudebug-tests--with-dir dir
    (let ((main (docudebug-tests--write dir "main.tex" "\\documentclass{x}\n\\begin{document}\n\\input{src/intro}\n\\end{document}\n"))
          (intro (docudebug-tests--write dir "src/intro.tex" "本文。\n")))
      (should (equal (docudebug-parse-latex-root intro) main)))))

(ert-deftest docudebug-parse-latex-root-standalone ()
  (docudebug-tests--with-dir dir
    (let ((x (docudebug-tests--write dir "x.tex" "本文。\n")))
      (should (equal (docudebug-parse-latex-root x) x)))))

(ert-deftest docudebug-parse-latex-members-order ()
  (docudebug-tests--with-dir dir
    (let ((main (docudebug-tests--write dir "main.tex" "\\documentclass{x}\n\\input{src/abst}\n\\include{src/intro}\n\\input{src/missing}\n")))
      (docudebug-tests--write dir "src/abst.tex" "a\n")
      (docudebug-tests--write dir "src/intro.tex" "b\n")
      (should (equal (docudebug-parse-latex-members main)
                     (list main (expand-file-name "src/abst.tex" dir)
                           (expand-file-name "src/intro.tex" dir)))))))

(ert-deftest docudebug-parse-bib-files-latex ()
  (docudebug-tests--with-dir dir
    (let ((main (expand-file-name "main.tex" dir)))
      (should (equal (docudebug-parse-bib-files 'latex main "\\bibliography{j_yourrefs} % note\n")
                     (list (expand-file-name "j_yourrefs.bib" dir))))
      (should (equal (docudebug-parse-bib-files 'latex main "\\addbibresource{refs.bib}\n")
                     (list (expand-file-name "refs.bib" dir)))))))

(ert-deftest docudebug-parse-bib-keys-basic ()
  (docudebug-tests--with-dir dir
    (let ((bib (docudebug-tests--write dir "r.bib" "@article{key1,\n}\n@inproceedings{ key2 ,\n}\n")))
      (should (equal (docudebug-parse-bib-keys (list bib)) '("key1" "key2"))))))

;;;; API

(defun docudebug-tests--await (pred &optional secs)
  "Wait until PRED returns non-nil, for at most SECS seconds (default 5)."
  (with-timeout ((or secs 5) nil)
    (while (not (funcall pred))
      (accept-process-output nil 0.01))
    t))

(defmacro docudebug-tests--with-api (responder &rest body)
  "Run BODY with HTTP answered by RESPONDER and a fresh cache and queue.
RESPONDER is called with (URL HEADERS BODY) and returns (STATUS . STRING).
The answer is delivered asynchronously.  `calls' is bound to the list of
requests made, newest first."
  (declare (indent 1))
  `(let* ((calls nil)
          (cache (make-temp-file "docudebug-cache" t))
          (docudebug-cache-directory cache)
          (docudebug-api-retry-delays '(0 0 0))
          (docudebug-api--queue nil)
          (docudebug-api--in-flight 0)
          (docudebug-api-last-error nil)
          (process-environment (append '("SARASHINA_API_KEY=skey" "LLMJP_API_KEY=lkey")
                                       process-environment))
          (docudebug-api-request-function
           (lambda (url headers body cb)
             (push (list url headers body) calls)
             (let ((r (funcall ,responder url headers body)))
               (run-at-time 0 nil (lambda () (funcall cb (car r) (cdr r))))))))
     (unwind-protect (progn ,@body)
       (delete-directory cache t))))

(defun docudebug-tests--chat-response (content)
  "Return a chat completion response string with CONTENT."
  (json-serialize `(:choices [(:message (:role "assistant" :content ,content))])))

(ert-deftest docudebug-api-embed-request-shape ()
  (let (result done)
    (docudebug-tests--with-api
        (lambda (&rest _) (cons 200 "{\"data\":[{\"embedding\":[0.1,0.2]}]}"))
      (docudebug-api-embed "段落" (lambda (v) (setq result v done t)))
      (should (docudebug-tests--await (lambda () done)))
      (pcase-let ((`(,url ,headers ,body) (car calls)))
        (should (equal url docudebug-embedding-url))
        (should (equal (cdr (assoc "Authorization" headers)) "Bearer skey"))
        (let ((json (json-parse-string body :object-type 'plist)))
          (should (equal (plist-get json :model) "sarashina3-embedding"))
          (should (equal (plist-get json :input) "段落"))
          (should (equal (plist-get json :task_type) "SEMANTIC_SIMILARITY")))))
    (should (equal result [0.1 0.2]))))

(ert-deftest docudebug-api-serial ()
  (let ((max-seen 0) (n 0))
    (docudebug-tests--with-api
        (lambda (&rest _)
          (setq max-seen (max max-seen docudebug-api--in-flight))
          (cons 200 (docudebug-tests--chat-response "ok")))
      (dotimes (i 3)
        (docudebug-api-chat "s" (format "u%d" i) (lambda (_) (cl-incf n))))
      (should (docudebug-tests--await (lambda () (= n 3))))
      (should (= (length calls) 3)))
    (should (= max-seen 1))))

(ert-deftest docudebug-api-retry-429 ()
  (let ((answers (list (cons 429 "") (cons 429 "") (cons 200 (docudebug-tests--chat-response "ok"))))
        result done)
    (docudebug-tests--with-api (lambda (&rest _) (pop answers))
      (docudebug-api-chat "s" "u" (lambda (r) (setq result r done t)))
      (should (docudebug-tests--await (lambda () done)))
      (should (= (length calls) 3)))
    (should (equal result "ok"))))

(ert-deftest docudebug-api-error-calls-back-nil ()
  (let (result done)
    (docudebug-tests--with-api (lambda (&rest _) (cons 401 "{\"error\":\"bad key\"}"))
      (docudebug-api-chat "s" "u" (lambda (r) (setq result r done t)))
      (should (docudebug-tests--await (lambda () done)))
      (should (= (length calls) 1))
      (should docudebug-api-last-error))
    (should-not result)))

(ert-deftest docudebug-api-cache-hit ()
  (let ((n 0))
    (docudebug-tests--with-api (lambda (&rest _) (cons 200 (docudebug-tests--chat-response "ok")))
      (docudebug-api-chat "s" "u" (lambda (_) (cl-incf n)))
      (should (docudebug-tests--await (lambda () (= n 1))))
      (docudebug-api-chat "s" "u" (lambda (_) (cl-incf n)))
      (should (docudebug-tests--await (lambda () (= n 2))))
      (should (= (length calls) 1))
      (docudebug-api-chat "s" "u" (lambda (_) (cl-incf n)) t)
      (should (docudebug-tests--await (lambda () (= n 3))))
      (should (= (length calls) 2)))))

(ert-deftest docudebug-api-missing-key ()
  (let (result done)
    (docudebug-tests--with-api (lambda (&rest _) (cons 200 (docudebug-tests--chat-response "ok")))
      (let ((process-environment (cons "LLMJP_API_KEY=" process-environment)))
        (docudebug-api-chat "s" "u" (lambda (r) (setq result r done t)))
        (should (docudebug-tests--await (lambda () done)))
        (should (null calls))
        (should (string-match-p "LLMJP_API_KEY" docudebug-api-last-error))))
    (should-not result)))

(ert-deftest docudebug-api-extract-json-thinking ()
  (should (equal (docudebug-api-extract-json "考えます…\n{\"a\": {\"b\": \"}\"}}\n以上")
                 '(:a (:b "}")))))

(ert-deftest docudebug-api-extract-json-broken ()
  (should-not (docudebug-api-extract-json "{\"a\": 1"))
  (should-not (docudebug-api-extract-json "JSON なし")))

;;;; Graph

(defun docudebug-tests--doc (nodes &optional edges)
  "Return a doc holding NODES (plists with at least :id) and EDGES."
  (let ((doc (make-docudebug-doc :root "/r" :mode 'org :files '("/r")
                                 :nodes (make-hash-table :test 'equal)
                                 :order (list (cons "/r" (mapcar (lambda (n) (plist-get n :id)) nodes)))
                                 :edges edges
                                 :notes (make-hash-table :test 'equal)
                                 :warnings (make-hash-table :test 'equal)
                                 :generation 0)))
    (dolist (n nodes) (puthash (plist-get n :id) (append n (list :file "/r")) (docudebug-doc-nodes doc)))
    doc))

(ert-deftest docudebug-graph-diff-change ()
  (should (equal (docudebug-graph-diff '("a" "b" "c") '("a" "x" "c"))
                 '(:added nil :removed nil :changed (("b" . "x")))))
  (should (equal (docudebug-graph-diff '("a" "b") '("a" "b" "d"))
                 '(:added ("d") :removed nil :changed nil)))
  (should (equal (docudebug-graph-diff '("a" "b" "c") '("a" "c"))
                 '(:added nil :removed ("b") :changed nil)))
  (should (equal (docudebug-graph-diff '("a" "b" "c") '("a" "x" "y" "c"))
                 '(:added ("y") :removed nil :changed (("b" . "x"))))))

(ert-deftest docudebug-graph-candidates-lexical ()
  (let ((doc (docudebug-tests--doc '((:id "A" :defines ("RAG") :uses nil)
                                     (:id "B" :defines nil :uses ("RAG"))
                                     (:id "C" :defines nil :uses ("X"))))))
    (should (equal (docudebug-graph-candidates doc "A") '("B")))))

(ert-deftest docudebug-graph-candidates-semantic ()
  (let ((doc (docudebug-tests--doc '((:id "A" :embedding [1.0 0.0])
                                     (:id "B" :embedding [0.8 0.6])
                                     (:id "C" :embedding [0.0 1.0])
                                     (:id "D" :embedding [0.7 0.71414284]))))
        (docudebug-similarity-threshold 0.7))
    (should (equal (sort (docudebug-graph-candidates doc "A") #'string<) '("B" "D")))
    (should (< (abs (- (docudebug-graph-cosine [1.0 0.0] [0.8 0.6]) 0.8)) 1e-9))))

(ert-deftest docudebug-graph-candidates-bypass ()
  (let ((doc (docudebug-tests--doc '((:id "A" :embedding [1.0 0.0])
                                     (:id "C" :embedding [0.0 1.0]))
                                   '((:from "C" :to "A" :type Supports :term nil :explanation "e")))))
    (should (equal (docudebug-graph-candidates doc "A") '("C")))))

(ert-deftest docudebug-graph-candidates-top-k ()
  (let* ((nodes (cons '(:id "A" :embedding [1.0 0.0])
                      (cl-loop for i from 1 to 7
                               collect (list :id (format "N%d" i)
                                             :embedding (vector 1.0 (* i 0.05))))))
         (doc (docudebug-tests--doc nodes))
         (docudebug-semantic-top-k 5))
    (should (equal (sort (docudebug-graph-candidates doc "A") #'string<)
                   '("N1" "N2" "N3" "N4" "N5")))))

(ert-deftest docudebug-graph-replace-keeps-depends ()
  (let ((doc (docudebug-tests--doc '((:id "A") (:id "B"))
                                   (list '(:from "A" :to "B" :type Depends_Context :term "RAG" :explanation "")
                                         '(:from "B" :to "A" :type Supports :term nil :explanation "")))))
    (docudebug-graph-replace-edges doc "A" nil '("B"))
    (should (equal (docudebug-doc-edges doc)
                   '((:from "A" :to "B" :type Depends_Context :term "RAG" :explanation ""))))))

(ert-deftest docudebug-graph-errors-broken ()
  (let ((doc (docudebug-tests--doc '((:id "P" :cites ("a" "z"))))))
    (setf (docudebug-doc-bib-keys doc) '("a"))
    (should (equal (mapcar #'cadr (docudebug-graph-errors doc)) '(Broken_Evidence)))
    (setf (docudebug-doc-disabled doc) '("a"))
    (should (= (length (docudebug-graph-errors doc)) 2))))

(ert-deftest docudebug-graph-errors-missing-definition ()
  (let ((edge '(:from "Q" :to "P" :type Depends_Context :term "RAG" :explanation "")))
    (should (equal (mapcar (lambda (e) (list (car e) (cadr e)))
                           (docudebug-graph-errors (docudebug-tests--doc '((:id "P")) (list edge))))
                   '(("P" Missing_Definition))))
    (should (= 1 (length (docudebug-graph-errors
                          (docudebug-tests--doc '((:id "P") (:id "Q" :defines ("LLM"))) (list edge))))))
    (should (null (docudebug-graph-errors
                   (docudebug-tests--doc '((:id "P") (:id "Q" :defines ("RAG"))) (list edge)))))))

;;;; LLM

(defmacro docudebug-tests--with-chat (answer &rest body)
  "Run BODY with `docudebug-api-chat' answering ANSWER synchronously.
`prompts' is bound to the list of (SYSTEM USER) received, newest first."
  (declare (indent 1))
  `(let ((prompts nil))
     (cl-letf (((symbol-function 'docudebug-api-chat)
                (lambda (system user cb &optional _no-cache)
                  (push (list system user) prompts)
                  (funcall cb ,answer))))
       ,@body)))

(ert-deftest docudebug-llm-terms-parse ()
  (let (result)
    (docudebug-tests--with-chat "考え中\n{\"defines\":[\"RAG\"],\"uses\":[\"LLM\"]}"
      (docudebug-llm-terms "RAG を定義する段落" (lambda (r) (setq result r)))
      (should (string-match-p "RAG を定義する段落" (cadr (car prompts)))))
    (should (equal result '(:defines ("RAG") :uses ("LLM"))))))

(ert-deftest docudebug-llm-classify-direction ()
  (let (result)
    (docudebug-tests--with-chat "{\"relation\":\"Supports\",\"direction\":\"b->a\",\"explanation\":\"e\"}"
      (docudebug-llm-classify '(:id "A" :text "a") '(:id "B" :text "b") (lambda (r) (setq result r))))
    (should (equal result '(:from "B" :to "A" :type Supports :term nil :explanation "e")))))

(ert-deftest docudebug-llm-classify-none-and-unknown ()
  (let (r1 (r2 'unset))
    (docudebug-tests--with-chat "{\"relation\":\"None\"}"
      (docudebug-llm-classify '(:id "A" :text "a") '(:id "B" :text "b") (lambda (r) (setq r1 r))))
    (docudebug-tests--with-chat "{\"relation\":\"Foo\",\"direction\":\"a->b\"}"
      (docudebug-llm-classify '(:id "A" :text "a") '(:id "B" :text "b") (lambda (r) (setq r2 r))))
    (should (eq r1 'none))
    (should (null r2))))

(ert-deftest docudebug-llm-classify-context ()
  (docudebug-tests--with-chat "{\"relation\":\"None\"}"
    (docudebug-llm-classify '(:id "A" :text "本文A" :defines ("RAG"))
                            '(:id "B" :text "本文B" :defines ("BM25"))
                            #'ignore)
    (let ((user (cadr (car prompts))))
      (dolist (s '("本文A" "本文B" "RAG" "BM25"))
        (should (string-match-p s user))))))

(ert-deftest docudebug-llm-warnings-parse ()
  (let (r1 (r2 'unset) r3)
    (docudebug-tests--with-chat "{\"warnings\":[{\"type\":\"Weak_Argument\",\"message\":\"m\"}]}"
      (docudebug-llm-warnings '(:id "A" :text "a") nil nil (lambda (r) (setq r1 r))))
    (docudebug-tests--with-chat "{\"warnings\":[]}"
      (docudebug-llm-warnings '(:id "A" :text "a") nil nil (lambda (r) (setq r2 r))))
    (docudebug-tests--with-chat "壊れた"
      (docudebug-llm-warnings '(:id "A" :text "a") nil nil (lambda (r) (setq r3 r))))
    (should (equal r1 '((:type "Weak_Argument" :message "m"))))
    (should (null r2))
    (should (eq r3 'failed))))

(ert-deftest docudebug-llm-weaken-strips ()
  (let (result)
    (docudebug-tests--with-chat "{\"text\":\"弱めた文\"}"
      (docudebug-llm-weaken '(:id "A" :text "強い文") nil nil (lambda (r) (setq result r))))
    (should (equal result "弱めた文"))))

;;;; Analyze

(defvar docudebug-tests--calls nil
  "Alist of (STEP . ARG) recorded by the analysis stubs, newest first.")

(defmacro docudebug-tests--with-stub-llm (&rest body)
  "Run BODY with deterministic asynchronous stubs for every API step.
A paragraph defines X when it contains \"定義:X\" and uses X when it
contains \"X を使う\".  A paragraph containing \"壊\" makes term
extraction fail."
  (declare (indent 0))
  `(let ((docudebug-tests--calls nil))
     (cl-letf (((symbol-function 'docudebug-llm-minor-edit-p) (lambda (_a _b cb) (funcall cb nil)))
               ((symbol-function 'docudebug-llm-terms)
                (lambda (text cb)
                  (push (cons 'terms text) docudebug-tests--calls)
                  (run-at-time 0 nil cb
                               (unless (string-search "壊" text)
                                 (list :defines (and (string-match "定義:\\([A-Za-z]+\\)" text)
                                                     (list (match-string 1 text)))
                                       :uses (and (string-match "\\([A-Za-z]+\\) を使う" text)
                                                  (list (match-string 1 text))))))))
               ((symbol-function 'docudebug-api-embed)
                (lambda (text cb)
                  (push (cons 'embed text) docudebug-tests--calls)
                  (run-at-time 0 nil cb [1.0 0.0])))
               ((symbol-function 'docudebug-llm-classify)
                (lambda (a b cb)
                  (push (cons 'classify (list (plist-get a :id) (plist-get b :id))) docudebug-tests--calls)
                  (let ((ab (seq-intersection (plist-get a :defines) (plist-get b :uses)))
                        (ba (seq-intersection (plist-get b :defines) (plist-get a :uses))))
                    (run-at-time 0 nil cb
                                 (cond (ab (list :from (plist-get a :id) :to (plist-get b :id)
                                                 :type 'Depends_Context :term (car ab) :explanation ""))
                                       (ba (list :from (plist-get b :id) :to (plist-get a :id)
                                                 :type 'Depends_Context :term (car ba) :explanation ""))
                                       (t 'none))))))
               ((symbol-function 'docudebug-llm-warnings)
                (lambda (node _premises _cites cb)
                  (push (cons 'warnings (plist-get node :text)) docudebug-tests--calls)
                  (run-at-time 0 nil cb nil))))
       ,@body)))

(defun docudebug-tests--steps (step)
  "Return the recorded arguments of STEP."
  (mapcar #'cdr (seq-filter (lambda (c) (eq (car c) step)) docudebug-tests--calls)))

(defun docudebug-tests--run (doc texts)
  "Run the analysis of DOC with TEXTS and wait for it."
  (let (done)
    (docudebug-analyze doc texts (lambda (_) (setq done t)))
    (should (docudebug-tests--await (lambda () done)))))

(defconst docudebug-tests--org3 "定義:RAG です。\n\nRAG を使う 段落。\n\n無関係な段落。\n")

(ert-deftest docudebug-reject-stale-proposal ()
  (with-temp-buffer
    (insert "A")
    (let ((proposal (list (current-buffer) "id" "B" (buffer-chars-modified-tick))))
      (insert "C")
      (with-temp-buffer
        (setq-local docudebug--proposal proposal)
        (should-error (docudebug-proposal-accept) :type 'user-error))
      (should (equal (buffer-string) "AC")))))

(defun docudebug-tests--text-id (doc text)
  "Return the id of the paragraph of DOC whose text is TEXT."
  (let (found)
    (maphash (lambda (id n) (when (equal (plist-get n :text) text) (setq found id)))
             (docudebug-doc-nodes doc))
    found))

(ert-deftest docudebug-analyze-full ()
  (docudebug-tests--with-dir dir
    (let* ((file (docudebug-tests--write dir "a.org" docudebug-tests--org3))
           (doc (docudebug-analyze-make-doc file 'org)))
      (docudebug-tests--with-stub-llm
        (docudebug-tests--run doc nil)
        (should (= (hash-table-count (docudebug-doc-nodes doc)) 3))
        (should (equal (docudebug-doc-edges doc)
                       (list (list :from (docudebug-tests--text-id doc "定義:RAG です。")
                                   :to (docudebug-tests--text-id doc "RAG を使う 段落。")
                                   :type 'Depends_Context :term "RAG" :explanation ""))))
        (should (= (length (docudebug-tests--steps 'warnings)) 3))))))

(ert-deftest docudebug-analyze-incremental-scope ()
  (docudebug-tests--with-dir dir
    (let* ((file (docudebug-tests--write dir "a.org" docudebug-tests--org3))
           (doc (docudebug-analyze-make-doc file 'org)))
      (docudebug-tests--with-stub-llm
        (docudebug-tests--run doc nil)
        (setq docudebug-tests--calls nil)
        (docudebug-tests--run doc (list (cons file "定義:RAG です。\n\nRAG を使う 段落 改。\n\n無関係な段落。\n")))
        (should (equal (docudebug-tests--steps 'terms) '("RAG を使う 段落 改。")))
        (should (= (length (docudebug-tests--steps 'embed)) 1))
        (should (equal (sort (docudebug-tests--steps 'warnings) #'string<)
                       (sort (list "RAG を使う 段落 改。" "定義:RAG です。") #'string<)))))))

(ert-deftest docudebug-analyze-notes ()
  (docudebug-tests--with-dir dir
    (let* ((file (docudebug-tests--write dir "a.org" docudebug-tests--org3))
           (doc (docudebug-analyze-make-doc file 'org)))
      (docudebug-tests--with-stub-llm
        (docudebug-tests--run doc nil)
        (should (= (hash-table-count (docudebug-doc-notes doc)) 0))
        (docudebug-tests--run doc (list (cons file "定義:RAG です。\n\nRAG を使う 段落 改。\n\n無関係な段落。\n")))
        (should (equal (gethash (docudebug-tests--text-id doc "定義:RAG です。") (docudebug-doc-notes doc))
                       (list (docudebug-tests--text-id doc "RAG を使う 段落 改。"))))))))

(ert-deftest docudebug-analyze-missing-definition ()
  (docudebug-tests--with-dir dir
    (let* ((file (docudebug-tests--write dir "a.org" docudebug-tests--org3))
           (doc (docudebug-analyze-make-doc file 'org)))
      (docudebug-tests--with-stub-llm
        (docudebug-tests--run doc nil)
        (docudebug-tests--run doc (list (cons file "定義は削除。\n\nRAG を使う 段落。\n\n無関係な段落。\n")))
        (should (equal (mapcar (lambda (e) (list (car e) (cadr e))) (docudebug-graph-errors doc))
                       (list (list (docudebug-tests--text-id doc "RAG を使う 段落。") 'Missing_Definition))))))))

(ert-deftest docudebug-analyze-stale-generation-dropped ()
  (docudebug-tests--with-dir dir
    (let* ((file (docudebug-tests--write dir "a.org" docudebug-tests--org3))
           (doc (docudebug-analyze-make-doc file 'org))
           first second)
      (docudebug-tests--with-stub-llm
        (docudebug-analyze doc nil (lambda (_) (setq first t)))
        (docudebug-analyze doc nil (lambda (_) (setq second t)))
        (should (docudebug-tests--await (lambda () second)))
        (accept-process-output nil 0.05)
        (should-not first)))))

(ert-deftest docudebug-analyze-bad-llm-output ()
  (docudebug-tests--with-dir dir
    (let* ((file (docudebug-tests--write dir "a.org" "壊れる 段落。\n\n定義:RAG です。\n"))
           (doc (docudebug-analyze-make-doc file 'org)))
      (docudebug-tests--with-stub-llm
        (docudebug-tests--run doc nil)
        (let ((n (docudebug-graph-node doc (docudebug-tests--text-id doc "壊れる 段落。"))))
          (should n)
          (should (null (plist-get n :defines))))))))

;;;; Mode

(defmacro docudebug-tests--with-buffers (bindings &rest body)
  "Open files in fundamental mode as BINDINGS ((VAR PATH MODE) ...) and run BODY.
The buffers are killed afterwards without saving."
  (declare (indent 1))
  `(let ((docudebug--docs (make-hash-table :test 'equal))
         (docudebug--status (make-hash-table :test 'equal))
         (bufs nil))
     (unwind-protect
         (let* ,(mapcar (lambda (b)
                          `(,(car b)
                            (let ((auto-mode-alist nil) (enable-local-variables nil)
                                  (buf (find-file-noselect ,(nth 1 b))))
                              (push buf bufs)
                              (with-current-buffer buf
                                (setq-local docudebug-document-mode ,(nth 2 b)))
                              buf)))
                        bindings)
           ,@body)
       (dolist (b bufs)
         (when (buffer-live-p b)
           (with-current-buffer b
             (when docudebug-mode (docudebug-mode -1))
             (set-buffer-modified-p nil))
           (kill-buffer b))))))

(defun docudebug-tests--wait-idle (buffer)
  "Wait until the document of BUFFER is not being analysed."
  (should (docudebug-tests--await
           (lambda ()
             (with-current-buffer buffer
               (not (eq (car (gethash (docudebug-doc-root docudebug--doc) docudebug--status))
                        'running)))))))

(defun docudebug-tests--report (buffer)
  "Return the diagnostics `docudebug-flymake' reports in BUFFER."
  (with-current-buffer buffer
    (let (result)
      (docudebug-flymake (lambda (diags &rest _) (setq result diags)))
      (mapcar (lambda (d) (list (flymake-diagnostic-type d)
                                (buffer-substring-no-properties (flymake-diagnostic-beg d)
                                                                (flymake-diagnostic-end d))
                                (string-trim-left (flymake-diagnostic-text d))))
              result))))

(ert-deftest docudebug-flymake-diagnostics ()
  (docudebug-tests--with-dir dir
    (let ((file (docudebug-tests--write dir "a.org" "根拠は [cite:@z] です。\n\n普通の段落。\n")))
      (docudebug-tests--with-stub-llm
        (docudebug-tests--with-buffers ((b file 'org))
          (with-current-buffer b (docudebug-mode 1))
          (docudebug-tests--wait-idle b)
          (with-current-buffer b
            (puthash (docudebug-tests--text-id docudebug--doc "普通の段落。")
                     '((:type "Weak_Argument" :message "根拠が弱い"))
                     (docudebug-doc-warnings docudebug--doc)))
          (should (equal (docudebug-tests--report b)
                         '((:error "根拠は [cite:@z] です。" "[Broken Evidence] 引用キー z が bib にありません")
                           (:warning "普通の段落。" "[Weak_Argument] 根拠が弱い")))))))))

(ert-deftest docudebug-flymake-relocates ()
  (docudebug-tests--with-dir dir
    (let ((file (docudebug-tests--write dir "a.org" "一つ目 [cite:@x]。\n\n二つ目 [cite:@y]。\n\n三つ目 [cite:@z]。\n")))
      (docudebug-tests--with-stub-llm
        (docudebug-tests--with-buffers ((b file 'org))
          (with-current-buffer b
            (docudebug-mode 1)
            (docudebug-tests--wait-idle b)
            (goto-char (point-min))
            (insert "追加の行。\n\n")
            (goto-char (point-min))
            (search-forward "二つ目")
            (delete-region (line-beginning-position) (1+ (line-end-position))))
          (should (equal (mapcar #'cadr (docudebug-tests--report b))
                         '("一つ目 [cite:@x]。" "三つ目 [cite:@z]。"))))))))

(ert-deftest docudebug-mode-save-triggers ()
  (docudebug-tests--with-dir dir
    (let ((file (docudebug-tests--write dir "a.org" "段落。\n")) (runs 0))
      (cl-letf (((symbol-function 'docudebug-analyze)
                 (lambda (&rest _) (cl-incf runs))))
        (docudebug-tests--with-buffers ((b file 'org))
          (with-current-buffer b
            (docudebug-mode 1)
            (should (= runs 1))
            (goto-char (point-max))
            (insert "\n追加。\n")
            (let ((before-save-hook nil)) (save-buffer))
            (should (= runs 2))))))))

(ert-deftest docudebug-mode-latex-shared-doc ()
  (docudebug-tests--with-dir dir
    (let ((main (docudebug-tests--write dir "main.tex" "\\documentclass{x}\n\\begin{document}\n\\input{src/intro}\n\\end{document}\n"))
          (intro (docudebug-tests--write dir "src/intro.tex" "序論の段落。\n")))
      (docudebug-tests--with-stub-llm
        (docudebug-tests--with-buffers ((m main 'latex) (i intro 'latex))
          (with-current-buffer m (docudebug-mode 1))
          (with-current-buffer i (docudebug-mode 1))
          (should (eq (buffer-local-value 'docudebug--doc m) (buffer-local-value 'docudebug--doc i)))
          (docudebug-tests--wait-idle i)
          (should (docudebug-tests--text-id (buffer-local-value 'docudebug--doc i) "序論の段落。")))))))

(ert-deftest docudebug-mode-missing-key ()
  (docudebug-tests--with-dir dir
    (let ((file (docudebug-tests--write dir "a.org" "段落。\n")))
      (docudebug-tests--with-api (lambda (&rest _) (cons 200 ""))
        (let ((process-environment (append '("LLMJP_API_KEY=" "SARASHINA_API_KEY=") process-environment)))
          (docudebug-tests--with-buffers ((b file 'org))
            (with-current-buffer b (docudebug-mode 1))
            (docudebug-tests--wait-idle b)
            (should (null calls))
            (should (string-match-p "DD:エラー" (with-current-buffer b (docudebug--mode-line))))))))))

(ert-deftest docudebug-weaken-accept ()
  (docudebug-tests--with-dir dir
    (let ((file (docudebug-tests--write dir "a.org" "強い主張です。\n\n別の段落。\n")))
      (docudebug-tests--with-stub-llm
        (cl-letf (((symbol-function 'docudebug-llm-weaken)
                   (lambda (_n _p _c cb) (funcall cb "弱めた文"))))
          (docudebug-tests--with-buffers ((b file 'org))
            (with-current-buffer b
              (docudebug-mode 1)
              (docudebug-tests--wait-idle b)
              (goto-char (point-min))
              (docudebug-weaken-claim))
            (with-current-buffer "*docudebug-proposal*"
              (docudebug-proposal-accept))
            (with-current-buffer b
              (should (equal (buffer-string) "弱めた文\n\n別の段落。\n"))
              (should (buffer-modified-p)))))))))

(ert-deftest docudebug-toggle-source-errors ()
  (docudebug-tests--with-dir dir
    (let ((file (docudebug-tests--write dir "a.org" "#+bibliography: r.bib\n根拠 [cite:@a]。\n")))
      (docudebug-tests--write dir "r.bib" "@article{a,\n}\n")
      (docudebug-tests--with-stub-llm
        (docudebug-tests--with-buffers ((b file 'org))
          (with-current-buffer b
            (docudebug-mode 1)
            (docudebug-tests--wait-idle b)
            (should (null (docudebug-graph-errors docudebug--doc)))
            (docudebug-toggle-source "a")
            (should (equal (mapcar #'cadr (docudebug-graph-errors docudebug--doc)) '(Broken_Evidence)))
            (docudebug-toggle-source "a")
            (should (null (docudebug-graph-errors docudebug--doc)))))))))

(ert-deftest docudebug-duplicate-ids ()
  (let ((a (docudebug-parse-paragraphs 'org "A\n\nA" "/a"))
        (b (docudebug-parse-paragraphs 'org "A" "/b")))
    (should (= 3 (length (delete-dups (mapcar (lambda (p) (plist-get p :id))
                                              (append a b))))))))

(ert-deftest docudebug-minor-response ()
  (dolist (answer '(nil "{}" "{\"minor\":false}" "{\"minor\":true}"))
    (docudebug-tests--with-chat answer
      (let ((result 'pending))
        (docudebug-llm-minor-edit-p "A" "B" (lambda (r) (setq result r)))
        (should (eq result (equal answer "{\"minor\":true}")))))))

(ert-deftest docudebug-minor-analysis ()
  (docudebug-tests--with-dir dir
    (let* ((file (docudebug-tests--write dir "a.org" docudebug-tests--org3))
           (doc (docudebug-analyze-make-doc file 'org)))
      (docudebug-tests--with-stub-llm
        (docudebug-tests--run doc nil)
        (setq docudebug-tests--calls nil)
        (cl-letf (((symbol-function 'docudebug-llm-minor-edit-p)
                   (lambda (_a _b cb) (run-at-time 0 nil cb t))))
          (docudebug-tests--run doc (list (cons file (string-replace "です。" "です！" docudebug-tests--org3)))))
        (should-not (docudebug-tests--steps 'terms))
        (should-not (docudebug-tests--steps 'embed))
        (should-not (docudebug-tests--steps 'classify))
        (let ((id (docudebug-tests--text-id doc "定義:RAG です！")))
          (should (equal (plist-get (car (docudebug-doc-edges doc)) :from) id))
          (should (equal (plist-get (docudebug-graph-node doc id) :defines) '("RAG"))))))))

(ert-deftest docudebug-weaken-duplicate ()
  (docudebug-tests--with-dir dir
    (let ((file (docudebug-tests--write dir "a.org" "強い主張です。\n\n強い主張です。\n")))
      (docudebug-tests--with-stub-llm
        (cl-letf (((symbol-function 'docudebug-llm-weaken)
                   (lambda (_n _p _c cb) (funcall cb "弱めた文"))))
          (docudebug-tests--with-buffers ((b file 'org))
            (with-current-buffer b
              (docudebug-mode 1)
              (docudebug-tests--wait-idle b)
              (goto-char (1- (point-max)))
              (docudebug-weaken-claim))
            (with-current-buffer "*docudebug-proposal*"
              (docudebug-proposal-accept))
            (with-current-buffer b
              (should (equal (buffer-string) "強い主張です。\n\n弱めた文\n"))
              (should (buffer-modified-p)))))))))

(provide 'docudebug-tests)
;;; docudebug-tests.el ends here
