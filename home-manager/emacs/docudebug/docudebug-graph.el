;;; docudebug-graph.el --- Paragraph dependency graph for docudebug -*- lexical-binding: t; -*-

;;; Commentary:

;; The document model of docudebug: paragraph nodes, typed edges between
;; them, the diff of paragraph sequences, candidate pairs for the LLM and
;; the deterministic error rules.

;;; Code:

(require 'cl-lib)
(require 'seq)

(defcustom docudebug-similarity-threshold 0.7
  "Minimum cosine similarity for a semantic candidate pair."
  :type 'number
  :group 'docudebug)

(defcustom docudebug-lexical-top-k 5
  "Number of lexical candidates kept per paragraph."
  :type 'integer
  :group 'docudebug)

(defcustom docudebug-semantic-top-k 5
  "Number of semantic candidates kept per paragraph."
  :type 'integer
  :group 'docudebug)

(cl-defstruct docudebug-doc
  "A document analysed by docudebug.
NODES maps paragraph ids to node plists.  ORDER is an alist from file to
the ids of its paragraphs.  EDGES is a list of edge plists.  NOTES maps an
id to the ids of edited paragraphs that may affect it.  WARNINGS maps an
id to a list of (:type :message) plists."
  root mode files nodes order edges bib-keys disabled notes warnings
  (generation 0))

(defun docudebug-graph--lcs (a b)
  "Return the elements of a longest common subsequence of lists A and B."
  (let* ((av (vconcat a)) (bv (vconcat b))
         (n (length av)) (m (length bv))
         (tbl (make-vector (1+ n) nil)))
    (dotimes (i (1+ n)) (aset tbl i (make-vector (1+ m) 0)))
    (cl-loop for i from (1- n) downto 0 do
             (cl-loop for j from (1- m) downto 0 do
                      (aset (aref tbl i) j
                            (if (equal (aref av i) (aref bv j))
                                (1+ (aref (aref tbl (1+ i)) (1+ j)))
                              (max (aref (aref tbl (1+ i)) j)
                                   (aref (aref tbl i) (1+ j)))))))
    (let ((i 0) (j 0) out)
      (while (and (< i n) (< j m))
        (cond ((equal (aref av i) (aref bv j))
               (push (aref av i) out) (cl-incf i) (cl-incf j))
              ((>= (aref (aref tbl (1+ i)) j) (aref (aref tbl i) (1+ j))) (cl-incf i))
              (t (cl-incf j))))
      (nreverse out))))

(defun docudebug-graph-diff (old new)
  "Compare the id lists OLD and NEW.
Return (:added IDS :removed IDS :changed ((OLD-ID . NEW-ID) ...)).
Removed and added ids in the same gap between unchanged ids are paired
as changed, in order."
  (let ((common (docudebug-graph--lcs old new))
        added removed changed)
    (cl-flet ((gap (lst stop)
                (let (out)
                  (while (and lst (not (equal (car lst) stop)))
                    (push (pop lst) out))
                  (cons (nreverse out) lst))))
      (dolist (anchor (append common (list :end)))
        (let* ((go (gap old anchor)) (gn (gap new anchor))
               (os (car go)) (ns (car gn)))
          (setq old (cdr (cdr go)) new (cdr (cdr gn)))
          (while (and os ns) (push (cons (pop os) (pop ns)) changed))
          (setq removed (append removed os) added (append added ns)))))
    (list :added added :removed removed :changed (nreverse changed))))

(defun docudebug-graph-cosine (a b)
  "Return the cosine similarity of the vectors A and B."
  (let ((dot 0.0) (na 0.0) (nb 0.0))
    (dotimes (i (min (length a) (length b)))
      (let ((x (float (aref a i))) (y (float (aref b i))))
        (setq dot (+ dot (* x y)) na (+ na (* x x)) nb (+ nb (* y y)))))
    (if (or (zerop na) (zerop nb)) 0.0 (/ dot (sqrt (* na nb))))))

(defun docudebug-graph-node (doc id)
  "Return the node of ID in DOC."
  (gethash id (docudebug-doc-nodes doc)))

(defun docudebug-graph-neighbors (doc id)
  "Return the ids connected to ID by an edge in DOC."
  (let (out)
    (dolist (e (docudebug-doc-edges doc))
      (cond ((equal (plist-get e :from) id) (push (plist-get e :to) out))
            ((equal (plist-get e :to) id) (push (plist-get e :from) out))))
    (delete-dups (nreverse out))))

(defun docudebug-graph--lexical-score (a b)
  "Return how many terms the nodes A and B define and use in common."
  (+ (length (seq-intersection (plist-get a :defines) (plist-get b :uses)))
     (length (seq-intersection (plist-get b :defines) (plist-get a :uses)))))

(defun docudebug-graph--top (scored k)
  "Return the ids of the K highest scores in SCORED, a list of (ID . SCORE)."
  (mapcar #'car (seq-take (sort (copy-sequence scored) (lambda (x y) (> (cdr x) (cdr y)))) k)))

(defun docudebug-graph-candidates (doc id)
  "Return ids that should be checked for a relation with ID in DOC."
  (let ((node (docudebug-graph-node doc id)) lexical semantic)
    (maphash
     (lambda (other n)
       (unless (equal other id)
         (let ((score (docudebug-graph--lexical-score node n)))
           (when (> score 0) (push (cons other score) lexical)))
         (let ((ea (plist-get node :embedding)) (eb (plist-get n :embedding)))
           (when (and ea eb)
             (let ((sim (docudebug-graph-cosine ea eb)))
               (when (>= sim docudebug-similarity-threshold)
                 (push (cons other sim) semantic)))))))
     (docudebug-doc-nodes doc))
    (delete-dups
     (append (docudebug-graph--top lexical docudebug-lexical-top-k)
             (docudebug-graph--top semantic docudebug-semantic-top-k)
             (docudebug-graph-neighbors doc id)))))

(defun docudebug-graph-replace-edges (doc id new-edges candidates)
  "Replace the edges between ID and CANDIDATES in DOC with NEW-EDGES.
Existing Depends_Context edges from ID are kept, so that a removed
definition is reported as an error rather than silently forgotten."
  (let ((kept (seq-remove
               (lambda (e)
                 (let ((from (plist-get e :from)) (to (plist-get e :to)))
                   (and (or (and (equal from id) (member to candidates))
                            (and (equal to id) (member from candidates)))
                        (not (and (equal from id) (eq (plist-get e :type) 'Depends_Context))))))
               (docudebug-doc-edges doc))))
    (setf (docudebug-doc-edges doc)
          (append kept
                  (seq-remove
                   (lambda (e)
                     (seq-find (lambda (k)
                                 (and (equal (plist-get k :from) (plist-get e :from))
                                      (equal (plist-get k :to) (plist-get e :to))
                                      (eq (plist-get k :type) (plist-get e :type))))
                               kept))
                   new-edges)))))

(defun docudebug-graph-errors (doc)
  "Return the deterministic errors in DOC as (ID TYPE MESSAGE)."
  (let (out)
    (maphash
     (lambda (id node)
       (dolist (key (plist-get node :cites))
         (cond ((member key (docudebug-doc-disabled doc))
                (push (list id 'Broken_Evidence
                            (format "引用キー %s は無効にした出典です" key))
                      out))
               ((not (member key (docudebug-doc-bib-keys doc)))
                (push (list id 'Broken_Evidence
                            (format "引用キー %s が bib にありません" key))
                      out)))))
     (docudebug-doc-nodes doc))
    (dolist (e (docudebug-doc-edges doc))
      (when (eq (plist-get e :type) 'Depends_Context)
        (let ((to (plist-get e :to)) (term (plist-get e :term))
              (from-node (docudebug-graph-node doc (plist-get e :from))))
          (when (docudebug-graph-node doc to)
            (cond ((null from-node)
                   (push (list to 'Missing_Definition
                               (format "用語「%s」を定義していた段落がなくなりました" (or term "?")))
                         out))
                  ((and term (not (member term (plist-get from-node :defines))))
                   (push (list to 'Missing_Definition
                               (format "用語「%s」の定義が元の段落から消えました" term))
                         out)))))))
    (nreverse out)))

(provide 'docudebug-graph)
;;; docudebug-graph.el ends here
