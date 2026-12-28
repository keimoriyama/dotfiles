;;; docudebug-analyze.el --- Analysis pipeline of docudebug -*- lexical-binding: t; -*-

;;; Commentary:

;; Builds and updates the paragraph graph of a document.  The first run
;; analyses every paragraph; later runs diff the paragraph sequences and
;; only re-analyse the paragraphs that changed, then re-check warnings for
;; them and their neighbours (Logic Slicing).  A run is abandoned when a
;; newer one starts on the same document.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'docudebug-parse)
(require 'docudebug-api)
(require 'docudebug-graph)
(require 'docudebug-llm)

(defun docudebug-analyze--read (file)
  "Return the contents of FILE, or an empty string."
  (or (docudebug-parse--read file) ""))

(defun docudebug-analyze-make-doc (root mode)
  "Return a new document rooted at ROOT in MODE (`latex' or `org')."
  (let* ((root (expand-file-name root))
         (doc (make-docudebug-doc
               :root root :mode mode
               :files (if (eq mode 'latex) (docudebug-parse-latex-members root) (list root))
               :nodes (make-hash-table :test 'equal)
               :notes (make-hash-table :test 'equal)
               :warnings (make-hash-table :test 'equal))))
    (docudebug-analyze-refresh-sources doc)
    doc))

(defun docudebug-analyze-refresh-sources (doc &optional texts)
  "Re-read the bibliography keys of DOC, using TEXTS for unsaved files."
  (setf (docudebug-doc-bib-keys doc)
        (docudebug-parse-bib-keys
         (delete-dups
          (cl-loop for f in (docudebug-doc-files doc)
                   append (docudebug-parse-bib-files
                           (docudebug-doc-mode doc) f
                           (or (cdr (assoc f texts)) (docudebug-analyze--read f))))))))

(defun docudebug-analyze--each (items fn done)
  "Call FN on each of ITEMS with a continuation, then call DONE.
FN receives an item and a function to call when that item is finished."
  (if (null items)
      (funcall done)
    (let ((left (length items)))
      (dolist (item items)
        (funcall fn item (lambda ()
                           (cl-decf left)
                           (when (= left 0) (funcall done))))))))

(defun docudebug-analyze--rename (edges old new)
  "Return EDGES with the paragraph id OLD replaced by NEW."
  (mapcar (lambda (e)
            (let ((e (copy-sequence e)))
              (when (equal (plist-get e :from) old) (setq e (plist-put e :from new)))
              (when (equal (plist-get e :to) old) (setq e (plist-put e :to new)))
              e))
          edges))

(defun docudebug-analyze--update-structure (doc texts)
  "Re-split the files of DOC and update its nodes and order.
TEXTS gives the contents of unsaved files.  Return (IDS . EDITS), where IDS
lists new paragraphs and EDITS pairs old and new ids."
  (when (eq (docudebug-doc-mode doc) 'latex)
    (setf (docudebug-doc-files doc) (docudebug-parse-latex-members (docudebug-doc-root doc))))
  (docudebug-analyze-refresh-sources doc texts)
  (let ((nodes (docudebug-doc-nodes doc))
        (new-nodes (make-hash-table :test 'equal))
        (order nil) (changed-set nil) (pairs nil))
    (dolist (file (docudebug-doc-files doc))
      (let* ((text (or (cdr (assoc file texts)) (docudebug-analyze--read file)))
             (paras (docudebug-parse-paragraphs (docudebug-doc-mode doc) text file))
             (ids (delete-dups (mapcar (lambda (p) (plist-get p :id)) paras)))
             (diff (docudebug-graph-diff (cdr (assoc file (docudebug-doc-order doc))) ids)))
        (setq pairs (append pairs (plist-get diff :changed)))
        (push (cons file ids) order)
        (dolist (p paras)
          (let* ((id (plist-get p :id))
                 (old (gethash id nodes)))
            (unless (gethash id new-nodes)
              (puthash id
                       (if old
                           (progn
                             (unless (plist-get old :done) (push id changed-set))
                             (plist-put (copy-sequence old) :file file))
                         (push id changed-set)
                         (list :id id :file file :text (plist-get p :text)
                               :heading (plist-get p :heading) :cites (plist-get p :cites)
                               :defines nil :uses nil :embedding nil :done nil))
                       new-nodes))))))
    (dolist (pair pairs)
      (setf (docudebug-doc-edges doc)
            (docudebug-analyze--rename (docudebug-doc-edges doc) (car pair) (cdr pair))))
    (maphash (lambda (id _) (unless (gethash id new-nodes)
                              (remhash id (docudebug-doc-warnings doc))
                              (remhash id (docudebug-doc-notes doc))))
             nodes)
    (setf (docudebug-doc-nodes doc) new-nodes
          (docudebug-doc-order doc) (nreverse order)
          (docudebug-doc-edges doc)
          (seq-filter (lambda (e)
                        (and (gethash (plist-get e :to) new-nodes)
                             (or (gethash (plist-get e :from) new-nodes)
                                 (eq (plist-get e :type) 'Depends_Context))))
                      (docudebug-doc-edges doc)))
    (dolist (id changed-set) (remhash id (docudebug-doc-notes doc)))
    (cons (nreverse changed-set) pairs)))

(defun docudebug-analyze--premises (doc id)
  "Return the nodes that ID depends on in DOC."
  (delq nil
        (mapcar (lambda (e)
                  (when (and (equal (plist-get e :to) id)
                             (memq (plist-get e :type) '(Supports Depends_Context)))
                    (docudebug-graph-node doc (plist-get e :from))))
                (docudebug-doc-edges doc))))

(defun docudebug-analyze (doc texts callback &optional progress)
  "Analyse DOC and call CALLBACK with it when done.
TEXTS is an alist (FILE . TEXT) of unsaved contents; other files are read
from disk.  PROGRESS, when non-nil, is called with the number of finished
and total steps of the current stage.  CALLBACK is not called when a newer
analysis of DOC has started meanwhile."
  (let* ((gen (cl-incf (docudebug-doc-generation doc)))
         (initial (not (seq-find (lambda (n) (plist-get n :done))
                                 (hash-table-values (docudebug-doc-nodes doc)))))
         (previous (docudebug-doc-nodes doc))
         (diff (docudebug-analyze--update-structure doc texts))
         (changed (car diff))
         (edits (cdr diff))
         (updated (copy-sequence changed))
         (live (lambda () (= gen (docudebug-doc-generation doc))))
         (count 0) (total 0))
    (cl-labels
        ((stage (n) (setq count 0 total n) (tick 0))
         (tick (k) (cl-incf count k) (when (and progress (funcall live)) (funcall progress count total)))
         (node (id) (docudebug-graph-node doc id))
         (set-prop (id prop value)
           (let ((n (node id)))
             (when n (puthash id (plist-put n prop value) (docudebug-doc-nodes doc)))))
         (step-edits ()
           (stage (length edits))
           (docudebug-analyze--each
            edits
            (lambda (pair k)
              (let* ((id (cdr pair))
                     (old (gethash (car pair) previous))
                     (new (node id)))
                (if (and (member id changed) (plist-get old :done)
                         (plist-get old :embedding)
                         (equal (plist-get old :heading) (plist-get new :heading))
                         (equal (plist-get old :cites) (plist-get new :cites)))
                    (docudebug-llm-minor-edit-p
                     (plist-get old :text) (plist-get new :text)
                     (lambda (minor)
                       (when (funcall live)
                         (when minor
                           (dolist (prop '(:defines :uses :embedding :done))
                             (set-prop id prop (plist-get old prop)))
                           (setq changed (delete id changed)))
                         (tick 1)
                         (funcall k))))
                  (tick 1)
                  (funcall k))))
            #'step-terms))
         (step-terms ()
           (stage (* 2 (length changed)))
           (docudebug-analyze--each
            changed
            (lambda (id k)
              (docudebug-llm-terms
               (plist-get (node id) :text)
               (lambda (r)
                 (when (funcall live)
                   (set-prop id :defines (plist-get r :defines))
                   (set-prop id :uses (plist-get r :uses))
                   (tick 1)
                   (funcall k)))))
            #'step-embed))
         (step-embed ()
           (docudebug-analyze--each
            changed
            (lambda (id k)
              (docudebug-api-embed
               (plist-get (node id) :text)
               (lambda (v)
                 (when (funcall live)
                   (set-prop id :embedding v)
                   (set-prop id :done t)
                   (tick 1)
                   (funcall k)))))
            #'step-classify))
         (step-classify ()
           (let* ((cands (mapcar (lambda (id) (cons id (docudebug-graph-candidates doc id))) changed))
                  (pairs (delete-dups
                          (cl-loop for (id . others) in cands
                                   append (mapcar (lambda (o)
                                                    (if (string< id o) (cons id o) (cons o id)))
                                                  others))))
                  (found nil))
             (stage (length pairs))
             (docudebug-analyze--each
              pairs
              (lambda (pair k)
                (docudebug-llm-classify
                 (node (car pair)) (node (cdr pair))
                 (lambda (edge)
                   (when (funcall live)
                     (when (consp edge) (push edge found))
                     (tick 1)
                     (funcall k)))))
              (lambda ()
                (dolist (c cands)
                  (docudebug-graph-replace-edges
                   doc (car c)
                   (seq-filter (lambda (e) (or (equal (plist-get e :from) (car c))
                                               (equal (plist-get e :to) (car c))))
                               found)
                   (cdr c)))
                (step-warnings)))))
         (step-warnings ()
           (let* ((neighbors (seq-difference
                              (delete-dups (cl-loop for id in changed
                                                    append (docudebug-graph-neighbors doc id)))
                              changed))
                  (affected (seq-filter #'node (append updated neighbors))))
             (unless initial
               (dolist (id neighbors)
                 (when (node id)
                   (puthash id
                            (delete-dups
                             (append (seq-filter (lambda (c) (member id (docudebug-graph-neighbors doc c)))
                                                 changed)
                                     (gethash id (docudebug-doc-notes doc))))
                            (docudebug-doc-notes doc)))))
             (stage (length affected))
             (docudebug-analyze--each
              affected
              (lambda (id k)
                (docudebug-llm-warnings
                 (node id) (docudebug-analyze--premises doc id) (plist-get (node id) :cites)
                 (lambda (ws)
                   (when (funcall live)
                     (cond ((eq ws 'failed))
                           (ws (puthash id ws (docudebug-doc-warnings doc)))
                           (t (remhash id (docudebug-doc-warnings doc))))
                     (tick 1)
                     (funcall k)))))
              (lambda ()
                (when (funcall live)
                  (funcall callback doc)))))))
      (step-edits))))

(provide 'docudebug-analyze)
;;; docudebug-analyze.el ends here
