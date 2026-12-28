;;; docudebug-parse.el --- Paragraphs, citations and files for docudebug -*- lexical-binding: t; -*-

;;; Commentary:

;; Deterministic parsing for docudebug: splitting LaTeX and org text into
;; paragraphs, extracting citation keys, resolving the files of a LaTeX
;; document and reading the keys of its bibliography.  Nothing here calls an
;; LLM.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst docudebug-parse--latex-skip-envs
  '("figure" "table" "equation" "align" "gather" "multline" "tikzpicture"
    "lstlisting" "verbatim" "minted" "algorithm" "algorithmic" "thebibliography")
  "LaTeX environments whose contents are not paragraphs.")

(defconst docudebug-parse--latex-heading-re
  "^[ \t]*\\\\\\(?:part\\|chapter\\|section\\|subsection\\|subsubsection\\|paragraph\\)\\*?\\(?:\\[[^]]*\\]\\)?{\\(.*\\)}[ \t]*$"
  "Regexp for a LaTeX heading line; group 1 is the title.")

(defconst docudebug-parse--latex-command-line-re
  (concat "^[ \t]*\\\\\\(?:input\\|include\\|bibliography\\|bibliographystyle\\|addbibresource"
          "\\|maketitle\\|newpage\\|clearpage\\|tableofcontents\\|appendix"
          "\\|printbibliography\\|label\\)\\b.*$\\|^[ \t]*\\\\\\(?:begin\\|end\\){document}")
  "Regexp for LaTeX lines that only hold a structural command.")

(defun docudebug-parse--lines (text)
  "Return the lines of TEXT as a list of (START END STRING).
START and END are 1-based positions in TEXT, END excluding the newline."
  (let ((pos 0) (len (length text)) lines)
    (while (<= pos len)
      (let* ((nl (string-search "\n" text pos))
             (end (or nl len)))
        (push (list (1+ pos) (1+ end) (substring text pos end)) lines)
        (setq pos (if nl (1+ nl) (1+ len)))))
    (nreverse lines)))

(defun docudebug-parse--classify (mode lines)
  "Classify LINES for MODE.
Return a list of (KIND START END STRING HEADING) where KIND is `text',
`sep' or (heading . TITLE)."
  (let ((skip-env nil) (org-block nil) (org-drawer nil)
        (before-document
         (and (eq mode 'latex)
              (cl-some (lambda (l) (string-match-p "\\\\begin{document}" (nth 2 l))) lines)))
        out)
    (dolist (l lines)
      (let ((s (nth 2 l)) kind)
        (setq
         kind
         (pcase mode
           ('latex
            (cond
             (before-document
              (when (string-match-p "\\\\begin{document}" s) (setq before-document nil))
              'sep)
             (skip-env
              (when (string-match-p (format "\\\\end{%s}" (regexp-quote skip-env)) s)
                (setq skip-env nil))
              'sep)
             ((string-match "\\\\begin{\\([a-zA-Z]+\\)\\*?}" s)
              (let ((env (match-string 1 s)))
                (if (member env docudebug-parse--latex-skip-envs)
                    (progn
                      (unless (string-match-p (format "\\\\end{%s\\*?}" (regexp-quote env)) s)
                        (setq skip-env env))
                      'sep)
                  (if (string-match-p docudebug-parse--latex-command-line-re s) 'sep 'text))))
             ((string-match docudebug-parse--latex-heading-re s)
              (cons 'heading (match-string 1 s)))
             ((string-match-p "\\`[ \t]*\\'" s) 'sep)
             ((string-match-p "\\`[ \t]*%" s) 'sep)
             ((string-match-p docudebug-parse--latex-command-line-re s) 'sep)
             (t 'text)))
           ('org
            (cond
             (org-block
              (when (string-match-p "\\`[ \t]*#\\+end_" (downcase s)) (setq org-block nil))
              'sep)
             (org-drawer
              (when (string-match-p "\\`[ \t]*:END:[ \t]*\\'" s) (setq org-drawer nil))
              'sep)
             ((string-match "\\`\\*+[ \t]+\\(.*?\\)[ \t]*\\'" s)
              (cons 'heading (match-string 1 s)))
             ((string-match-p "\\`[ \t]*#\\+begin_" (downcase s))
              (setq org-block t) 'sep)
             ((string-match-p "\\`[ \t]*:[A-Za-z_-]+:[ \t]*\\'" s)
              (setq org-drawer t) 'sep)
             ((string-match-p "\\`[ \t]*\\'" s) 'sep)
             ((string-match-p "\\`[ \t]*#\\(?:\\+\\|[ \t]\\|\\'\\)" s) 'sep)
             ((string-match-p "\\`[ \t]*|" s) 'sep)
             (t 'text)))))
        (push (cons kind l) out)))
    (nreverse out)))

(defun docudebug-parse--trimmed-range (text start end)
  "Return (START . END) of the non-blank part of TEXT between START and END."
  (let ((s start) (e end))
    (while (and (< s e) (memq (aref text (1- s)) '(?\s ?\t ?\n))) (cl-incf s))
    (while (and (> e s) (memq (aref text (- e 2)) '(?\s ?\t ?\n))) (cl-decf e))
    (cons s e)))

(defun docudebug-parse-paragraphs (mode text &optional file)
  "Split TEXT of MODE (`latex' or `org') into paragraph plists.
FILE namespaces paragraph ids across document members.
Each plist has :id, :text, :start, :end, :heading and :cites.  :start and
:end are 1-based positions in TEXT, :end exclusive."
  (let ((counts (make-hash-table :test #'equal))
        (heading nil) (cur-start nil) (cur-end nil) (cur-heading nil) out)
    (cl-flet ((flush ()
                (when cur-start
                  (let* ((r (docudebug-parse--trimmed-range text cur-start cur-end))
                         (body (substring text (1- (car r)) (1- (cdr r)))))
                    (unless (string-empty-p body)
                      (let* ((key (secure-hash 'sha256 (if file (concat file "\0" body) body)))
                             (index (gethash key counts 0)))
                        (puthash key (1+ index) counts)
                        (push (list :id (if (zerop index) key (format "%s:%d" key index))
                                    :text body :start (car r) :end (cdr r)
                                    :heading cur-heading
                                    :cites (docudebug-parse-citations mode body))
                              out))))
                  (setq cur-start nil cur-end nil))))
      (dolist (entry (docudebug-parse--classify mode (docudebug-parse--lines text)))
        (pcase-let ((`(,kind ,start ,end ,_s) entry))
          (cond
           ((eq kind 'text)
            (unless cur-start (setq cur-start start cur-heading heading))
            (setq cur-end end))
           ((consp kind)
            (flush)
            (setq heading (cdr kind)))
           (t (flush)))))
      (flush))
    (nreverse out)))

(defun docudebug-parse-citations (mode text)
  "Return the citation keys in TEXT of MODE, in order and without duplicates."
  (let (keys)
    (pcase mode
      ('latex
       (let ((pos 0))
         (while (string-match "\\\\cite[a-zA-Z]*\\*?\\(?:\\[[^]]*\\]\\)*{\\([^}]*\\)}" text pos)
           (setq pos (match-end 0))
           (dolist (k (split-string (match-string 1 text) "," t "[ \t\n]+"))
             (push k keys)))))
      ('org
       (let ((pos 0))
         (while (string-match "\\[cite\\(?:/[^]:]*\\)?:\\([^]]*\\)\\]" text pos)
           (setq pos (match-end 0))
           (let ((body (match-string 1 text)) (p 0))
             (while (string-match "@\\([^];[:space:]]+\\)" body p)
               (setq p (match-end 0))
               (push (match-string 1 body) keys)))))))
    (delete-dups (nreverse keys))))

(defun docudebug-parse--read (file)
  "Return the contents of FILE, or nil if it cannot be read."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (buffer-string))))

(defun docudebug-parse--strip-comments (text)
  "Remove LaTeX comments from TEXT."
  (replace-regexp-in-string "\\(?:^\\|[^\\]\\)\\(%.*\\)$" "" text nil nil 1))

(defun docudebug-parse-latex-members (root)
  "Return ROOT followed by the files it reads with \\input and \\include."
  (let ((dir (file-name-directory (expand-file-name root)))
        (seen nil))
    (cl-labels ((walk (file)
                  (unless (member file seen)
                    (push file seen)
                    (let ((text (docudebug-parse--read file)) (pos 0))
                      (when text
                        (setq text (docudebug-parse--strip-comments text))
                        (while (string-match "\\\\\\(?:input\\|include\\){\\([^}]+\\)}" text pos)
                          (setq pos (match-end 0))
                          (let* ((name (string-trim (match-string 1 text)))
                                 (path (expand-file-name
                                        (if (file-name-extension name) name (concat name ".tex"))
                                        dir)))
                            (when (file-exists-p path)
                              (walk path)))))))))
      (walk (expand-file-name root)))
    (nreverse seen)))

(defun docudebug-parse-latex-root (file)
  "Return the LaTeX file that has \\documentclass and reads FILE.
Search FILE's directory and up to three parents; return FILE if none."
  (let* ((file (expand-file-name file))
         (dir (file-name-directory file))
         (found nil))
    (dotimes (_ 4)
      (unless found
        (dolist (cand (directory-files dir t "\\.tex\\'"))
          (unless found
            (let ((text (docudebug-parse--read cand)))
              (when (and text
                         (string-match-p "\\\\documentclass" (docudebug-parse--strip-comments text))
                         (member file (docudebug-parse-latex-members cand)))
                (setq found cand)))))
        (setq dir (file-name-directory (directory-file-name dir)))))
    (or found file)))

(defun docudebug-parse-bib-files (mode file text)
  "Return the bibliography files named in TEXT of MODE, relative to FILE."
  (let ((dir (file-name-directory (expand-file-name file)))
        (pos 0) files)
    (pcase mode
      ('latex
       (setq text (docudebug-parse--strip-comments text))
       (while (string-match "\\\\\\(?:bibliography\\|addbibresource\\(?:\\[[^]]*\\]\\)?\\){\\([^}]*\\)}" text pos)
         (setq pos (match-end 0))
         (dolist (name (split-string (match-string 1 text) "," t "[ \t\n]+"))
           (push (expand-file-name (if (file-name-extension name) name (concat name ".bib")) dir)
                 files))))
      ('org
       (while (string-match "^[ \t]*#\\+bibliography:[ \t]*\\(.+?\\)[ \t]*$" text pos)
         (setq pos (match-end 0))
         (push (expand-file-name (match-string 1 text) dir) files))
       (when (boundp 'org-cite-global-bibliography)
         (dolist (f (symbol-value 'org-cite-global-bibliography))
           (push (expand-file-name f) files)))))
    (delete-dups (nreverse files))))

(defun docudebug-parse-bib-keys (files)
  "Return the entry keys defined in the bibliography FILES."
  (let (keys)
    (dolist (f files)
      (let ((text (docudebug-parse--read f)) (pos 0))
        (when text
          (while (string-match "@\\([a-zA-Z]+\\)[ \t]*[{(][ \t\n]*\\([^,[:space:]]+\\)[ \t\n]*," text pos)
            (setq pos (match-end 0))
            (unless (member (downcase (match-string 1 text)) '("comment" "string" "preamble"))
              (push (match-string 2 text) keys))))))
    (delete-dups (nreverse keys))))

(provide 'docudebug-parse)
;;; docudebug-parse.el ends here
