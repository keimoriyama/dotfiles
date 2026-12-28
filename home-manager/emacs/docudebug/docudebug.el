;;; docudebug.el --- Logic linter for long documents -*- lexical-binding: t; -*-

;;; Commentary:

;; An Emacs take on DocuDebug (Matsuyama & Higuchi, UIST '26).  The
;; document is modelled as a graph of paragraphs; saving a file re-analyses
;; only the paragraphs that changed and their neighbours, and the results
;; are shown with flymake:
;;
;; - errors, found without an LLM: citation keys missing from the
;;   bibliography or disabled, and terms whose defining paragraph is gone;
;; - warnings from the LLM: weak or unsupported claims and contradictions;
;; - notes on paragraphs that an edit elsewhere may affect.
;;
;; Embeddings come from the Sarashina API and every other LLM step from the
;; LLM-jp Playground.  LaTeX documents split with \input are analysed as a
;; whole from their root file.

;;; Code:

(require 'cl-lib)
(require 'flymake)
(require 'seq)
(require 'subr-x)
(require 'docudebug-parse)
(require 'docudebug-api)
(require 'docudebug-graph)
(require 'docudebug-llm)
(require 'docudebug-analyze)

(defvar docudebug--docs (make-hash-table :test 'equal)
  "Documents by root file.")

(defvar docudebug--status (make-hash-table :test 'equal)
  "Analysis status by root file: (STATE DONE TOTAL MESSAGE).")

(defvar-local docudebug--doc nil
  "The document of the current buffer.")

(defvar-local docudebug-document-mode nil
  "Force the document mode (`latex' or `org') instead of using the major mode.")

(defun docudebug--buffer-mode ()
  "Return the document mode of the current buffer, or nil."
  (or docudebug-document-mode
      (cond ((derived-mode-p 'yatex-mode 'latex-mode 'tex-mode) 'latex)
            ((derived-mode-p 'org-mode) 'org))))

(defun docudebug--root (mode)
  "Return the root file of the current buffer's document in MODE."
  (if (eq mode 'latex)
      (docudebug-parse-latex-root buffer-file-name)
    (expand-file-name buffer-file-name)))

(defun docudebug--buffers (doc)
  "Return the live buffers showing DOC."
  (seq-filter (lambda (b) (eq (buffer-local-value 'docudebug--doc b) doc)) (buffer-list)))

(defun docudebug--set-status (doc state &optional done total message)
  "Record STATE (with DONE, TOTAL and MESSAGE) for DOC and redraw mode lines."
  (puthash (docudebug-doc-root doc) (list state done total message) docudebug--status)
  (dolist (b (docudebug--buffers doc))
    (with-current-buffer b (force-mode-line-update))))

(defun docudebug--mode-line ()
  "Return the mode line text of `docudebug-mode'."
  (pcase (and docudebug--doc (gethash (docudebug-doc-root docudebug--doc) docudebug--status))
    (`(running ,done ,total ,_) (format " DD:解析中 %s/%s" (or done 0) (or total 0)))
    (`(error ,_ ,_ ,msg) (propertize " DD:エラー" 'help-echo msg))
    (_ " DD:待機")))

(defun docudebug--texts (doc)
  "Return (FILE . TEXT) for the buffers visiting files of DOC."
  (cl-loop for b in (buffer-list)
           for f = (buffer-file-name b)
           when (and f (member (expand-file-name f) (docudebug-doc-files doc)))
           collect (cons (expand-file-name f)
                         (with-current-buffer b
                           (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))))

(defun docudebug--run (doc)
  "Start analysing DOC."
  (setq docudebug-api-last-error nil)
  (docudebug--set-status doc 'running 0 0)
  (docudebug-analyze
   doc (docudebug--texts doc)
   (lambda (d)
     (if docudebug-api-last-error
         (progn
           (docudebug--set-status d 'error nil nil docudebug-api-last-error)
           (message "docudebug: %s" docudebug-api-last-error))
       (docudebug--set-status d 'idle))
     (docudebug--refresh d))
   (lambda (done total) (docudebug--set-status doc 'running done total))))

(defun docudebug--refresh (doc)
  "Ask flymake to redisplay the diagnostics of every buffer of DOC."
  (dolist (b (docudebug--buffers doc))
    (with-current-buffer b
      (when (bound-and-true-p flymake-mode) (flymake-start)))))

(defun docudebug--after-save ()
  "Re-analyse the document after saving."
  (when docudebug--doc (docudebug--run docudebug--doc)))

(defun docudebug--paragraphs ()
  "Return the paragraphs of the current buffer."
  (save-restriction
    (widen)
    (docudebug-parse-paragraphs (docudebug-doc-mode docudebug--doc)
                                (buffer-substring-no-properties (point-min) (point-max))
                                (expand-file-name buffer-file-name))))

(defun docudebug--paragraph-at-point ()
  "Return the paragraph at point, or signal a user error."
  (or (seq-find (lambda (p) (<= (plist-get p :start) (point) (plist-get p :end)))
                (docudebug--paragraphs))
      (user-error "ここは解析対象の段落ではありません")))

(defun docudebug--preview (text)
  "Return the first characters of TEXT for messages."
  (truncate-string-to-width (replace-regexp-in-string "\n" " " text) 20 nil nil "…"))

(defun docudebug-flymake (report-fn &rest _)
  "Flymake backend reporting the stored docudebug results with REPORT-FN."
  (let ((doc docudebug--doc) diags)
    (when doc
      (let ((errors (docudebug-graph-errors doc)))
        (dolist (p (docudebug--paragraphs))
          (let ((id (plist-get p :id)) (beg (plist-get p :start)) (end (plist-get p :end)))
            (when (docudebug-graph-node doc id)
              (dolist (e errors)
                (when (equal (car e) id)
                  (push (flymake-make-diagnostic
                         (current-buffer) beg end :error
                         (format "[%s] %s" (replace-regexp-in-string "_" " " (symbol-name (nth 1 e))) (nth 2 e)))
                        diags)))
              (dolist (w (gethash id (docudebug-doc-warnings doc)))
                (push (flymake-make-diagnostic
                       (current-buffer) beg end :warning
                       (format "[%s] %s" (plist-get w :type) (plist-get w :message)))
                      diags))
              (dolist (src (gethash id (docudebug-doc-notes doc)))
                (let ((n (docudebug-graph-node doc src)))
                  (when n
                    (push (flymake-make-diagnostic
                           (current-buffer) beg end :note
                           (format "[影響] 段落『%s』の変更の影響を受ける可能性があります"
                                   (docudebug--preview (plist-get n :text))))
                          diags)))))))))
    (funcall report-fn (nreverse diags))))

(put 'docudebug-flymake 'flymake-always-safe t)

;;;###autoload
(define-minor-mode docudebug-mode
  "Check the logic of the document on every save."
  :lighter (:eval (docudebug--mode-line))
  (if docudebug-mode
      (let ((mode (docudebug--buffer-mode)))
        (cond
         ((not buffer-file-name)
          (setq docudebug-mode nil)
          (user-error "ファイルを開いているバッファで有効にしてください"))
         ((not mode)
          (setq docudebug-mode nil)
          (user-error "LaTeX か org のバッファで有効にしてください")))
        (let* ((root (docudebug--root mode))
               (existing (gethash root docudebug--docs))
               (doc (or existing (docudebug-analyze-make-doc root mode))))
          (puthash root doc docudebug--docs)
          (setq docudebug--doc doc)
          (add-hook 'after-save-hook #'docudebug--after-save nil t)
          (add-hook 'flymake-diagnostic-functions #'docudebug-flymake nil t)
          (flymake-mode 1)
          (if existing
              (docudebug--refresh doc)
            (docudebug--run doc))))
    (remove-hook 'after-save-hook #'docudebug--after-save t)
    (remove-hook 'flymake-diagnostic-functions #'docudebug-flymake t)
    (setq docudebug--doc nil)))

(defun docudebug--require-doc ()
  "Return the document of the current buffer or signal a user error."
  (or docudebug--doc (user-error "docudebug-mode が有効ではありません")))

;;;###autoload
(defun docudebug-reanalyze ()
  "Analyse the whole document again, reusing cached API results."
  (interactive)
  (let* ((old (docudebug--require-doc))
         (doc (docudebug-analyze-make-doc (docudebug-doc-root old) (docudebug-doc-mode old))))
    (setf (docudebug-doc-disabled doc) (docudebug-doc-disabled old))
    (cl-incf (docudebug-doc-generation old))
    (puthash (docudebug-doc-root doc) doc docudebug--docs)
    (dolist (b (docudebug--buffers old))
      (with-current-buffer b (setq docudebug--doc doc)))
    (docudebug--run doc)))

(defun docudebug-dismiss ()
  "Remove the impact notes from the paragraph at point."
  (interactive)
  (let ((doc (docudebug--require-doc)))
    (remhash (plist-get (docudebug--paragraph-at-point) :id) (docudebug-doc-notes doc))
    (docudebug--refresh doc)))

(defun docudebug-toggle-source (key)
  "Disable the citation KEY, or enable it again if it is disabled."
  (interactive
   (let* ((doc (docudebug--require-doc))
          (keys (delete-dups
                 (cl-loop for n in (hash-table-values (docudebug-doc-nodes doc))
                          append (copy-sequence (plist-get n :cites))))))
     (list (completing-read "出典 (無効/有効を切り替える): " keys nil t))))
  (let ((doc (docudebug--require-doc)))
    (setf (docudebug-doc-disabled doc)
          (if (member key (docudebug-doc-disabled doc))
              (delete key (docudebug-doc-disabled doc))
            (cons key (docudebug-doc-disabled doc))))
    (message "出典 %s を%sにしました" key
             (if (member key (docudebug-doc-disabled doc)) "無効" "有効"))
    (docudebug--refresh doc)))

;;;; Relations

(defvar-keymap docudebug-relations-mode-map
  "RET" #'docudebug-relations-visit
  "n" #'next-line
  "p" #'previous-line)

(define-derived-mode docudebug-relations-mode special-mode "DD-Relations"
  "List of the relations of a paragraph.")

(defun docudebug--goto-paragraph (file id)
  "Visit FILE and move to the paragraph ID."
  (pop-to-buffer (find-file-noselect file))
  (let ((p (and docudebug--doc
                (seq-find (lambda (p) (equal (plist-get p :id) id)) (docudebug--paragraphs)))))
    (if p (goto-char (plist-get p :start)) (message "段落が見つかりません"))))

(defun docudebug-relations-visit ()
  "Visit the paragraph on the current line."
  (interactive)
  (let ((target (get-text-property (line-beginning-position) 'docudebug-target)))
    (if target
        (docudebug--goto-paragraph (car target) (cdr target))
      (user-error "この行には段落がありません"))))

(defconst docudebug--edge-labels
  '((Supports . "根拠") (Depends_Context . "用語の定義") (Contradicts . "矛盾"))
  "Japanese labels of the edge types.")

(defun docudebug-show-relations ()
  "Show the premises and dependents of the paragraph at point."
  (interactive)
  (let* ((doc (docudebug--require-doc))
         (id (plist-get (docudebug--paragraph-at-point) :id))
         (edges (docudebug-doc-edges doc))
         (buf (get-buffer-create "*docudebug-relations*")))
    (cl-flet ((line (other e)
                (let ((n (docudebug-graph-node doc other)))
                  (insert (propertize
                           (format "  [%s%s] %s\n      %s\n"
                                   (alist-get (plist-get e :type) docudebug--edge-labels)
                                   (if (plist-get e :term) (format ": %s" (plist-get e :term)) "")
                                   (if n (docudebug--preview (plist-get n :text)) "(削除された段落)")
                                   (or (plist-get e :explanation) ""))
                           'docudebug-target (and n (cons (plist-get n :file) other)))))))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (docudebug-relations-mode)
          (insert "前提 (この段落が頼っている段落)\n")
          (dolist (e edges)
            (when (equal (plist-get e :to) id) (line (plist-get e :from) e)))
          (insert "\nこの段落に頼っている段落\n")
          (dolist (e edges)
            (when (equal (plist-get e :from) id) (line (plist-get e :to) e)))
          (goto-char (point-min)))))
    (display-buffer buf)))

;;;; Weaken claim

(defvar-local docudebug--proposal nil
  "(SOURCE-BUFFER ID NEW-TEXT) of a proposal buffer.")

(defvar-keymap docudebug-proposal-mode-map
  "C-c C-c" #'docudebug-proposal-accept
  "C-c C-k" #'docudebug-proposal-discard)

(define-derived-mode docudebug-proposal-mode special-mode "DD-Proposal"
  "A proposed rewrite of a paragraph.")

(defun docudebug-weaken-claim ()
  "Propose a version of the paragraph at point with weaker claims."
  (interactive)
  (let* ((doc (docudebug--require-doc))
         (p (docudebug--paragraph-at-point))
         (id (plist-get p :id))
         (node (or (docudebug-graph-node doc id)
                   (user-error "この段落はまだ解析されていません。保存して解析を待ってください")))
         (source (current-buffer))
         (tick (buffer-chars-modified-tick)))
    (message "docudebug: 書き換え案を作っています…")
    (docudebug-llm-weaken
     node (docudebug-analyze--premises doc id) (plist-get node :cites)
     (lambda (text)
       (if (not text)
           (message "docudebug: 書き換え案を作れませんでした%s"
                    (if docudebug-api-last-error (concat ": " docudebug-api-last-error) ""))
         (let ((buf (get-buffer-create "*docudebug-proposal*")))
           (with-current-buffer buf
             (let ((inhibit-read-only t))
               (erase-buffer)
               (docudebug-proposal-mode)
               (insert "元の段落:\n" (plist-get node :text)
                       "\n\n書き換え案 (C-c C-c で取り込む、C-c C-k で捨てる):\n" text "\n")
               (setq docudebug--proposal (list source id text tick))
               (goto-char (point-min))))
           (display-buffer buf)))))))

(defun docudebug-proposal-accept ()
  "Replace the original paragraph with the proposal."
  (interactive)
  (pcase-let ((`(,source ,id ,text ,tick) docudebug--proposal))
    (unless (buffer-live-p source) (user-error "元のバッファがありません"))
    (with-current-buffer source
      (unless (= tick (buffer-chars-modified-tick))
        (user-error "元の文書が変わりました。書き換え案を作り直してください"))
      (let ((p (seq-find (lambda (p) (equal (plist-get p :id) id)) (docudebug--paragraphs))))
        (unless p (user-error "元の段落が変わっているので取り込めません"))
        (save-excursion
          (save-restriction
            (widen)
            (goto-char (plist-get p :start))
            (delete-region (plist-get p :start) (plist-get p :end))
            (insert text)))))
    (quit-window t)
    (message "書き換え案を取り込みました。保存すると解析し直します")))

(defun docudebug-proposal-discard ()
  "Discard the proposal."
  (interactive)
  (quit-window t))

(provide 'docudebug)
;;; docudebug.el ends here
