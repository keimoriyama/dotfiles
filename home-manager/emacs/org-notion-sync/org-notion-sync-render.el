;;; org-notion-sync-render.el --- Render Org for Notion -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'org)
(require 'org-element)
(require 'subr-x)
(require 'url-util)

(defvar org-notion-sync-render--issues)
(defvar org-notion-sync-render--unresolved)
(defvar org-notion-sync-render--resolve)

(defun org-notion-sync-render--issue (node)
  (let ((position (or (org-element-property :begin node)
                      (org-element-property :begin (org-element-property :parent node)))))
    (push (format "Line %d: unsupported %s"
                  (line-number-at-pos (or position (point-min)))
                  (org-element-type node))
          org-notion-sync-render--issues))
  "")

(defun org-notion-sync-render--escape (text)
  (replace-regexp-in-string
   (rx (any "\\`*_~[]<>$!&|"))
   (lambda (character) (concat "\\" character)) text t t))

(defun org-notion-sync-render--code (text &optional block)
  (let ((length (if block 2 0))
        (start 0))
    (while (string-match "`+" text start)
      (setq start (match-end 0)
            length (max length (- start (match-beginning 0)))))
    (make-string (1+ length) ?`)))

(defun org-notion-sync-render--children (node &optional separator)
  (string-join (delq nil (mapcar #'org-notion-sync-render--node
                                 (org-element-contents node)))
               (or separator "")))

(defun org-notion-sync-render--link (node)
  (let* ((type (org-element-property :type node))
         (path (org-element-property :path node))
         (raw (org-element-property :raw-link node))
         (label (org-notion-sync-render--children node))
         (url (cond
               ((and (member type '("http" "https"))
                     (string-match-p (rx string-start "http" (? "s") "://"
                                         (not (any space "/"))) raw))
                raw)
               ((member type '("id" "file"))
                (funcall org-notion-sync-render--resolve type path)))))
    (when (and (equal type "file")
               (not (string-suffix-p ".org" path t)))
      (org-notion-sync-render--issue node))
    (if url
        (format "[%s](%s)"
                (if (string-empty-p label)
                    (org-notion-sync-render--escape
                     (if (member type '("http" "https")) raw "Org note"))
                  label)
                (replace-regexp-in-string
                 (rx (any space "()<>\\")) #'url-hexify-string url t t))
      (cl-incf org-notion-sync-render--unresolved)
      (if (string-empty-p label) "Unresolved Org link" label))))

(defun org-notion-sync-render--headline (node)
  (unless (or (org-element-property :commentedp node)
              (member "noexport" (org-element-property :tags node)))
    (let* ((level (org-element-property :level node))
           (todo (org-element-property :todo-keyword node))
           (priority (org-element-property :priority node))
           (tags (org-element-property :tags node))
           (title (mapconcat #'org-notion-sync-render--node
                             (org-element-property :title node) ""))
           (content (org-notion-sync-render--children node "\n\n")))
      (concat (make-string (min level 4) ?#) " "
              (when (> level 4) (format "(level %d) " level))
              (when todo (concat (org-notion-sync-render--escape todo) " "))
              (when priority (format "\\[#%c\\] " priority))
              title
              (when tags (concat " :" (mapconcat #'org-notion-sync-render--escape
                                                 tags ":") ":"))
              (unless (string-empty-p content) (concat "\n\n" content))))))

(defun org-notion-sync-render--list (node)
  (when (eq (org-element-property :type node) 'descriptive)
    (org-notion-sync-render--issue node))
  (let ((number 0)
        (ordered (eq (org-element-property :type node) 'ordered)))
    (mapconcat
     (lambda (item)
       (let* ((children (org-element-contents item))
              (paragraph (and (eq (org-element-type (car children)) 'paragraph)
                              (pop children)))
              (checkbox (org-element-property :checkbox item))
              (prefix (concat (if (and ordered (not checkbox))
                                  (format "%d. " (cl-incf number)) "- ")
                              (pcase checkbox
                                ('on "[x] ") ('off "[ ] ") ('trans "[ ] [-] "))))
              (indent (make-string (if (and ordered (not checkbox))
                                       (length prefix) 2) ?\s))
              (body (and paragraph (org-notion-sync-render--node paragraph)))
              (rest (delq nil (mapcar #'org-notion-sync-render--node children))))
         (when (or (org-element-property :counter item)
                   (and ordered checkbox))
           (org-notion-sync-render--issue item))
         (concat prefix
                 (and body (replace-regexp-in-string "\n" (concat "\n" indent) body))
                 (when rest
                   (concat (if (eq (org-element-type (car children)) 'plain-list) "\n" "\n\n")
                           (replace-regexp-in-string
                            "^" indent (string-join rest "\n\n")))))))
     (org-element-contents node) "\n")))

(defun org-notion-sync-render--node (node)
  (if (stringp node)
      (org-notion-sync-render--escape (substring-no-properties node))
    (let ((type (org-element-type node)))
      (pcase type
        ((or 'org-data 'section)
         (let ((body (org-notion-sync-render--children node "\n\n")))
           (unless (string-empty-p body) body)))
        ('headline (org-notion-sync-render--headline node))
        ('paragraph
         (let ((text (string-trim (org-notion-sync-render--children node))))
           (unless (string-empty-p text)
             (replace-regexp-in-string
              (rx line-start (* space) (or (group (any "#>+-=")) (seq (+ digit) (group (any ".)")))) (or space line-end))
              (lambda (match)
                (replace-regexp-in-string (rx (any "#>+-=.)"))
                                          (lambda (char) (concat "\\" char))
                                          match t t))
              text t t))))
        ((or 'bold 'italic 'strike-through 'underline 'code 'verbatim 'link 'timestamp 'entity 'line-break)
         (concat
          (pcase type
            ('link (org-notion-sync-render--link node))
            ('entity (org-notion-sync-render--escape (org-element-property :utf-8 node)))
            ('line-break "\\\n")
            ('timestamp
             (org-notion-sync-render--escape (org-element-property :raw-value node)))
            ((or 'code 'verbatim)
             (let* ((text (org-element-property :value node))
                    (fence (org-notion-sync-render--code text))
                    (pad (if (or (string-prefix-p " " text)
                                 (string-suffix-p " " text)
                                 (string-prefix-p "`" text)
                                 (string-suffix-p "`" text))
                             " " "")))
               (concat fence pad text pad fence)))
            (_ (let ((tag (pcase type ('bold "b") ('italic "i")
                                 ('strike-through "s") ('underline "u"))))
                 (format "<%s>%s</%s>" tag
                         (org-notion-sync-render--children node) tag))))
          (make-string (or (org-element-property :post-blank node) 0) ?\s)))
        ('planning
         (string-join
          (delq nil (mapcar
                     (lambda (key)
                       (when-let* ((time (org-element-property key node)))
                         (concat (upcase (substring (symbol-name key) 1)) ": "
                                 (org-notion-sync-render--escape
                                  (org-element-property :raw-value time)))))
                     '(:scheduled :deadline :closed)))
          "  "))
        ('plain-list (org-notion-sync-render--list node))
        ((or 'src-block 'example-block)
         (let* ((text (org-element-property :value node))
                (language (org-element-property :language node))
                (fence (org-notion-sync-render--code text t)))
           (concat fence
                   (when (and language
                              (string-match-p (rx string-start (+ (any alnum "_+-")) string-end)
                                              language))
                     language)
                   "\n" text (unless (string-suffix-p "\n" text) "\n") fence)))
        ('horizontal-rule "---")
        ((or 'property-drawer 'comment 'comment-block) nil)
        ('drawer
         (unless (string-equal-ignore-case (org-element-property :drawer-name node)
                                           "LOGBOOK")
           (org-notion-sync-render--issue node)
           nil))
        ('keyword
         (unless (member (org-element-property :key node)
                         '("TITLE" "FILETAGS" "TODO" "SEQ_TODO" "TYP_TODO"
                           "STARTUP" "OPTIONS" "AUTHOR" "DATE" "LANGUAGE"
                           "CATEGORY" "ROAM_ALIASES" "ROAM_REFS" "PROPERTY"
                           "TAGS" "PRIORITIES" "SETUPFILE" "BIND" "EXPORT_FILE_NAME"))
           (org-notion-sync-render--issue node))
         nil)
        (_ (org-notion-sync-render--issue node) nil)))))

(defun org-notion-sync-render (tree resolve)
  "Render Org TREE without evaluation.  RESOLVE handles local note links."
  (let ((org-notion-sync-render--issues nil)
        (org-notion-sync-render--unresolved 0)
        (org-notion-sync-render--resolve resolve))
    (list :body (or (org-notion-sync-render--node tree) "")
          :issues (delete-dups (nreverse org-notion-sync-render--issues))
          :unresolved org-notion-sync-render--unresolved)))

(provide 'org-notion-sync-render)
;;; org-notion-sync-render.el ends here
