;;; agent-review-tests.el --- Tests for agent-review -*- lexical-binding: t; -*-

(require 'ert)

(load (expand-file-name "agent-review.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

(defun agent-review-tests--lines (entries)
  "Return ENTRIES as (KIND OLD NEW TEXT) tuples, dropping headers."
  (cl-loop for e in entries
           when (memq (plist-get e :kind) '(ctx add del))
           collect (list (plist-get e :kind) (plist-get e :old)
                         (plist-get e :new) (plist-get e :text))))

(ert-deftest agent-review-parse-diff-numbers-lines-on-both-sides ()
  "Context lines advance both sides, removals only the old, additions only the new."
  (let ((entries (agent-review--parse-diff
                  (concat "diff --git a/src/a.el b/src/a.el\n"
                          "--- a/src/a.el\n"
                          "+++ b/src/a.el\n"
                          "@@ -10,3 +10,3 @@ (defun a ()\n"
                          " keep\n"
                          "-old\n"
                          "+new\n"
                          " tail\n"))))
    (should (equal (plist-get (car entries) :file) "src/a.el"))
    (should (equal (agent-review-tests--lines entries)
                   '((ctx 10 10 "keep")
                     (del 11 nil "old")
                     (add nil 11 "new")
                     (ctx 12 12 "tail"))))))

(ert-deftest agent-review-parse-diff-names-a-deleted-file-by-its-old-path ()
  "A file diffed against /dev/null on the new side keeps its old name."
  (let ((entries (agent-review--parse-diff
                  (concat "--- a/gone.txt\n"
                          "+++ /dev/null\n"
                          "@@ -1 +0,0 @@\n"
                          "-bye\n"))))
    (should (equal (plist-get (car entries) :file) "gone.txt"))
    (should (equal (agent-review-tests--lines entries) '((del 1 nil "bye"))))))

(ert-deftest agent-review-parse-diff-does-not-mistake-content-for-headers ()
  "Removed and added lines that look like ---/+++ headers stay content."
  (let ((entries (agent-review--parse-diff
                  (concat "--- a/x\n"
                          "+++ b/x\n"
                          "@@ -1 +1 @@\n"
                          "--- a\n"
                          "+++ b\n"
                          "\\ No newline at end of file\n"))))
    (should (equal (agent-review-tests--lines entries)
                   '((del 1 nil "-- a") (add nil 1 "++ b"))))))

(ert-deftest agent-review-parse-diff-uses-the-forced-file-name ()
  "Diffs of temporary files are attributed to the file under review."
  (let ((entries (agent-review--parse-diff
                  "--- /tmp/a\t2026\n+++ /tmp/b\t2026\n@@ -1 +1 @@\n-x\n+y\n"
                  "plan.md")))
    (should (cl-every (lambda (e) (equal (plist-get e :file) "plan.md")) entries))))

(ert-deftest agent-review-parse-diff-of-empty-text-is-empty ()
  "No changes yield no entries."
  (should (null (agent-review--parse-diff ""))))

(ert-deftest agent-review-hunk-heading-shows-the-project-relative-file ()
  "Each hunk identifies its file without dropping the section context."
  (let* ((entries (agent-review--parse-diff
                   (concat "--- a/flake.nix\n"
                           "+++ b/flake.nix\n"
                           "@@ -1 +1 @@ class config\n"
                           "-old\n"
                           "+new\n")))
         (hunk (cl-find 'hunk entries :key (lambda (e) (plist-get e :kind)))))
    (should (equal (agent-review--hunk-heading hunk)
                   "@@ -1 +1 @@ class config : ./flake.nix"))))

(ert-deftest agent-review-fontification-cache-follows-file-stamps ()
  "Unchanged files reuse fontification and changed files refresh it."
  (let ((s (agent-review--make-session :root "/r/"))
        (agent-review--fontify-cache (make-hash-table :test #'equal))
        (agent-review--fontify-render-cache (make-hash-table :test #'equal))
        (stamp 1)
        (stamp-calls 0)
        (calls 0))
    (cl-letf (((symbol-function 'agent-review--file-stamp)
               (lambda (_)
                 (cl-incf stamp-calls)
                 stamp))
              ((symbol-function 'agent-review--read-file)
               (lambda (_) "one\n"))
              ((symbol-function 'agent-review--fontify)
               (lambda (_ content)
                 (cl-incf calls)
                 (vconcat (agent-review--lines content)))))
      (should (equal (agent-review--fontified-line s "a" 1) "one"))
      (should (equal (agent-review--fontified-line s "a" 1) "one"))
      (should (= calls 1))
      (should (= stamp-calls 1))
      (setq stamp 2)
      (clrhash agent-review--fontify-render-cache)
      (should (equal (agent-review--fontified-line s "a" 1) "one"))
      (should (= calls 2))
      (should (= stamp-calls 2)))))

(ert-deftest agent-review-render-reuses-entries-until-invalidated ()
  "Comment-only redraws do not recompute the underlying diff."
  (let ((s (agent-review--make-session
            :id "cache" :mode 'git :root "/r/" :comments nil))
        (calls 0))
    (with-temp-buffer
      (agent-review-mode)
      (setq agent-review--session s)
      (cl-letf (((symbol-function 'agent-review--entries)
                 (lambda (_)
                   (cl-incf calls)
                   nil)))
        (agent-review--render)
        (agent-review--render)
        (should (= calls 1))
        (agent-review--invalidate-content-cache)
        (agent-review--render)
        (should (= calls 2))))))

(ert-deftest agent-review-git-entries-shows-only-unstaged-changes ()
  "A worktree review excludes committed and staged changes."
  (let ((root (make-temp-file "agent-review-repo-" t)) initial topic)
    (unwind-protect
        (progn
          (agent-review--git root "init" "--quiet")
          (with-temp-file (expand-file-name "value.txt" root) (insert "one\n"))
          (agent-review--git root "add" "value.txt")
          (agent-review--git root "-c" "user.name=Agent Review"
                             "-c" "user.email=agent-review@example.invalid"
                             "-c" "commit.gpgsign=false"
                             "commit" "--quiet" "-m" "initial")
          (setq initial (string-trim (agent-review--git root "rev-parse" "HEAD")))
          (agent-review--git root "checkout" "--quiet" "-b" "topic")
          (with-temp-file (expand-file-name "value.txt" root) (insert "two\n"))
          (agent-review--git root "add" "value.txt")
          (agent-review--git root "-c" "user.name=Agent Review"
                             "-c" "user.email=agent-review@example.invalid"
                             "-c" "commit.gpgsign=false"
                             "commit" "--quiet" "-m" "topic change")
          (setq topic (string-trim (agent-review--git root "rev-parse" "HEAD")))
          (with-temp-file (expand-file-name "value.txt" root) (insert "working\n"))
          (should (equal (agent-review-tests--lines
                          (agent-review--git-entries root))
                         '((del 1 nil "two") (add nil 1 "working"))))
          (agent-review--git root "add" "value.txt")
          (with-temp-file (expand-file-name "README.md" root)
            (insert "# New file\n"))
          (let ((entries (agent-review--git-entries root)))
            (should (equal (mapcar (lambda (e) (plist-get e :file)) entries)
                           '("README.md" "README.md")))
            (should (equal (agent-review-tests--lines entries)
                           '((add nil 1 "# New file")))))
          (should (equal (agent-review-tests--lines
                          (agent-review--git-entries root topic))
                         '((del 1 nil "one") (add nil 1 "two"))))
          (should (equal (agent-review-tests--lines
                          (agent-review--git-entries root initial))
                         '((add nil 1 "one"))))
          (should (equal (sort (mapcar #'cdr (agent-review--git-commits root))
                               #'string<)
                         (sort (list topic initial) #'string<))))
      (delete-directory root t))))

(ert-deftest agent-review-stage-stages-only-the-selected-hunk ()
  "Staging a hunk applies only that hunk and refreshes the Git diff."
  (let* ((s (agent-review--make-session :mode 'git :root "/r/"))
         (hunk '(:kind hunk :file "values.txt" :text "@@ -1 +1 @@"))
         (diff (concat "diff --git a/values.txt b/values.txt\n"
                       "--- a/values.txt\n"
                       "+++ b/values.txt\n"
                       "@@ -1 +1 @@\n"
                       "-old 2\n"
                       "+new 2\n"
                       "@@ -18 +18 @@\n"
                       "-old 18\n"
                       "+new 18\n"))
         git-root git-args applied-root applied-patch refreshed)
    (cl-letf (((symbol-function 'agent-review--current) (lambda () s))
              ((symbol-function 'agent-review--review-target-at-point)
               (lambda (_) (list "values.txt" hunk nil)))
              ((symbol-function 'agent-review--git)
               (lambda (root &rest args)
                 (setq git-root root
                       git-args args)
                 diff))
              ((symbol-function 'agent-review--git-apply)
               (lambda (root patch)
                 (setq applied-root root
                       applied-patch patch)))
              ((symbol-function 'agent-review--refresh-content)
               (lambda () (setq refreshed t))))
      (agent-review-stage))
    (should (equal git-root "/r/"))
    (should (equal (car (last git-args)) ":(literal)values.txt"))
    (should (equal applied-root "/r/"))
    (should (string-match-p "^\\+new 2$" applied-patch))
    (should-not (string-match-p "new 18" applied-patch))
    (should refreshed)))

(ert-deftest agent-review-stage-adds-the-file-outside-a-hunk ()
  "Staging outside a hunk adds the whole file to the regular index."
  (let ((s (agent-review--make-session :mode 'git :root "/r/"))
        git-call refreshed)
    (cl-letf (((symbol-function 'agent-review--current) (lambda () s))
              ((symbol-function 'agent-review--review-target-at-point)
               (lambda (_) (list "new.txt" nil nil)))
              ((symbol-function 'agent-review--git)
               (lambda (root &rest args)
                 (setq git-call (cons root args))
                 ""))
              ((symbol-function 'agent-review--git-apply)
               (lambda (&rest _) (error "File staging must not apply a patch")))
              ((symbol-function 'agent-review--refresh-content)
               (lambda () (setq refreshed t))))
      (agent-review-stage))
    (should (equal git-call '("/r/" "add" "--all" "--" ":(literal)new.txt")))
    (should refreshed)))

(ert-deftest agent-review-stage-rejects-non-working-tree-reviews ()
  "File reviews and selected commits reject staging before calling Git."
  (dolist (s (list (agent-review--make-session :mode 'files :root "/r/")
                   (agent-review--make-session
                    :mode 'git :root "/r/" :revision "deadbeef")))
    (cl-letf (((symbol-function 'agent-review--current) (lambda () s))
              ((symbol-function 'agent-review--git)
               (lambda (&rest _) (error "Git must not be called"))))
      (should-error (agent-review-stage) :type 'user-error))))

(ert-deftest agent-review-stage-rejects-a-stale-hunk-without-refreshing ()
  "A missing hunk does not change the index or refresh the review."
  (let ((s (agent-review--make-session :mode 'git :root "/r/"))
        refreshed)
    (cl-letf (((symbol-function 'agent-review--current) (lambda () s))
              ((symbol-function 'agent-review--review-target-at-point)
               (lambda (_) (list "values.txt"
                                 '(:kind hunk :file "values.txt" :text "@@ -1 +1 @@")
                                 nil)))
              ((symbol-function 'agent-review--git) (lambda (&rest _) ""))
              ((symbol-function 'agent-review--git-apply)
               (lambda (&rest _) (error "A stale hunk must not be applied")))
              ((symbol-function 'agent-review--refresh-content)
               (lambda () (setq refreshed t))))
      (should-error (agent-review-stage) :type 'user-error))
    (should-not refreshed)))

(ert-deftest agent-review-working-tree-entries-match-the-regular-git-diff ()
  "Legacy session ids never filter the working tree's regular Git diff."
  (let* ((entries '((:kind file :file "values.txt")
                    (:kind add :file "values.txt" :new 1 :text "new")))
         (key (agent-review--review-key entries "values.txt"))
         (s (agent-review--make-session :mode 'git :root "/r/"
                                      :reviewed (list key)))
         (agent-review--session s))
    (should (equal (agent-review--visible-entries entries) entries))))

(ert-deftest agent-review-mark-reviewed-hides-only-the-selected-hunk-without-git ()
  "Marking one hunk reviewed hides only that hunk and never invokes Git."
  (let* ((entries (agent-review--parse-diff
                   (concat "--- a/values.txt\n"
                           "+++ b/values.txt\n"
                           "@@ -1 +1 @@\n"
                           "-old 2\n"
                           "+new 2\n"
                           "@@ -18 +18 @@\n"
                           "-old 18\n"
                           "+new 18\n")))
         (hunk (cl-find 'hunk entries :key (lambda (e) (plist-get e :kind))))
         (s (agent-review--make-session
             :id "reviewed" :mode 'git :root "/r/" :revision "deadbeef"))
         (agent-review-directory (make-temp-file "agent-review-test-" t)))
    (unwind-protect
        (with-temp-buffer
          (agent-review-mode)
          (setq agent-review--session s
                agent-review--entries-cache entries
                agent-review--entries-cache-valid t)
          (setf (agent-review-session-buffer s) (current-buffer))
          (let ((inhibit-read-only t))
            (insert (propertize "hunk\n" 'agent-review-hunk hunk)))
          (goto-char (point-min))
          (cl-letf (((symbol-function 'agent-review--git)
                     (lambda (&rest _) (error "Git must not be called"))))
            (agent-review-mark-reviewed))
          (should (= (length (agent-review-session-reviewed s)) 1))
          (should-not (string-match-p (regexp-quote "@@ -1 +1 @@") (buffer-string)))
          (should-not (string-match-p "new 2" (buffer-string)))
          (should (string-match-p (regexp-quote "@@ -18 +18 @@") (buffer-string)))
          (should (string-match-p "new 18" (buffer-string))))
      (delete-directory agent-review-directory t))))

(ert-deftest agent-review-reviewed-hunk-reappears-when-its-content-changes ()
  "A content change gives a reviewed hunk a new id and makes it visible again."
  (let* ((entries (agent-review--parse-diff
                   (concat "--- a/values.txt\n"
                           "+++ b/values.txt\n"
                           "@@ -1 +1 @@\n"
                           "-old 2\n"
                           "+new 2\n"
                           "@@ -18 +18 @@\n"
                           "-old 18\n"
                           "+new 18\n")))
         (hunk (cl-find 'hunk entries :key (lambda (e) (plist-get e :kind))))
         (key (agent-review--review-key entries "values.txt" hunk))
         (s (agent-review--make-session :mode 'git :root "/r/" :revision "deadbeef" :reviewed (list key)))
         (changed (copy-tree entries)))
    (with-temp-buffer
      (agent-review-mode)
      (setq agent-review--session s)
      (should-not
       (cl-find-if
        (lambda (e)
          (and (eq (plist-get e :kind) 'hunk)
               (string-prefix-p "@@ -1 " (plist-get e :text))))
        (agent-review--visible-entries entries)))
      (plist-put (cl-find "new 2" changed
                          :key (lambda (e) (plist-get e :text)) :test #'equal)
                 :text "edited 2")
      (should (cl-find-if
               (lambda (e)
                 (and (eq (plist-get e :kind) 'hunk)
                      (string-prefix-p "@@ -1 " (plist-get e :text))))
               (agent-review--visible-entries changed))))))

(ert-deftest agent-review-reviewed-file-hides-an-untracked-file ()
  "A file without hunks is hidden by its whole-file review id."
  (let* ((entries '((:kind file :file "new.txt" :note "untracked")
                    (:kind add :file "new.txt" :new 1 :text "new")))
         (key (agent-review--review-key entries "new.txt"))
         (s (agent-review--make-session :mode 'git :root "/r/" :revision "deadbeef" :reviewed (list key))))
    (with-temp-buffer
      (agent-review-mode)
      (setq agent-review--session s)
      (should (null (agent-review--visible-entries entries))))))

(ert-deftest agent-review-review-conflict-matches-comments-in-the-range ()
  "Only open comments in the target hunk or file prevent marking it reviewed."
  (let* ((entries (agent-review--parse-diff
                   (concat "--- a/values.txt\n"
                           "+++ b/values.txt\n"
                           "@@ -1,3 +1,3 @@\n"
                           " line 1\n"
                           "-old 2\n"
                           "+new 2\n"
                           " line 3\n"
                           "@@ -18,3 +18,3 @@\n"
                           " line 18\n"
                           "-old 19\n"
                           "+new 19\n"
                           " line 20\n")))
         (hunks (cl-remove-if-not
                 (lambda (e) (eq (plist-get e :kind) 'hunk)) entries))
         (first-hunk (car hunks))
         (second-hunk (cadr hunks))
         (inside '(:id "inside" :file "values.txt" :side "new"
                       :start_line 1 :end_line 3))
         (old-side '(:id "old-side" :file "values.txt" :side "old"
                         :start_line 2 :end_line 2))
         (outside '(:id "outside" :file "values.txt" :side "new"
                        :start_line 19 :end_line 19))
         (other-file '(:id "other" :file "other.txt" :start_line 2 :end_line 2)))
    (should (eq (agent-review--review-conflict
                 (list inside outside) "values.txt" first-hunk entries)
                inside))
    (should-not (agent-review--review-conflict
                 (list inside) "values.txt" second-hunk entries))
    (should (eq (agent-review--review-conflict
                 (list old-side) "values.txt" first-hunk entries)
                old-side))
    (should-not (agent-review--review-conflict
                 (list other-file) "values.txt" first-hunk entries))
    (should-not (agent-review--review-conflict
                 (list (plist-put (copy-sequence inside) :resolved t))
                 "values.txt" first-hunk entries))
    (should-not (agent-review--review-conflict
                 (list outside) "values.txt" first-hunk entries))
    (should (eq (agent-review--review-conflict
                 (list inside outside) "values.txt" nil nil)
                inside))))

(ert-deftest agent-review-mark-reviewed-refuses-a-commented-hunk-before-saving ()
  "A commented hunk signals a user error without changing the review session."
  (let* ((entries (agent-review--parse-diff
                   (concat "--- a/values.txt\n"
                           "+++ b/values.txt\n"
                           "@@ -1 +1 @@\n"
                           "-old\n"
                           "+new\n")))
         (hunk (cl-find 'hunk entries :key (lambda (e) (plist-get e :kind))))
         (s (agent-review--make-session
             :mode 'git :root "/r/" :revision "deadbeef"
             :comments '((:id "c_1" :file "values.txt" :side "new"
                          :start_line 1 :end_line 1))))
         (changed nil))
    (with-temp-buffer
      (agent-review-mode)
      (setq agent-review--session s)
      (let ((inhibit-read-only t))
        (insert (propertize "hunk\n" 'agent-review-hunk hunk)))
      (goto-char (point-min))
      (cl-letf (((symbol-function 'agent-review--cached-entries)
                 (lambda (_) entries))
                ((symbol-function 'agent-review--changed)
                 (lambda (&rest _) (setq changed t))))
        (should-error (agent-review-mark-reviewed) :type 'user-error)
        (should-not changed)
        (should-not (agent-review-session-reviewed s))))))

(defun agent-review-tests--comment (start end anchor)
  "Return a comment on START..END anchored on ANCHOR."
  (list :id "c_1" :file "plan.md" :start_line start :end_line end :anchor anchor))

(ert-deftest agent-review-reanchor-keeps-a-comment-whose-lines-are-unchanged ()
  "A comment stays put when its text is still where it was."
  (let ((c (agent-review--reanchor (agent-review-tests--comment 2 2 "b")
                                   ["a" "b" "c"])))
    (should (equal (plist-get c :start_line) 2))
    (should-not (plist-get c :drifted))))

(ert-deftest agent-review-reanchor-follows-lines-that-moved ()
  "Lines inserted above a commented range shift the comment down."
  (let ((c (agent-review--reanchor (agent-review-tests--comment 1 2 "b\nc")
                                   ["new" "new" "a" "b" "c"])))
    (should (equal (list (plist-get c :start_line) (plist-get c :end_line)) '(4 5)))
    (should-not (plist-get c :drifted))))

(ert-deftest agent-review-reanchor-prefers-the-nearest-of-several-matches ()
  "When the text repeats, the occurrence nearest the old line wins."
  (let ((c (agent-review--reanchor (agent-review-tests--comment 5 5 "x")
                                   ["x" "a" "a" "a" "a" "x" "a"])))
    (should (equal (plist-get c :start_line) 6))))

(ert-deftest agent-review-reanchor-marks-a-comment-drifted-when-its-text-is-gone ()
  "A comment whose text was rewritten keeps its lines and is marked drifted."
  (let ((c (agent-review--reanchor (agent-review-tests--comment 2 2 "b")
                                   ["a" "B" "c"])))
    (should (equal (plist-get c :start_line) 2))
    (should (plist-get c :drifted))))

(ert-deftest agent-review-reanchor-clears-drift-once-the-text-is-back ()
  "A drifted comment recovers when its text reappears."
  (let ((c (agent-review--reanchor
            (append (agent-review-tests--comment 2 2 "b") '(:drifted t))
            ["a" "b"])))
    (should-not (plist-get c :drifted))))

(ert-deftest agent-review-reanchor-ignores-a-range-longer-than-the-file ()
  "A range that no longer fits in the file drifts instead of erroring."
  (should (plist-get (agent-review--reanchor (agent-review-tests--comment 1 3 "a\nb\nc")
                                             ["a"])
                     :drifted)))

(ert-deftest agent-review-refresh-reanchors-comments-after-file-edits ()
  "A content refresh follows an unchanged anchor moved by an agent edit."
  (let* ((root (make-temp-file "agent-review-reanchor-" t))
         (file (expand-file-name "plan.md" root))
         (s (agent-review--make-session
             :root (file-name-as-directory root) :mode 'files :files (list file)
             :comments (list (agent-review-tests--comment 2 2 "target")))))
    (unwind-protect
        (progn
          (with-temp-file file (insert "new\na\ntarget\n"))
          (should (agent-review--reanchor-comments s))
          (should (= (plist-get (car (agent-review-session-comments s)) :start_line) 3))
          (should-not (agent-review--reanchor-comments s)))
      (delete-directory root t))))

(ert-deftest agent-review-git-state-tracks-new-and-further-edited-files ()
  "The git state changes on a new untracked file and on each later edit to it."
  (let* ((root (make-temp-file "agent-review-watch-" t))
         (file (expand-file-name "docs/new.md" root)))
    (unwind-protect
        (progn
          (agent-review--git root "init" "--quiet")
          (let ((clean (agent-review--git-state root)))
            (make-directory (expand-file-name "docs" root))
            (with-temp-file file (insert "new\n"))
            (let ((added (agent-review--git-state root)))
              (should-not (equal clean added))
              (with-temp-file file (insert "new\nmore\n"))
              (should-not (equal added (agent-review--git-state root))))))
      (delete-directory root t))))

(ert-deftest agent-review-finish-prompt-approves-a-round-without-comments ()
  "Finishing with no comments approves without changes."
  (should (equal (agent-review--finish-prompt nil "/r/z-ai/r.json")
                 "Review approved with no comments — no changes requested.\n")))

(ert-deftest agent-review-finish-prompt-approves-when-everything-is-resolved ()
  "Resolved comments alone approve the round."
  (should (string-prefix-p
           "Review approved. All comments are resolved"
           (agent-review--finish-prompt '((:id "c_1" :body "x" :resolved t))
                                        "/r/z-ai/r.json"))))

(ert-deftest agent-review-finish-prompt-hands-over-only-open-comments ()
  "Open comments are listed as JSON with the command for the next round."
  (let ((prompt (agent-review--finish-prompt
                 '((:id "c_1" :file "plan.md" :side "new" :start_line 3 :end_line 4
                    :anchor "a\nb" :body "Use SQS" :author "kei"
                    :replies ((:author "agent" :body "Done")))
                   (:id "c_2" :body "closed" :resolved t))
                 "/r/z-ai/r.json")))
    (should (string-prefix-p "The review finished with 1 unresolved comment.\n" prompt))
    (should (string-match-p (regexp-quote "\"id\":\"c_1\"") prompt))
    (should (string-match-p (regexp-quote "\"anchor\":\"a\\nb\"") prompt))
    (should (string-match-p (regexp-quote "\"replies\":[{\"author\":\"agent\",\"body\":\"Done\"}]") prompt))
    (should-not (string-match-p "c_2" prompt))
    (should-not (string-match-p "\"side\"" prompt))
    (should (string-match-p (regexp-quote "to\n\n  /r/z-ai/r.json\n\nas a JSON array") prompt))))

(ert-deftest agent-review-finish-prompt-counts-several-open-comments ()
  "The opening sentence uses the plural for several comments."
  (should (string-prefix-p
           "The review finished with 2 unresolved comments."
           (agent-review--finish-prompt '((:id "c_1" :body "x") (:id "c_2" :body "y"))
                                        "/r/z-ai/r.json"))))

(ert-deftest agent-review-finish-prompt-flags-removed-lines-and-drift ()
  "Comments on removed lines and drifted comments say so."
  (let ((prompt (agent-review--finish-prompt
                 '((:id "c_1" :file "a" :side "old" :start_line 1 :end_line 1
                    :body "x" :drifted t))
                 "/r/z-ai/r.json")))
    (should (string-match-p (regexp-quote "\"side\":\"old\"") prompt))
    (should (string-match-p (regexp-quote "\"drifted\":true") prompt))))

(ert-deftest agent-review-comment-json-does-not-store-rounds ()
  "Comments persist independently of review rounds."
  (let ((json (agent-review--comment-json
               '(:id "c_1" :body "x" :author "kei" :round 3))))
    (should-not (plist-member json :round))))

(ert-deftest agent-review-parse-replies-reads-ids-and-trimmed-bodies ()
  "Each reply object becomes an (ID . BODY) pair with the body trimmed."
  (should (equal (agent-review--parse-replies
                  "[{\"id\": \"c_1\", \"body\": \" 直しました\\n\"}, {\"id\": \"c_2\", \"body\": \"ok\"}]")
                 '(("c_1" . "直しました") ("c_2" . "ok")))))

(ert-deftest agent-review-parse-replies-accepts-an-empty-array ()
  "An agent with nothing to say still completes its turn."
  (should (null (agent-review--parse-replies "[]"))))

(ert-deftest agent-review-parse-replies-rejects-malformed-input ()
  "Truncated JSON, non-arrays and replies without a string body are errors."
  (should-error (agent-review--parse-replies "[{\"id\": \"c_1\""))
  (should-error (agent-review--parse-replies "{\"id\": \"c_1\", \"body\": \"x\"}"))
  (should-error (agent-review--parse-replies "[{\"id\": \"c_1\", \"body\": 3}]")))

(ert-deftest agent-review-add-replies-appends-to-the-matching-comment ()
  "Replies go after existing ones; unknown ids and empty bodies are dropped."
  (let* ((comments (list (list :id "c_1" :body "x"
                               :replies (list (list :author "kei" :body "why?")))
                         (list :id "c_2" :body "y")))
         (result (agent-review--add-replies
                  comments '(("c_1" . "done") ("c_9" . "lost") ("c_2" . "")) "agent")))
    (should (equal (plist-get (car result) :replies)
                   '((:author "kei" :body "why?") (:author "agent" :body "done"))))
    (should-not (plist-get (cadr result) :replies))
    (should (equal (length (plist-get (car comments) :replies)) 1))))

(ert-deftest agent-review-session-id-ignores-the-order-of-files ()
  "The same files in another order resume the same review."
  (should (equal (agent-review--session-id 'files "/r/" '("/r/a" "/r/b") nil)
                 (agent-review--session-id 'files "/r/" '("/r/b" "/r/a") nil))))

(ert-deftest agent-review-session-id-separates-git-branches ()
  "Each branch of a repository gets its own git review."
  (should-not (equal (agent-review--session-id 'git "/r/" nil "main")
                     (agent-review--session-id 'git "/r/" nil "topic"))))

(ert-deftest agent-review-session-id-separates-selected-commits ()
  "Comments on one selected commit do not leak into another review."
  (should-not (equal (agent-review--session-id 'git "/r/" nil nil "aaaa")
                     (agent-review--session-id 'git "/r/" nil nil "bbbb"))))

(ert-deftest agent-review-session-layout-stays-compatible-across-reloads ()
  "Session layout changes preserve buffers and make reviewed ids writable."
  (let* ((buffer (generate-new-buffer " *agent-review-legacy*"))
         (legacy (record 'agent-review-session "old" 'git "/r/" nil
                         1 "reviewing" nil nil nil nil nil buffer))
         (interim (record 'agent-review-session "interim" 'git "/r/" nil
                          1 "reviewing" nil nil nil nil nil "deadbeef" buffer)))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (agent-review-mode)
            (setq agent-review--session legacy))
          (let ((normalized (agent-review--normalize-session-layout legacy)))
            (should (eq (agent-review-session-buffer normalized) buffer))
            (should-not (agent-review--session-revision normalized))
            (should-not (agent-review--session-reviewed normalized))
            (setf (agent-review-session-reviewed normalized) '("reviewed-id"))
            (should (equal (agent-review-session-reviewed normalized)
                           '("reviewed-id")))
            (should (eq (buffer-local-value 'agent-review--session buffer) normalized)))
          (with-current-buffer buffer
            (setq agent-review--session interim))
          (let ((normalized (agent-review--normalize-session-layout interim)))
            (should (eq (agent-review-session-buffer normalized) buffer))
            (should (equal (agent-review--session-revision normalized) "deadbeef"))
            (should (eq (buffer-local-value 'agent-review--session buffer) normalized))))
      (kill-buffer buffer))))

(ert-deftest agent-review-mode-binds-staging-and-commit-selection ()
  "A Git review can stage a hunk with s and open the commit picker with S."
  (should (eq (keymap-lookup agent-review-mode-map "s")
              #'agent-review-stage))
  (should (eq (keymap-lookup agent-review-mode-map "S")
              #'agent-review-select-commit)))

(ert-deftest agent-review-lines-drops-only-the-final-newline ()
  "A trailing newline ends the last line; blank lines inside are kept."
  (should (equal (agent-review--lines "a\n\nb\n") '("a" "" "b")))
  (should (equal (agent-review--lines "a") '("a")))
  (should (null (agent-review--lines ""))))

(ert-deftest agent-review-read-file-ignores-directories ()
  "Gitlinks are directories in the worktree and have no file contents to read."
  (let ((dir (make-temp-file "agent-review-gitlink-" t)))
    (unwind-protect
        (should (null (agent-review--read-file dir)))
      (delete-directory dir))))

(ert-deftest agent-review-render-hides-resolved-comments ()
  "Resolved comments stay in the session but disappear from the review buffer."
  (let ((s (agent-review--make-session
            :id "comments" :mode 'git :root "/r/"
            :comments '((:id "open" :body "SHOW-OPEN" :author "kei")
                        (:id "closed" :body "HIDE-RESOLVED" :author "kei"
                         :resolved t)))))
    (with-temp-buffer
      (agent-review-mode)
      (setq agent-review--session s)
      (cl-letf (((symbol-function 'agent-review--entries) (lambda (_s) nil)))
        (agent-review--render))
      (should (string-match-p "SHOW-OPEN" (buffer-string)))
      (should-not (string-match-p "HIDE-RESOLVED" (buffer-string))))))

(ert-deftest agent-review-safe-local-string-lists-accept-only-proper-lists ()
  "Local visibility settings reject malformed values without signaling."
  (should (agent-review--list-of-strings-p nil))
  (should (agent-review--list-of-strings-p '("*.out" "Cargo.lock")))
  (should-not (agent-review--list-of-strings-p "*.out"))
  (should-not (agent-review--list-of-strings-p '("*.out" . "Cargo.lock")))
  (should-not (agent-review--list-of-strings-p '("*.out" 1))))

(ert-deftest agent-review-select-files-overrides-the-initial-visibility ()
  "File selection can hide files and reveal files hidden by configuration."
  (let ((agent-review-hidden-file-regexps '("\\`Cargo\\.lock\\'"))
        (agent-review-hidden-file-globs nil)
        (entries '((:kind file :file "src/main.rs")
                   (:kind file :file "Cargo.lock")))
        (renders 0))
    (with-temp-buffer
      (agent-review-mode)
      (setq agent-review--session (agent-review--make-session :mode 'git :root "/r/"))
      (cl-letf (((symbol-function 'agent-review--cached-entries)
                 (lambda (_) entries))
                ((symbol-function 'completing-read-multiple)
                 (lambda (&rest _) '("Cargo.lock")))
                ((symbol-function 'agent-review--render)
                 (lambda () (cl-incf renders))))
        (should (equal (mapcar (lambda (entry) (plist-get entry :file))
                               (agent-review--visible-entries entries))
                       '("src/main.rs")))
        (call-interactively #'agent-review-select-files))
      (should (equal (mapcar (lambda (entry) (plist-get entry :file))
                             (agent-review--visible-entries entries))
                     '("Cargo.lock")))
      (should (= renders 1)))))

(ert-deftest agent-review-hidden-file-globs-accept-unescaped-patterns ()
  "Shell wildcards hide matching files without regular expression escaping."
  (let ((agent-review-hidden-file-regexps nil)
        (agent-review-hidden-file-globs '("*.out" "logs/*")))
    (with-temp-buffer
      (dolist (file '("run.out" "nested/run.out"
                      "logs/run.txt" "logs/nested/run.txt"))
        (should-not (agent-review--file-visible-p file)))
      (should (agent-review--file-visible-p "src/run.txt"))
      (setq agent-review--file-overrides '(("nested/run.out" . t)))
      (should (agent-review--file-visible-p "nested/run.out")))))

(ert-deftest agent-review-dir-locals-control-default-file-visibility ()
  "Project dir-locals configure ignores in non-file review buffers."
  (let* ((root (file-name-as-directory (make-temp-file "agent-review-locals-" t)))
         (agent-review-hidden-file-globs nil)
         (agent-review-hidden-file-regexps nil)
         (enable-local-variables t))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name ".dir-locals.el" root)
            (insert "((nil . ((agent-review-hidden-file-globs . (\"*.out\"))\n"
                    "              (agent-review-hidden-file-regexps . (\"\\\\.min\\\\.js\\\\'\")))))\n"))
          (with-temp-buffer
            (agent-review-mode)
            (setq agent-review--session (agent-review--make-session :mode 'git :root root)
                  default-directory temporary-file-directory)
            (agent-review--apply-dir-locals)
            (should (equal default-directory root))
            (should (equal agent-review-hidden-file-globs '("*.out")))
            (should (equal agent-review-hidden-file-regexps '("\\.min\\.js\\'")))
            (should-not (agent-review--file-visible-p "nested/result.out"))
            (should-not (agent-review--file-visible-p "src/app.min.js"))
            (should (agent-review--file-visible-p "src/app.js"))))
      (delete-directory root t))))

(ert-deftest agent-review-visible-file-selection-is-available-from-the-mode-map ()
  "The review buffer binds f to its file selector."
  (should (eq (keymap-lookup agent-review-mode-map "f")
              #'agent-review-select-files)))

(ert-deftest agent-review-display-descriptions-omit-review-rounds ()
  "Review headers and resume candidates do not expose the internal round counter."
  (let ((s (agent-review--make-session
            :id "abc123" :mode 'git :root "/r/" :round 4 :comments nil)))
    (with-temp-buffer
      (agent-review-mode)
      (setq agent-review--session s)
      (should-not (string-match-p "[Rr]ound" (agent-review--header-line))))
    (should-not (string-match-p "[Rr]ound" (agent-review--describe s)))))

(ert-deftest agent-review-save-and-load-round-trip ()
  "A saved session reads back with comments, replies, snapshots and reviewed ids."
  (let* ((agent-review-directory (make-temp-file "agent-review-test-" t))
         (s (agent-review--make-session
             :id "abc123" :mode 'files :root "/r/" :files '("/r/plan.md")
             :revision "0123456789abcdef"
             :reviewed '("hunk-review-id")
             :round 2 :state "agent"
             :comments '((:id "c_1" :file "plan.md" :side "new" :start_line 1
                          :end_line 1 :anchor "a" :body "日本語" :author "kei"
                          :resolved t
                          :replies ((:author "agent" :body "ok"))))
             :snapshot '(("plan.md" . "a\n"))
             :prev-snapshot nil)))
    (unwind-protect
        (progn
          (agent-review--save s)
          (should (file-exists-p
                   (expand-file-name "r/abc123/review.json" agent-review-directory)))
          (should (equal (agent-review--reply-file s)
                         (expand-file-name "r/abc123/replies.json"
                                           agent-review-directory)))
          (let ((l (agent-review--load "abc123")))
            (should (eq (agent-review-session-mode l) 'files))
            (should (equal (agent-review-session-files l) '("/r/plan.md")))
            (should (equal (agent-review-session-revision l) "0123456789abcdef"))
            (should (equal (agent-review-session-reviewed l) '("hunk-review-id")))
            (should (equal (agent-review-session-round l) 2))
            (should (equal (agent-review-session-comments l)
                           (agent-review-session-comments s)))
            (should (equal (agent-review-session-snapshot l) '(("plan.md" . "a\n"))))
            (should (null (agent-review-session-prev-snapshot l)))
            (should (null (agent-review-session-approved l)))))
      (delete-directory agent-review-directory t))))

(ert-deftest agent-review-load-of-an-unknown-session-is-nil ()
  "Loading a session that was never saved returns nil."
  (let ((agent-review-directory (make-temp-file "agent-review-test-" t)))
    (unwind-protect
        (should (null (agent-review--load "ffffff")))
      (delete-directory agent-review-directory))))

(defmacro agent-review-tests--with-finish-session (var &rest body)
  "Run BODY in a review buffer whose files session with one open comment is VAR."
  (declare (indent 1))
  `(let* ((agent-review-directory (make-temp-file "agent-review-test-" t))
          (kill-ring nil)
          (interprogram-cut-function nil)
          (,var (agent-review--make-session
                 :id "fin123" :mode 'files :root "/r/" :files nil
                 :comments '((:id "c_1" :file "a" :start_line 1 :end_line 1
                              :body "fix")))))
     (unwind-protect
         (with-temp-buffer
           (agent-review-mode)
           (setq agent-review--session ,var)
           (cl-letf (((symbol-function 'agent-review--watch-replies) #'ignore))
             ,@body))
       (delete-directory agent-review-directory t))))

(ert-deftest agent-review-finish-without-a-shell-can-send-again ()
  "Without an agent-shell the prompt goes to the kill ring, and finishing again resends it."
  (agent-review-tests--with-finish-session s
    (cl-letf (((symbol-function 'agent-review--agent-shell) #'ignore))
      (agent-review-finish)
      (should (equal (agent-review-session-state s) "agent"))
      (should (string-match-p "c_1" (car kill-ring)))
      (should (string-match-p "send again" (agent-review--header-line)))
      (setq kill-ring nil)
      (agent-review-finish)
      (should (equal (car kill-ring) (agent-review-session-prompt s))))))

(ert-deftest agent-review-finish-keeps-the-round-open-when-delivery-fails ()
  "A shell refusing the prompt leaves the round being reviewed."
  (agent-review-tests--with-finish-session s
    (cl-letf (((symbol-function 'agent-review--agent-shell)
               (lambda (_) (current-buffer)))
              ((symbol-function 'agent-shell-insert)
               (lambda (&rest _) (user-error "Busy, try later"))))
      (should-error (agent-review-finish) :type 'user-error)
      (should (equal (agent-review-session-state s) "reviewing"))
      (should (null (agent-review-session-prompt s))))))

(ert-deftest agent-review-finish-copies-a-prompt-queued-for-an-agent-not-running ()
  "A shell without a running agent queues the prompt, which also goes to the kill ring."
  (agent-review-tests--with-finish-session s
    (cl-letf (((symbol-function 'agent-review--agent-shell)
               (lambda (_) (current-buffer)))
              ((symbol-function 'agent-shell-insert) #'ignore))
      (agent-review-finish)
      (should (equal (agent-review-session-state s) "agent"))
      (should (equal (car kill-ring) (agent-review-session-prompt s))))))

(ert-deftest agent-review-send-again-does-not-queue-the-prompt-twice ()
  "Sending again to a shell still waiting for its agent only refreshes the kill ring."
  (agent-review-tests--with-finish-session s
    (let ((agent-review--queued-shells (make-hash-table :test #'equal))
          (inserts 0))
      (cl-letf (((symbol-function 'agent-review--agent-shell)
                 (lambda (_) (current-buffer)))
                ((symbol-function 'agent-shell-insert)
                 (lambda (&rest _) (cl-incf inserts) nil)))
        (agent-review-finish)
        (setq kill-ring nil)
        (agent-review-finish)
        (should (= inserts 1))
        (should (equal (car kill-ring) (agent-review-session-prompt s)))))))

(ert-deftest agent-review-finish-drops-replies-left-from-an-earlier-round ()
  "A stale reply file is removed so it cannot start the next round early."
  (agent-review-tests--with-finish-session s
    (let ((file (agent-review--reply-file s)))
      (make-directory (file-name-directory file) t)
      (with-temp-file file (insert "[]"))
      (cl-letf (((symbol-function 'agent-review--agent-shell) #'ignore))
        (agent-review-finish))
      (should-not (file-exists-p file))
      (should (equal (agent-review-session-state s) "agent")))))

(defmacro agent-review-tests--with-shells (dirs &rest body)
  "Run BODY with agent-shell buffers started in DIRS.
DIRS name subdirectories of a temporary directory bound to `top'; the
buffers are bound to `shells'."
  (declare (indent 1))
  `(let* ((top (file-name-as-directory (make-temp-file "agent-review-shells-" t)))
          (shells (mapcar (lambda (dir)
                            (let ((cwd (file-name-as-directory (expand-file-name dir top)))
                                  (b (generate-new-buffer "*shell*")))
                              (make-directory cwd t)
                              (with-current-buffer b (setq default-directory cwd))
                              b))
                          ,dirs)))
     (unwind-protect
         (dlet ((features (cons 'agent-shell features)))
           (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () shells))
                     ((symbol-function 'agent-shell-cwd) (lambda () default-directory)))
             ,@body))
       (mapc #'kill-buffer shells)
       (delete-directory top t))))

(ert-deftest agent-review-agent-shell-picks-the-only-shell-of-the-project ()
  "The single shell started above the reviewed root is chosen without asking."
  (agent-review-tests--with-shells '("r" "other")
    (make-directory (expand-file-name "r/sub" top))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (error "Should not ask"))))
      (should (eq (agent-review--agent-shell (expand-file-name "r/sub/" top))
                  (car shells))))))

(ert-deftest agent-review-agent-shell-asks-before-using-another-project ()
  "Shells of other projects are only used when chosen, and empty input chooses none."
  (agent-review-tests--with-shells '("other")
    (make-directory (expand-file-name "r" top))
    (let (asked)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (prompt &rest _) (setq asked prompt) "")))
        (should (null (agent-review--agent-shell (expand-file-name "r/" top))))
        (should (string-match-p "No agent-shell in this project" asked))))))

(ert-deftest agent-review-agent-shell-is-nil-without-shells ()
  "No shell at all means no candidate and no question."
  (agent-review-tests--with-shells nil
    (should (null (agent-review--agent-shell top)))))

;;; agent-review-tests.el ends here
