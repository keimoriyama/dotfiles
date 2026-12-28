;;; docudebug-llm.el --- LLM steps of docudebug -*- lexical-binding: t; -*-

;;; Commentary:

;; Prompts and answer parsing for the LLM steps: term extraction, relation
;; classification, semantic warnings and claim weakening.  Every prompt asks
;; for a single JSON object; an answer that cannot be parsed counts as a
;; failure of that one step.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'docudebug-api)

(defconst docudebug-llm--json-rule
  "出力は JSON オブジェクト 1 つだけにしてください。前置きや説明文、コードブロックの記号は付けないでください。"
  "Instruction appended to every system prompt.")

(defun docudebug-llm--system (text)
  "Return the system prompt TEXT followed by the JSON rule."
  (concat text "\n" docudebug-llm--json-rule))

(defun docudebug-llm--strings (value)
  "Return the strings in the list VALUE."
  (and (listp value) (seq-filter #'stringp value)))

(defun docudebug-llm--node-block (label node)
  "Describe NODE under LABEL for a prompt."
  (concat (format "【%s】\n%s\n" label (plist-get node :text))
          (when (plist-get node :heading)
            (format "所属する節: %s\n" (plist-get node :heading)))
          (when (plist-get node :defines)
            (format "この段落で定義・導入される用語: %s\n"
                    (string-join (plist-get node :defines) "、")))))

(defun docudebug-llm-minor-edit-p (old new callback)
  "Call CALLBACK with t only for a confirmed cosmetic edit from OLD to NEW."
  (docudebug-api-chat
   (docudebug-llm--system
    (concat "修正前後の段落を比較してください。誤字や表記だけの修正で、"
            "主張、数値、用語、引用、論理関係に変化がなければ {\"minor\":true} を返してください。"
            "判断できない場合や意味が変わる場合は {\"minor\":false} を返してください。"))
   (format "修正前\n%s\n修正後\n%s" old new)
   (lambda (answer)
     (funcall callback (eq t (plist-get (docudebug-api-extract-json answer) :minor))))))

(defun docudebug-llm-terms (text callback)
  "Extract the terms TEXT defines and uses; call CALLBACK with the result.
The result is (:defines LIST :uses LIST), or nil on failure."
  (docudebug-api-chat
   (docudebug-llm--system
    "あなたは学術文書の用語を分析します。与えられた段落について、その段落が定義・導入する専門用語や略語・記号 (defines) と、定義せずに使っている専門用語 (uses) を挙げてください。一般的な語は含めません。形式: {\"defines\": [\"用語\"], \"uses\": [\"用語\"]}")
   (concat "段落:\n" text)
   (lambda (answer)
     (let ((json (docudebug-api-extract-json answer)))
       (funcall callback
                (and json
                     (list :defines (docudebug-llm--strings (plist-get json :defines))
                           :uses (docudebug-llm--strings (plist-get json :uses)))))))))

(defun docudebug-llm-classify (a b callback)
  "Classify the relation between the nodes A and B; call CALLBACK.
The result is an edge plist, the symbol `none' when there is no
relation, or nil on failure."
  (docudebug-api-chat
   (docudebug-llm--system
    (concat
     "あなたは文書の論理構造を分析します。段落 A と段落 B の関係を次のいずれか 1 つに分類してください。\n"
     "- Supports: 一方の段落が、もう一方の段落の主張の根拠や前提になっている。\n"
     "- Depends_Context: 一方の段落が、もう一方の段落で定義・導入された用語や設定を前提にしている。term にその用語を入れる。\n"
     "- Contradicts: 二つの段落の主張が両立しない。\n"
     "- None: 上のどれにも当てはまらない。\n"
     "direction は、根拠・定義を与える側から受け取る側へ向けて \"a->b\" か \"b->a\" で書きます。Contradicts では \"a->b\" とします。\n"
     "形式: {\"relation\": \"Supports\", \"direction\": \"a->b\", \"term\": \"\", \"explanation\": \"日本語で一文\"}"))
   (concat (docudebug-llm--node-block "段落 A" a) "\n" (docudebug-llm--node-block "段落 B" b))
   (lambda (answer)
     (let* ((json (docudebug-api-extract-json answer))
            (rel (plist-get json :relation))
            (type (and (stringp rel)
                       (car (member (intern rel) '(Supports Depends_Context Contradicts None)))))
            (b->a (equal (plist-get json :direction) "b->a"))
            (term (plist-get json :term)))
       (funcall callback
                (cond ((null type) nil)
                      ((eq type 'None) 'none)
                      (t (list :from (plist-get (if b->a b a) :id)
                               :to (plist-get (if b->a a b) :id)
                               :type type
                               :term (and (stringp term) (not (string-empty-p term)) term)
                               :explanation (let ((e (plist-get json :explanation)))
                                              (if (stringp e) e ""))))))))))

(defun docudebug-llm--context (node premises cites)
  "Describe NODE with its PREMISES (nodes) and CITES (keys) for a prompt."
  (concat (docudebug-llm--node-block "対象の段落" node)
          (cl-loop for p in premises for i from 1
                   concat (concat "\n" (docudebug-llm--node-block (format "前提の段落 %d" i) p)))
          (when cites
            (format "\n引用している文献のキー: %s\n" (string-join cites "、")))))

(defun docudebug-llm-warnings (node premises cites callback)
  "Find semantic problems in NODE given PREMISES and CITES; call CALLBACK.
The result is a list of (:type STRING :message STRING), possibly empty,
or the symbol `failed'."
  (docudebug-api-chat
   (docudebug-llm--system
    (concat
     "あなたは論文の査読者です。対象の段落を、前提の段落と引用文献を踏まえて点検し、問題があれば挙げてください。\n"
     "- Weak_Argument: 主張に対して根拠が弱い。\n"
     "- Unsupported_Claim: 根拠も引用もない断定がある。\n"
     "- Contradiction: 前提の段落と食い違う。\n"
     "問題がなければ空の配列を返します。message は日本語で一文にします。\n"
     "形式: {\"warnings\": [{\"type\": \"Weak_Argument\", \"message\": \"...\"}]}"))
   (docudebug-llm--context node premises cites)
   (lambda (answer)
     (let ((json (docudebug-api-extract-json answer)))
       (funcall callback
                (if (and json (listp (plist-get json :warnings)))
                    (cl-loop for w in (plist-get json :warnings)
                             when (and (stringp (plist-get w :type)) (stringp (plist-get w :message)))
                             collect (list :type (plist-get w :type) :message (plist-get w :message)))
                  'failed))))))

(defun docudebug-llm-weaken (node premises cites callback)
  "Ask for a version of NODE with weaker claims; call CALLBACK with it or nil."
  (docudebug-api-chat
   (docudebug-llm--system
    (concat
     "あなたは論文の共著者です。対象の段落の主張を、前提の段落と引用文献で支えられる程度まで弱めて書き直してください。\n"
     "事実や数値は変えず、断定の強さだけを下げます。\\cite{...} や [cite:@...] などの引用やコマンドはそのまま残し、文体も元に合わせます。\n"
     "形式: {\"text\": \"書き直した段落\"}"))
   (docudebug-llm--context node premises cites)
   (lambda (answer)
     (let* ((json (docudebug-api-extract-json answer))
            (text (plist-get json :text)))
       (funcall callback (and (stringp text) (not (string-empty-p text)) text))))
   t))

(provide 'docudebug-llm)
;;; docudebug-llm.el ends here
