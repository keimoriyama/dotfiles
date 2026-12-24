;;; agent-shell-fix-region.el --- Ask an agent to fix the selected code -*- lexical-binding: t; -*-

;;; Commentary:

;; Send the active region and a fix instruction to an agent-shell, queueing
;; the request when the agent is busy.

;;; Code:

(require 'agent-shell)
(require 'subr-x)

;;;###autoload
(defun my-agent-shell-fix-region ()
  "選択したコードと修正方針を agent-shell へ送り、修正を依頼する."
  (interactive)
  (unless (region-active-p)
    (user-error "修正するコードを選択してください"))
  (unless buffer-file-name
    (user-error "ファイルを開いたバッファでコードを選択してください"))
  (let ((instruction (string-trim (read-string "修正方針: "))))
    (when (string-empty-p instruction)
      (user-error "修正方針を入力してください"))
    ;; シェルの起動・選択より先に範囲を取得する。agent-shell の DWIM が
    ;; 範囲を消費すると、ここで組み立てるプロンプトからコードが抜ける。
    (let* ((context (agent-shell--get-decorated-region :deactivate t))
           (shell-buffer (agent-shell--shell-buffer))
           (prompt (format (concat "選択したコードを修正してください。\n"
                                   "提案だけで終わらず、実際にファイルを修正してください。\n\n"
                                   "## 修正方針\n%s\n\n"
                                   "## 対象コード\n%s\n")
                           instruction context)))
      (let ((delivery
             (condition-case err
                 (with-current-buffer shell-buffer
                   (agent-shell-prompt-queue prompt))
               (error
                (kill-new prompt)
                (user-error "agent-shell への送信に失敗しました: %s (依頼内容は kill ring に保存しました)"
                            (error-message-string err))))))
        (unless delivery
          ;; nil は起動中シェルへのキュー登録を表す。起動に失敗しても
          ;; 再選択・再入力なしで送り直せるよう、依頼内容を残す。
          (kill-new prompt)
          (message "agent-shell の起動待ちです。依頼内容は kill ring にも保存しました"))
        delivery))))

(provide 'agent-shell-fix-region)
;;; agent-shell-fix-region.el ends here
