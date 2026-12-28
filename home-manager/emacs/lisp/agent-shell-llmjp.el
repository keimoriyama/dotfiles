;;; agent-shell-llmjp.el --- Use LLM-jp models through OpenCode -*- lexical-binding: t; -*-

;;; Commentary:

;; Adds an "LLM-jp" agent to agent-shell.  It is the regular OpenCode agent
;; with the user's OpenCode config, started on a model of the "llmjp"
;; provider (the LLM-jp Playground's OpenAI-compatible API) that the config
;; defines.  Only that provider is enabled, so the model menu lists LLM-jp
;; models alone.  The API key comes from the LLMJP_API_KEY environment variable.

(require 'agent-shell)
(require 'agent-shell-opencode)
(require 'json)
(require 'subr-x)

(defgroup my-agent-shell-llmjp nil
  "Use LLM-jp models through OpenCode."
  :group 'agent-shell)

(defcustom my-agent-shell-llmjp-default-model-id "llmjp/llm-jp-4.2-8b-thinking"
  "OpenCode model ID selected when an LLM-jp shell starts."
  :type 'string)

(defun my-agent-shell-llmjp-make-client (buffer)
  "Create an OpenCode ACP client for an LLM-jp shell in BUFFER.
Return nil when the API key is missing, which makes agent-shell discard
the half-made shell; signalling instead would leave it behind."
  (let ((key (getenv "LLMJP_API_KEY")))
    (if (and key (not (string-empty-p key)))
        (let ((agent-shell-opencode-environment
               (cons (concat "OPENCODE_CONFIG_CONTENT="
                             (json-encode '((enabled_providers . ["llmjp"]))))
                     agent-shell-opencode-environment)))
          (agent-shell-opencode-make-client :buffer buffer))
      (display-warning
       'my-agent-shell-llmjp
       "環境変数 LLMJP_API_KEY が設定されていません (~/.config/zsh/secrets.zsh で export し、Emacs を再起動してください)"
       :error)
      nil)))

(defun my-agent-shell-llmjp-make-agent-config ()
  "Create the agent-shell configuration for OpenCode on an LLM-jp model."
  (agent-shell-make-agent-config
   :identifier 'llmjp
   :mode-line-name "LLM-jp"
   :buffer-name "LLM-jp"
   :shell-prompt "LLM-jp> "
   :shell-prompt-regexp "LLM-jp> "
   :welcome-function #'agent-shell-opencode--welcome-message
   :icon-name "opencode.png"
   :client-maker #'my-agent-shell-llmjp-make-client
   :default-model-id (lambda () my-agent-shell-llmjp-default-model-id)
   :default-session-mode-id (lambda () agent-shell-opencode-default-session-mode-id)
   :default-config-options (lambda () agent-shell-opencode-default-config-options)
   :install-instructions "See https://opencode.ai/docs for installation."))

(defun my-agent-shell-llmjp-start ()
  "Start a new agent-shell with OpenCode on an LLM-jp model."
  (interactive)
  (agent-shell--dwim :config (my-agent-shell-llmjp-make-agent-config)
                     :new-shell t))

(provide 'agent-shell-llmjp)
;;; agent-shell-llmjp.el ends here
