;; -*- lexical-binding: t; -*-
(use-package llm
  :straight t)

;; 句子翻译
(use-package gt
  :straight t
  :defer t
  :config
  ;; (setq gt-debug-p t)
  (setq gt-default-translator
        (gt-translator
         :taker
         (gt-taker
	  :langs '(en zh)
	  :text 'word
	  :pick 'paragraph)
         :engines
         (list
	  ;; (gt-chatgpt-engine
	  ;;  :host "[RemoteHost]"
	  ;;  :path "/chat/completions"
	  ;;  :model "[RemoteModel]")
          (gt-google-engine)
	  (gt-bing-engine))
         :render
         (gt-buffer-render))))

;; 输入翻译, 需要安装crow-translate或者ollama
(use-package insert-translated-name
  :straight (:host github :repo "manateelazycat/insert-translated-name"
                   :files ("*.py" "*.el"))
  :config
  ;; 默认使用crow后端，本地llm设置为ollama, 在线llm则设置为llm
  ;; (setq insert-translated-name-program "ollama")
  ;; Ollama模型
  ;; (setq insert-translated-name-ollama-model-name "[OllamaModel]")
  ;; 在线模型，则需要设置provider
  ;; (require 'llm-openai)
  ;; (setq llm-warn-on-nonfree nil)
  ;; (setq insert-translated-name-llm-provider
  ;;       (make-llm-openai-compatible
  ;;        :url "[RemoteHostURL]" ;; for example "https://api.ai.com/v1/"
  ;;        :key (auth-source-pick-first-password
  ;; 	       :host "[RemoteHost]"
  ;; 	       :user "apikey")
  ;; 	 :chat-model "[RemoteModel]"))
  )

(provide 'init-ai)
;;; init-ai.el ends here
