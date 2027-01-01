;; -*- lexical-binding: t; -*-
;; 文件管理器
(use-package dirvish
  :straight t
  :defer t
  :bind
  (("C-x d" . dirvish)              ;; 全屏模式：按 C-x d，占据全屏，多列预览

   :map dirvish-mode-map
   ("TAB" . dirvish-subtree-toggle) ;; 按 TAB 展开/折叠当前目录
   ("RET" . dired-find-file)        ;; 按回车：如果是目录则进入，如果是文件则打开
   ("q" . dirvish-quit))            ;; 按 q 退出 dirvish

  :config
  (dirvish-override-dired-mode)
  (setq dirvish-mode-line-format '(:left (sort symlink) :right (omit yank index)))
  (setq dirvish-mode-line-height 10)
  (setq dirvish-attributes '(nerd-icons file-time file-size collapse subtree-state))
  (setq dirvish-subtree-state-style 'nerd)
  (setq delete-by-moving-to-trash t)
  (setq dirvish-path-separators (list
                                 (format "  %s " (nerd-icons-codicon "nf-cod-home"))
                                 (format "  %s " (nerd-icons-codicon "nf-cod-root_folder"))
                                 (format " %s " (nerd-icons-faicon "nf-fa-angle_right"))))
  (setq dired-listing-switches "-l --almost-all --human-readable --group-directories-first --no-group"))

;; 终端
(use-package vterm-toggle
  :straight t
  :defer t
  :config
  (setq vterm-toggle-fullscreen-p nil)
  (setq vterm-buffer-name "*vterm-toggle*")
  (add-to-list 'display-buffer-alist
               '((lambda (buffer-or-name _)
                   (let ((buffer (get-buffer buffer-or-name)))
                     (with-current-buffer buffer
                       (or (equal major-mode 'vterm-mode)
                           (string-prefix-p vterm-buffer-name (buffer-name buffer))))))
                 ;; 当前窗口
                 ;; (display-buffer-reuse-window display-buffer-same-window)
                 ;; 位于底部
                 (display-buffer-reuse-window display-buffer-at-bottom)
                 (window-height . 0.35)
                 ;; 位于右侧
                 ;; (display-buffer-reuse-window display-buffer-in-side-window)
                 ;; (side . right)
                 ;; (window-width . 0.35)
                 (reusable-frames . visible)))
  (with-eval-after-load 'vterm
    (unbind-key "M-0" vterm-mode-map))
  :bind ("C-c t" . 'vterm-toggle))

;; 补全 UI
(use-package vertico
  :straight t
  :init (vertico-mode))

(use-package vertico-directory
  :after vertico
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy)
  :bind (:map vertico-map
              ("DEL" . vertico-directory-delete-char)
              ("RET" . vertico-directory-enter)))

;; 异步搜索与导航
(use-package consult
  :straight t
  :bind (("C-s" . consult-line)
         ("C-x b" . consult-buffer)
         ("C-c j" . consult-ripgrep)
         ("C-c i" . consult-imenu)
         ("C-c g" . consult-git-grep)
         ("C-x C-@" . consult-mark)
         ("C-x C-SPC" . consult-mark)
         :map minibuffer-local-map
         ("C-r" . consult-history)))

;; 丰富注解
(use-package marginalia
  :straight t
  :init (marginalia-mode)
  :bind (:map minibuffer-local-map
              ("M-A" . marginalia-cycle)))

;; 图标支持
(use-package nerd-icons-completion
  :straight t
  :after marginalia
  :config
  (nerd-icons-completion-mode)
  (add-hook 'marginalia-mode-hook #'nerd-icons-completion-marginalia-setup))

;; 命令历史按频率排序
(use-package amx
  :straight t
  :config (amx-mode))

;; 窗口切换增强
(use-package ace-window
  :straight t
  :defer t
  :bind (("C-x o" . 'ace-window)))

;; 单行光标移动增强，行首/文字开头，行尾/注释前行尾
(use-package mwim
  :straight t
  :defer t
  :bind
  ("C-a" . mwim-beginning-of-code-or-line)
  ("C-e" . mwim-end-of-code-or-line))

;; 多行光标
(use-package multiple-cursors
  :straight t
  :defer t
  :bind (("C-c m c" . mc/edit-lines)
         ("C-c m a" . mc/mark-all-like-this)
         ("C->" . mc/mark-next-like-this)
         ("C-<" . mc/mark-previous-like-this)))

(use-package vundo
  :straight t
  :defer t
  :bind ("C-x u" . vundo))

;; 单词跳转
(use-package avy
  :straight t
  :defer t
  :bind
  (("M-j" . avy-goto-char-timer)))

;; 高亮光标下相同词语
(use-package symbol-overlay
  :straight t
  :defer t
  :config
  (setq symbol-overlay-priority 100)
  :bind
  ("M-i" . symbol-overlay-put)
  ("M-n" . symbol-overlay-switch-forward)
  ("M-p" . symbol-overlay-switch-backward)
  ("<f7>" . symbol-overlay-mode)
  ("<f8>" . symbol-overlay-remove-all))

;; 词典
(use-package bing-dict
  :straight t
  :defer t
  :config
  (setq bing-dict-add-to-kill-ring t)
  (setq bing-dict-show-thesaurus 'both)
  :bind
  ("C-c d" . bing-dict-brief))

;; ananconda 环境管理
(use-package pyvenv
  :straight t
  :config
  (setenv "WORKON_HOME" (expand-file-name "~/.conda/envs"))
  (setq python-shell-interpreter "python3")
  ;; (pyvenv-workon "py312") ;; 设置pyvenv默认虚拟环境名
  (pyvenv-mode t))

;; 自动保存
(use-package super-save
  :straight t
  :config
  (setq super-save-auto-save-when-idle t)
  (add-to-list 'super-save-triggers 'ace-window)
  (super-save-mode +1))

;; 删除修改行的行尾空格
(use-package ws-butler
  :straight t
  :defer t
  :hook
  (prog-mode . ws-butler-mode))

;; 辅助选择单词, 句子等
(use-package expand-region
  :straight t
  :defer t
  :bind ("M-=" . er/expand-region))

;; 调整窗格大小
(use-package windresize
  :straight t
  :defer t)

;; 大文件
(use-package vlf
  :straight t
  :config
  (require 'vlf-setup)
  (setq vlf-application 'dont-ask))

(global-so-long-mode 1) ;; 大文件保护
(which-key-mode 1)

(provide 'init-core)
;;; init-core.el ends here
