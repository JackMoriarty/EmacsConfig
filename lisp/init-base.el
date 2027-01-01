;; -*- lexical-binding: t; -*-
;; 禁用双向文本支持
(setq bidi-paragraph-direction 'left-to-right)
(setq bidi-inhibit-bpa t)

;; 快捷打开配置文件
(defun open-init-file()
  (interactive)
  (find-file (expand-file-name "init.el" user-emacs-directory)))
(global-set-key (kbd "<f2>") 'open-init-file)

;; 外部修改文件时，刷新 Buffer
(setq auto-revert-use-notify t)       ;; 让 OS 主动通知，而不是 Emacs 轮询
(setq auto-revert-avoid-polling t)    ;; Emacs 29+ 推荐配置，彻底避免后台轮询

(delete-selection-mode t)                      ;; 选中后输入进行文本替换
(setq make-backup-files nil)                   ;; 关闭文件自动备份
(global-set-key (kbd "M-/") 'hippie-expand)    ;; 文本展开
(savehist-mode 1)                              ;; 打开 Buffer 历史记录保存
(setq use-short-answers t)                     ;; 使用简短的确认方式
(setq confirm-kill-emacs 'yes-or-no-p)         ;; emacs退出前确认

;;设置窗口redo和undo
(when (fboundp 'winner-mode)
  (winner-mode 1)
  (global-set-key (kbd "C-c w r") 'winner-redo)
  (global-set-key (kbd "C-c w u") 'winner-undo))

;; 剪切板
(global-set-key (kbd "C-S-c") 'clipboard-kill-ring-save) ;; 复制到系统剪贴板
(global-set-key (kbd "C-S-v") 'clipboard-yank)           ;; 从系统剪贴板粘贴
(global-set-key (kbd "C-S-x") 'clipboard-kill-region)    ;; 剪切到系统剪贴板

(put 'upcase-region 'disabled nil)   ;; 开启选区字符转大写快捷键'C-x C-u'
(put 'downcase-region 'disabled nil) ;; 开启选区字符转大写快捷键'C-x C-l'

;; 不加载默认输入法
(setq default-input-method nil)
(setq current-input-method nil)

(add-to-list 'load-path (expand-file-name "lang" (file-name-directory load-file-name)))
(add-to-list 'load-path (expand-file-name "mode" (file-name-directory load-file-name)))

(require 'init-ui)
(require 'init-core)
(require 'init-lang)
(require 'init-mode)
(require 'init-prog)
(require 'init-project)
(require 'init-os)
(require 'init-ai)

(provide 'init-base)
;;; init-base.el ends here
