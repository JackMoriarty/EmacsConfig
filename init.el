;; -*- lexical-binding: t; -*-
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 6))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;; 安装use-package
(straight-use-package 'use-package)

;; straight使用ssh 协议下载
;; (setq straight-vc-git-default-protocol 'ssh)

;; 性能benchmark
(use-package benchmark-init
  :straight t
  :config
  ;; To disable collection of benchmark data after init is done.
  (add-hook 'after-init-hook 'benchmark-init/deactivate))

;; 导入shell环境变量
(use-package exec-path-from-shell
  :straight t
  :if (display-graphic-p)
  :config
  (exec-path-from-shell-initialize))

(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))
;; 在加载配置前恢复文件处理钩子，确保加密/远程文件读取正常
(setq file-name-handler-alist old-file-name-handler-alist)
(require 'init-base)

;; gc优化
(use-package gcmh
  :straight t
  :config
  (gcmh-mode 1))

(provide 'init)
;;; init.el ends here
