;; -*- lexical-binding: t; -*-
;; nerd-icon支持, 运行M-x nerd-icons-install-fonts安装字体
(use-package nerd-icons
  :straight t)

;; dashboard 更新
(use-package dashboard
  :straight t
  :init
  (setq dashboard-display-icons-p t)                     ;; display icons on both GUI and terminal
  (setq dashboard-icon-type 'nerd-icons)                 ;; use `nerd-icons' package
  :config
  (setq dashboard-banner-logo-title "Welcome to Emacs!") ;; 个性签名
  (setq dashboard-projects-backend 'projectile)          ;; 支持projectile
  (setq dashboard-startup-banner 'logo)                  ;; 也可以自定义图片
  (setq dashboard-items '((recents  . 10)                ;; 显示多少个最近文件
                          (bookmarks . 10)               ;; 显示多少个最近书签
                          (projects . 5)))               ;; 显示多少个最近项目
  (setq dashboard-set-heading-icons t)
  (setq dashboard-set-file-icons t)
  (setq dashboard-center-content t)                      ;; Content is not centered by default.
  (setq dashboard-vertically-center-content nil)         ;; vertically center content
  (setq dashboard-navigation-cycle t)                    ;; enable cycle navigation between each section
  (add-to-list 'dashboard-items '(agenda) t)
  (setq dashboard-week-agenda t)
  (setq dashboard-filter-agenda-entry 'dashboard-no-filter-agenda)
  (dashboard-setup-startup-hook))

;; ibuffer 显示图标
(use-package nerd-icons-ibuffer
  :straight t
  :defer t
  :hook (ibuffer-mode . nerd-icons-ibuffer-mode))

;; doom主题
;; 终端下配置环境变量`export COLORTERM=truecolor`
(use-package doom-themes
  :straight t
  :config
  (setq doom-themes-enable-bold t)   ;; if nil, bold is universally disabled
  (setq doom-themes-enable-italic t) ;; if nil, italics is universally disabled
  (doom-themes-visual-bell-config)   ;; Enable flashing mode-line on errors
  (doom-themes-org-config))          ;; Corrects (and improves) org-mode's native fontification.

(use-package catppuccin-theme
  :straight t)

;; doom modeline
(use-package doom-modeline
  :straight t
  :hook (after-init . doom-modeline-mode)
  :custom
  (doom-modeline-height 25)               ;; 固定高度，避免频繁重算
  (doom-modeline-bar-width 3)             ;; 左侧指示条宽度
  (doom-modeline-lsp t)                   ;; 保留 LSP 状态 (配合您的 eglot-booster)
  (doom-modeline-github nil)              ;; 关闭 Github 通知检测
  (doom-modeline-mu4e nil)                ;; 关闭邮件检测
  (doom-modeline-irc nil)                 ;; 关闭 IRC 检测
  (doom-modeline-env-version nil)         ;; 关闭环境版本检测
  (doom-modeline-major-mode-icon nil)     ;; 关闭大图标，节省渲染空间
  (doom-modeline-buffer-file-name-style 'relative-from-project)) ;; 显示相对路径，比绝对路径更轻量且实用

;; 主题随系统主题更换
(use-package auto-dark
  :straight t
  :custom
  (custom-safe-themes t)
  (auto-dark-themes '((catppuccin) (catppuccin)))
  (auto-dark-polling-interval-seconds 5)
  (auto-dark-allow-osascript nil)
  (auto-dark-allow-powershell nil)
  :hook
  (auto-dark-dark-mode
   . (lambda ()
       ;; something to execute when dark mode is detected
       (setq catppuccin-flavor 'mocha)
       (catppuccin-reload)
       ))
  (auto-dark-light-mode
   . (lambda ()
       ;; something to execute when light mode is detected
       (setq catppuccin-flavor 'latte)
       (catppuccin-reload)
       ))
  (after-init . auto-dark-mode))

;; 高亮工作区buffer
(use-package solaire-mode
  :straight t
  :after (doom-themes)
  :config
  (solaire-global-mode +1))

;; 缩进线
(use-package indent-bars
  :straight t
  :defer t
  :custom
  (indent-bars-treesit-support t)
  (indent-bars-treesit-highlight-current-scope t)
  :hook
  (after-change-major-mode .
			   (lambda ()
			     (when (derived-mode-p 'prog-mode)
			       (indent-bars-mode)))))

;; 括号彩虹高亮
(use-package rainbow-delimiters
  :straight t
  :defer t
  :hook (prog-mode . rainbow-delimiters-mode))

;; 高亮注释(TODO, FIXME等)
(use-package hl-todo
  :straight t
  :defer t
  :hook
  (prog-mode . hl-todo-mode))

;; GUI 配置
(if (display-graphic-p)
    (progn
      ;; (set-frame-parameter nil 'alpha-background 80) ;; 背景透明
      ;; (add-to-list 'default-frame-alist '(alpha-background . 80)) ;; 背景透明
      (setq-default cursor-type 'box) ;;光标类型
      (toggle-scroll-bar -1) ;; 关闭滚动条
      ;; 设置默认字体
      (set-face-attribute
       'default nil
       :family "Maple Mono NF CN"
       ;; :height 120
       :weight 'medium)))

;; 终端模拟器一般会认为CJK环境下的宽度模糊字符的宽度为1, 而emacs认为是2, 造成
;; 界面绘制异常, 设置这些字符在emacs下宽度为1
(setopt cjk-ambiguous-chars-are-wide nil)
(setq inhibit-startup-message t)               ;; 关闭启动 Emacs 时的欢迎界面
(menu-bar-mode -1)                             ;; 关闭菜单栏
(tool-bar-mode -1)                             ;; 关闭 Tool bar
(column-number-mode t)                         ;; 在 Mode line 上显示列号

(provide 'init-ui)
;;; init-ui.el ends here
