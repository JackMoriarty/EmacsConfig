;; -*- lexical-binding: t; -*-
;; 项目管理
(use-package projectile
  :straight t
  :defer t
  :bind-keymap ("C-c p" . projectile-command-map)
  :config
  (projectile-mode 1)
  (setq projectile-track-known-projects-automatically nil))

;; consult-projectile
(use-package consult-projectile
  :straight t
  :defer t
  :after (projectile consult))

(use-package magit
  :defer t
  :straight t)

(use-package diff-hl
  :straight t
  :config
  (global-diff-hl-mode 1)
  (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh))

(use-package blamer
  :straight (:host github :repo "Artawower/blamer.el")
  :custom
  (blamer-entire-formatter "      %s")
  (blamer-idle-time 1.5)
  (blamer-max-commit-message-length 50)
  (blamer-min-offset 6)
  (blamer-self-author-name "You")
  (blamer-type 'visual)
  :custom-face
  (blamer-face ((t :foreground "#7a88cf"
                   :background nil
                   :italic t)))
  :bind
  ("<f3>" . blamer-mode))

;; 远程开发
(use-package ppcompile
  :straight t
  :defer t
  :config
  (setq ppcompile-rsync-exclude-list
        '("*.o" ".git*" ".svn*" "*.~undo-tree~" ".dir-locals.el")))

(provide 'init-project)
;;; init-project.el ends here
