;; -*- lexical-binding: t; -*-
(add-hook 'c-mode-hook (lambda () (c-set-style "linux")))

(add-hook 'c-ts-mode-hook
          (lambda ()
            (c-ts-mode-set-style 'linux)
            (setq-local c-ts-indent-offset 8)))

(provide 'init-c)
;;; init-c.el ends here
