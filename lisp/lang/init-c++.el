;; -*- lexical-binding: t; -*-
(use-package clang-format
  :straight t
  :defer t
  :hook
  ;; 在 C++ 模式（包括传统的和 Tree-sitter 模式）下，保存时自动格式化
  ((c++-mode c++-ts-mode) . (lambda ()
                              (add-hook 'before-save-hook #'clang-format-buffer nil t))))

(provide 'init-c++)
;;; init-c++.el ends here
