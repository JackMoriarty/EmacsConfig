;; -*- lexical-binding: t; -*-
(require 'ansi-color)

(define-derived-mode log-ansi-mode fundamental-mode "Log (ANSI)"
  "Major mode for viewing ANSI-colored log files."

  (auto-revert-tail-mode 1)
  (setq auto-revert-verbose nil)
  (setq buffer-read-only t)

  (let ((inhibit-read-only t))
    (ansi-color-apply-on-region (point-min) (point-max)))

  (add-hook 'after-change-functions
            (lambda (beg end _len)
              (let ((new-text (buffer-substring-no-properties beg end)))
                ;; 检查是否包含 ANSI 转义序列 (ESC [)
                (when (string-match-p "\033\\[" new-text)
                  (let ((inhibit-read-only t))
                    (ansi-color-apply-on-region beg end)))))
            nil t))

(provide 'log-ansi-mode)
;;; log-ansi-mode.el ends here
