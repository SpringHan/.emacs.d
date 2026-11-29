;;; Markdown  -*- lexical-binding: t; -*-

(use-package markdown-ts-mode
  :mode "\\.md\\'"
  :config
  (defun spring/markdown-ts-insert-list-item ()
    (interactive)
    (end-of-line)
    (markdown-ts-insert-list-item))

  (define-key markdown-ts-mode-map (kbd "M-S-<return>") #'markdown-ts-insert-list-item)
  (define-key markdown-ts-mode-map (kbd "M-RET") #'spring/markdown-ts-insert-list-item))

(use-package markdown-ts-appear
  :hook (markdown-ts-mode . markdown-ts-appear-mode))

(provide 'spring-markdown)
