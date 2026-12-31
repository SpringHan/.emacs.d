;;; Markdown  -*- lexical-binding: t; -*-

(use-package markdown-ts-mode
  :mode "\\.md\\'"
  :config
  (defun spring/markdown-ts-insert-list-item ()
    (interactive)
    (end-of-line)
    (markdown-ts-insert-list-item))

  (defun spring/markdown-ts-toggle-math-preview ()
    (interactive)
    (setq markdown-ts-appear-enable-math-preview
          (not markdown-ts-appear-enable-math-preview)))

  (defun spring/insert-greek-letter (letter)
    (interactive (list (completing-read "Enter the letter: "
                                        '("alpha" "beta" "gamma" "delta" "lambda"
                                          "theta" "omega" "pi" "sigma"))))
    (insert (pcase letter
              ("alpha" "α")
              ("beta" "β")
              ("gamma" "γ")
              ("delta" "δ")
              ("lambda" "λ")
              ("theta" "θ")
              ("omega" "ω")
              ("pi" "π")
              ("sigma" "σ"))))

  (define-key markdown-ts-mode-map (kbd "M-S-<return>") #'markdown-ts-insert-list-item)
  (define-key markdown-ts-mode-map (kbd "M-RET") #'spring/markdown-ts-insert-list-item)
  (define-key markdown-ts-mode-map (kbd "C-c m") #'spring/markdown-ts-toggle-math-preview)
  (define-key markdown-ts-mode-map (kbd "C-c i") #'spring/insert-greek-letter))

(use-package mathjax)
(use-package markdown-ts-appear
  :hook (markdown-ts-mode . markdown-ts-appear-mode))

(provide 'spring-markdown)
