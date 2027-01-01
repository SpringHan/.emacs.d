;;; This file is used for python configuration  -*- lexical-binding: t; -*-

;;; Indent
;; (setq-default python-indent-offset 2)

;;; Completing
(use-package python-mode
  :hook (python-mode . electric-indent-local-mode)
  :bind (:map python-mode-map
              ("C-c c" . spring/edit-pyproject-file))
  :config
  (add-hook 'python-mode-hook (lambda () (treesit-parser-create 'python)))

  (defun spring/edit-pyproject-file ()
    (interactive)
    (let ((root-dir (vc-root-dir 'Git)))
      (when root-dir
        (find-file (concat root-dir "pyproject.toml"))))))

; (gpack live-py-mode)

(provide 'spring-python)
