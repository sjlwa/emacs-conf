;;; python-config.el --- python-config  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(setq treesit-language-source-alist
      (append treesit-language-source-alist
              '((python "https://github.com/tree-sitter/tree-sitter-python"))))

(with-eval-after-load 'python-ts-mode
  (unless (treesit-language-available-p 'python)
    (treesit-install-language-grammar 'python)))

(add-to-list 'major-mode-remap-alist '(python-mode . python-ts-mode))

;; (add-hook 'python-ts-mode-hook 'lsp-deferred)

;; (add-hook 'python-ts-mode-hook 'eglot)
;; (eval-after-load 'python-ts-mode
;;   '(setq lsp-pyright-typechecking-mode "strict"))

;; (add-hook 'python-mode-hook 'eglot)
;;(eval-after-load 'python-mode
;;  '(setq lsp-pyright-typechecking-mode "strict"))

;; (bye-buffers-hide '("pylsp" "pyright"))

(provide 'python-config)

;;; python-config.el ends here
