;;; python.el --- python-conf  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(add-to-list 'treesit-language-source-alist
             '(python "https://github.com/tree-sitter/tree-sitter-python"))

;; (add-to-list 'auto-mode-alist '("\\.py\\'" . python-ts-mode))
;; (add-hook 'python-ts-mode-hook 'lsp-deferred)

;; (add-hook 'python-ts-mode-hook 'eglot)
;; (eval-after-load 'python-ts-mode
;;   '(setq lsp-pyright-typechecking-mode "strict"))

;; (add-hook 'python-mode-hook 'eglot)
;;(eval-after-load 'python-mode
;;  '(setq lsp-pyright-typechecking-mode "strict"))

;; (bye-buffers-hide '("pylsp" "pyright"))

(provide 'python)

;;; python.el ends here
