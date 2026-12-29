;;; rust.el --- rust.el -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(setq treesit-language-source-alist
      (append treesit-language-source-alist
              '((rust "https://github.com/tree-sitter/tree-sitter-rust"))))

(add-to-list 'auto-mode-alist '("\\.rs\\'" . rust-ts-mode))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs '(rust-ts-mode . ("rust-analyzer"))))

(provide 'rust)

;;; rust.el ends here
