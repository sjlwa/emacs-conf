;;; zig.el --- zig config -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(setq treesit-language-source-alist
      (append treesit-language-source-alist
              '((zig "https://github.com/tree-sitter/zig-tree-sitter"))))

(add-to-list 'auto-mode-alist '("\\.zig?\\'" . zig-ts-mode))

;; (add-hook 'zig-mode-hook 'eglot-ensure)
(add-hook 'zig-ts-mode-hook 'breadcrumb-mode)
(add-hook 'zig-ts-mode-hook 'global-company-mode)

(provide 'zig)

;;; zig.el ends here
