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

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '((python-base-mode :language-id "python")
                 .
                 ("rass" "--" "ty" "server" "--" "ruff" "server"))))

(provide 'python-config)

;;; python-config.el ends here
