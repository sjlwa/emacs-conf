;;; major-modes.el ---  major modes configuration -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

;;; -*- lexical-binding: t -*-

(require 'treesit-auto)

(setq treesit-language-source-alist
      '((bash "https://github.com/tree-sitter/tree-sitter-bash")
        (elisp "https://github.com/Wilfred/tree-sitter-elisp")
        (json "https://github.com/tree-sitter/tree-sitter-json")
        (toml "https://github.com/tree-sitter/tree-sitter-toml")))

(add-to-list 'load-path "~/dev/emacs-conf/major-modes/plangs/")

(require 'c-cpp)
(require 'dotnet)
(require 'javascript)
(require 'php)
(require 'python)
(require 'rust)

(load "~/dev/emacs-conf/major-modes/markdown.el" nil t)
;; (load "~/dev/emacs-conf/major-modes/makefile.el" nil t)
(load "~/dev/emacs-conf/major-modes/plantuml.el" nil t)
(load "~/dev/emacs-conf/major-modes/web.el" nil t)
(load "~/dev/emacs-conf/major-modes/yaml.el" nil t)

(add-to-list 'auto-mode-alist '("\\.tf?\\'" . hcl-mode))
(add-to-list 'auto-mode-alist '("\\Dockerfile\\'" . dockerfile-ts-mode))

;; (if (require 'rainbow-delimiters nil 'noerror)
;;     (add-hook 'prog-mode-hook 'rainbow-delimiters-mode))

(add-hook 'emacs-lisp-mode-hook #'flymake-mode)

(provide 'major-modes)

;;; major-modes.el ends here
