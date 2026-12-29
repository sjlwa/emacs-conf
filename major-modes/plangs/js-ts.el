;;; -*- lexical-binding: t -*-

(defun load-lang--typescript ()
  (setq treesit-language-source-alist
        (append treesit-language-source-alist
                '((tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
                  (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src"))))

  (add-to-list 'auto-mode-alist '("\\.ts\\'" . jtsx-typescript-mode))
  (add-to-list 'auto-mode-alist '("\\.tsx\\'" . jtsx-tsx-mode))
  (add-to-list 'auto-mode-alist '("\\.jsx\\'" . jtsx-jsx-mode))

  ;; (with-eval-after-load 'lsp
  ;;   (add-to-list 'lsp--formatting-indent-alist '(tsx-ts-mode . typescript-ts-mode-indent-offset))) ;; No funciona
  ;; (add-hook 'typescript-ts-mode-hook 'lsp)
  ;; (add-hook 'tsx-ts-mode-hook 'lsp)

  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 '(jtsx-typescript-mode . ("typescript-language-server"
                                           "--stdio"
                                           "--tsserver-path" "tsserver"))))
  (bye-buffers-hide '("ts-ls")))

(defun language-configure-astro ()
  (setq treesit-language-source-alist
        (append treesit-language-source-alist
                '((astro "https://github.com/virchau13/tree-sitter-astro"))))

  (add-to-list 'auto-mode-alist '("\\.astro\\'" . astro-ts-mode))
  ;; (add-hook 'astro-ts-mode-hook
  ;;           '(lambda ()
  ;;              (setq lsp-disabled-clients '(eslint))
  ;;              (lsp)))

  (add-hook 'astro-ts-mode-hook
            (lambda ()
              (setq-local eglot-workspace-configuration
                          '((:typescript . (:tsdk "node_modules/typescript/lib"))))))

  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs '(astro-ts-mode . ("astro-ls" "--stdio"))))
  (bye-buffers-hide '("astro-ls")))

(load-lang--typescript)
(language-configure-astro)





;; ;; Add astro support
;; (use-package tree-sitter
;;   :config
;;   (use-package tree-sitter-langs)
;;   (global-tree-sitter-mode))

;; ;; Custom injection for Astro CSS
;; (tree-sitter-require 'css)
;; (tree-sitter-require 'javascript)

;; Teach treesitter about Astro's CSS-in-JS
;; (add-to-list 'tree-sitter-injection-regexps
;;              '((astro-ts-mode) "\\`<style[^>]*>" "\\`</style>" nil (css-content) css))e

;; Update astro-ts-mode--range-settings




;; (defvar astro-ts-mode--range-settings
;;   (treesit-range-rules
;;    :embed 'css
;;    :host 'astro
;;    :local t
;;    '((style_element (raw_text) @cap))  ; This treats entire style block as pure CSS

;; (setq  astro-ts-mode--range-settings
;;   (treesit-range-rules
;;    :embed 'tsx
;;    :host 'astro
;;    :local t
;;    '((frontmatter (frontmatter_js_block) @cap)
;;      (attribute_interpolation (attribute_js_expr) @cap)
;;      (html_interpolation (permissible_text) @cap)
;;      (script_element (raw_text) @cap)
;;      ;; ADD THIS FOR STYLE BLOCKS:
;;      (style_expression (js_expression) @cap))

;;    :embed 'css
;;    :host 'astro
;;    :local t
;;    '((style_element (raw_text) @cap)))
