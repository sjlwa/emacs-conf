;;; javascript.el --- javascript config -*- lexical-binding: t -*-
;;; Code:

;; (require 'treesit-predicate-rewrite)
;; (load
;;  "/home/sjlwa/.emacs.d/elpa/tree-sitter-20220212.1632/treesit-predicate-rewrite.el"
;;  nil nil nil t)


(setq treesit-language-source-alist
      (append treesit-language-source-alist
              '((javascript "https://github.com/tree-sitter/tree-sitter-javascript"
                            "master" "src"))))

;; (add-to-list 'auto-mode-alist '("\\.js\\'" . js-ts-mode))
;; (add-to-list 'auto-mode-alist '("\\.mjs\\'" . js-ts-mode))

;; (add-hook 'js2-mode-hook 'skewer-mode)

(defun javascript-mode-init ()
  (require 'js-comint)
  (local-set-key (kbd "C-c C-c") 'js-send-buffer))

(add-hook 'js-ts-mode-hook #'javascript-mode-init)

(bye-buffers-hide '("*jsts"))

(provide 'javascript)

;;; javascript.el ends here

