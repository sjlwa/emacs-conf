;; -*- lexical-binding: t; -*-

;; temporarily increase `gc-cons-threshold' when loading to speed up startup.
(setq gc-cons-threshold most-positive-fixnum
      read-process-output-max (* 1024 1024))

(add-hook 'after-init-hook
          #'(lambda ()
              (setq gc-cons-threshold (* 64 1024 1024)
                    read-process-output-max 65536)))

(setenv "LSP_USE_PLISTS" "true")

(add-to-list 'load-path "~/dev/emacs-conf")
(add-to-list 'load-path "~/dev/emacs-conf/preload/")
(add-to-list 'load-path "~/dev/emacs-conf/major-modes/")
(add-to-list 'load-path "~/dev/bye-buffers/")

(setq package-enable-at-startup nil
      package-quickstart t)

(unless (load (expand-file-name "package-quickstart" user-emacs-directory) t t)
  (setq package-enable-at-startup t
        package-quickstart nil))

(with-eval-after-load 'package
  (require 'packages))

(require 'initializers)
(require 'functions)
(require 'ifunctions)
(require 'keymaps)
(require 'icomplete-extra)

(add-hook 'after-init-hook #'restore-init-config)

(init-config)

(setq-default emacs-load-source 'emacs)

;; (setq inhibit-messages t)
;; (load "~/dev/emacs-conf/major-modes/image.el" nil inhibit-messages)

;;; early-init.el ends here.
