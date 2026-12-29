;;; emacs --- emacs configuration -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require 'commands)
(require 'dired-extra)
(require 'org-extra)
(require 'company-extra)
(require 'eshell-extra)
(require 'clipboard)
(require 'eglot-extra)

(defvar init-bye-buffers-pending-hide nil)

(defun bye-buffers-hide (patterns)
  (setq init-bye-buffers-pending-hide
        (append init-bye-buffers-pending-hide patterns)))

(require 'major-modes)

(defun init-bye-buffers ()
  (advice-remove 'switch-to-prev-buffer #'init-bye-buffers-advice)
  (advice-remove 'switch-to-next-buffer #'init-bye-buffers-advice)
  (require 'bye-buffers)
  (require 'bye-buffers-list)
  (when init-bye-buffers-pending-hide
    (bye-buffers-hide init-bye-buffers-pending-hide)
    (setq init-bye-buffers-pending-hide nil))
  (bye-buffers-mode))

(defun init-bye-buffers-advice (orig &rest args)
  (init-bye-buffers)
  (apply orig args))

(defun init-bye-buffers-lazy ()
  (advice-add 'switch-to-prev-buffer :around #'init-bye-buffers-advice)
  (advice-add 'switch-to-next-buffer :around #'init-bye-buffers-advice))

(init-bye-buffers-lazy)
(require 'mc)
(require 'pskill)

(setq esup-depth 0)
(defun esup-define-init ()
  (with-eval-after-load 'esup
    (setq esup-user-init-file (file-truename "~/.emacs"))
    (setq esup-depth 0)))


(add-hook 'after-init-hook #'init-interactive-modes)
(add-hook 'after-init-hook #'keymap-global-load)
(add-hook 'after-init-hook
          (lambda ()
            (run-with-idle-timer 0.5 nil #'global-diff-hl-mode)))


(defun start-window-system ()
  (load-theme 'nojma t))

(defun start-terminal-clipboard ()
  (advice-remove 'gui-select-text #'start-terminal-clipboard-advice)
  (advice-remove 'gui-selection-value #'start-terminal-clipboard-advice)
  (require 'clipetty)
  (require 'xclip)
  (global-clipetty-mode 1)
  (xclip-mode 1)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (clipetty-mode 1))))

(defun start-terminal-clipboard-advice (orig &rest args)
  (start-terminal-clipboard)
  (apply orig args))

(defun start-terminal-clipboard-lazy ()
  (advice-add 'gui-select-text :around #'start-terminal-clipboard-advice)
  (advice-add 'gui-selection-value :around #'start-terminal-clipboard-advice))

(defun start-terminal-system ()
  (normal-erase-is-backspace-mode 0)
  (run-with-idle-timer 0.5 nil #'diff-hl-margin-mode 1)
  (start-terminal-clipboard-lazy))

(defun start-display ()
  (if (display-graphic-p)
      (start-window-system)
    (start-terminal-system)))


(add-hook 'after-init-hook #'start-display)

(setq magit-log-margin '(t age 40 t 12))

(provide 'emacs)

;;; emacs.el ends here

