;;; org-extra.el --- org mode configuration  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(defun org-mode-boost-gc (orig-fun &rest args)
  (let ((gc-cons-threshold most-positive-fixnum))
    (apply orig-fun args)))

(defun org-mode-define-tasks-status ()
  (setq org-todo-keywords '((sequence "TODO" "DOING" "|" "DONE")))
  (setq org-todo-keyword-faces
      '(("TODO" . org-todo)
        ("DOING" . org-drawer)
        ("DONE" . org-done))))

(defun org-mode-define-config ()
    (setq org-startup-folded nil)            ;; Show all content, no folding
    (setq org-startup-with-inline-images nil) ;; Don't show inline images
    (setq org-hide-emphasis-markers nil)     ;; Show emphasis markers

(defun org-mode-define-config ()
    (setq org-startup-folded nil)
    (setq org-startup-with-inline-images nil)
    (setq org-hide-emphasis-markers nil)
    (setq org-support-shift-select t
          org-startup-indented t)
    (add-hook 'org-mode-hook #'visual-line-mode))

(defun org-define-keymap ()
  (org-defkey org-mode-map [remap org-metaleft] #'windmove-left)
  (org-defkey org-mode-map [remap org-metaright] #'windmove-right)
  (org-defkey org-mode-map [remap org-metaup] #'windmove-up)
  (org-defkey org-mode-map [remap org-metadown] #'windmove-down))

(with-eval-after-load 'org
  (advice-add 'org-mode :around #'org-mode-boost-gc)
  (org-mode-define-config)
  ;;; (org-agenda-define-calendar)
  (org-define-keymap))


(provide 'org-extra)

;;; org-extra.el ends here
