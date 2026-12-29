;;; mc.el --- mc.el -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(with-eval-after-load 'multiple-cursors-core
  (setq mc/cmds-to-run-once
        (delq 'c-electric-semi&comma mc/cmds-to-run-once))

  (add-to-list 'mc/cmds-to-run-for-all
               'c-electric-semi&comma))

(defun mc/copy-all-regions ()
  "Copy all multiple-cursor regions into one `kill-ring' entry."
  (interactive)
  (kill-new (string-join (mc/region-strings) "\n"))
  (mc/remove-fake-cursors))

;; (defun mc/copy-all-regions ()
;;   "Copy all multiple-cursor regions into one kill-ring entry."
;;   (interactive)
;;   (let ((text (string-join (mc/region-strings) "\n")))
;;     (mc/keyboard-quit)
;;     (kill-new text)))


(defun copy-region-custom()
  (interactive)
  (if (require 'multiple-cursors nil t)
    (if (> (mc/num-cursors) 1)
        (mc/copy-all-regions)
      (call-interactively #'kill-ring-save))
  (call-interactively #'kill-ring-save)))

(global-set-key (kbd "C-M-]") #'mc/mark-all-like-this)
(global-set-key (kbd "C-{")   #'mc/mark-all-in-region)
(global-set-key (kbd "C-}")   #'mc/mark-next-like-this)
(global-set-key (kbd "M-w")   #'copy-region-custom)

(provide 'mc)

;;; mc.el ends here
