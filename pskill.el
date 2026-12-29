;;; pskill.el --- pskill.el -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(defun pskill ()
  "Search and kill process."
  (interactive)
  (setq max-mini-window-height 1.0)
  (setq resize-mini-windows t)
  (let* ((processes
          (process-lines "ps" "-eo" "pid,args"))
         (selected
          (completing-read "Kill process: " processes nil t))
         (pid (car (split-string selected)))
         (confirmed
          (yes-or-no-p (format "Kill PID %s?" pid))))
    (when confirmed
      (call-process "kill" nil nil nil "-9" pid)))
  (kill-emacs))

(defun pskill-load-dependencies ()
  "Load pskill dependencies.
Since 'EMACS' may load with -Q, it requires to load essential features only."
  (unless (and (default-boundp 'emacs-load-source)
               (eq (default-value 'emacs-load-source) 'emacs))
    (setq gc-cons-threshold most-positive-fixnum read-process-output-max (* 1024 1024))
    (add-hook 'after-init-hook
              #'(lambda ()
                  (setq gc-cons-threshold 800000 read-process-output-max 65536)))
    (fido-vertical-mode)))

(pskill-load-dependencies)

(provide 'pskill)

;;; pskill.el ends here
