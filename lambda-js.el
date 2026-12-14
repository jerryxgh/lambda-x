;;; lambda-js.el --- JavaScript -*- lexical-binding: t -*-

;;; Commentary:

;;; Code:

(require 'lambda-core)

(use-package rjsx-mode
  :mode ("components/.*\\.js\\'" . rjsx-mode))

(use-package add-node-modules-path
  :commands add-node-modules-path)

(defun lambda-js-setup-rjsx ()
  "Look for Tern after adding project-local Node executables."
  (add-node-modules-path)
  (when (executable-find "tern")
    (tern-mode 1)))

(use-package tern
  :commands tern-mode
  :hook (rjsx-mode . lambda-js-setup-rjsx)
  :init
  (when-let* ((tern-executable (executable-find "tern")))
    (setq tern-command (list tern-executable))))

(use-package nodejs-repl
  :commands nodejs-repl)

(use-package yarn-mode
  :mode ("yarn\\.lock\\'" . yarn-mode))

(provide 'lambda-js)

;;; lambda-js.el ends here
