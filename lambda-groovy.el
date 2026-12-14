;;; lambda-groovy.el --- Groovy -*- lexical-binding: t -*-

;;; Commentary:

;;; Code:

(require 'lambda-core)
(require 'lambda-cc)

(use-package groovy-mode
  :defer t)

(use-package groovy-imports
  :after groovy-mode
  :bind (:map groovy-mode-map
              ("M-I" . groovy-imports-add-import)))

(provide 'lambda-groovy)

;;; lambda-groovy.el ends here
