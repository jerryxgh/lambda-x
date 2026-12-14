;;; lambda-scheme.el --- scheme - a member of the Lisp family of languages -*- lexical-binding: t -*-
;; Time-stamp: <2015-03-02 17:17:06 Jerry Xu>

;;; Commentary:
;; Scheme settings.

;;; Code:

(require 'lambda-package)

(use-package geiser
  :defer t
  :init
  (setq scheme-program-name "csi -:c"))

(provide 'lambda-scheme)

;;; lambda-scheme.el ends here
