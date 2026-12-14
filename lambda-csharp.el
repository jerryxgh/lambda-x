;;; lambda-csharp.el --- csharp editing -*- lexical-binding: t -*-

;; Copyright (C) 2017 Guanghui Xu
;;
;; Author: Guanghui Xu gh_xu@qq.com

;; This file is not part of GNU Emacs.

;;; Commentary:

;;

;; Put this file into your load-path and the following into your ~/.emacs:
;;   (require 'lambda-csharp)

;;; Change Log:

;; Version $(3) 2017-04-01 GuanghuiXu
;;   - Initial release

;;; Code:

(require 'lambda-core)

(use-package csharp-mode
  :ensure nil
  :mode ("\\.cs\\'" . csharp-mode))

(provide 'lambda-csharp)

;;; lambda-csharp.el ends here
