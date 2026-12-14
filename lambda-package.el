;;; lambda-package.el --- Packages about settings -*- lexical-binding: t -*-

;; Copyright (C) 2022 Guanghui Xu
;;
;; Author: Guanghui Xu gh_xu@qq.com
;; Maintainer: Guanghui Xu gh_xu@qq.com
;; Created: 2022-09-18
;; Version: 0.1
;; Keywords: extensions
;; Homepage: https://github.com/jerryxgh/lambda-x
;; Package-Version: 0.1
;; Package-Requires: ((emacs "30.1"))
;;

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Package management.

;; Put this file into your load-path and the following into your ~/.emacs:
;;   (require 'lambda-package)

;;; Code:

(require 'package)
(require 'seq)

(defconst lambda-package-direcotry (file-name-directory
                              (or load-file-name (buffer-file-name)))
  "Root directory of lambda-x.")

(add-to-list 'package-archives
            '("melpa" . "https://melpa.org/packages/"))
(add-to-list 'package-archives
            '("melpa-stable" . "https://stable.melpa.org/packages/"))
(add-to-list 'package-archives
             '("cselpa" . "https://elpa.thecybershadow.net/packages/"))
(setq package-archive-priorities
      '(("melpa-stable" . 50)
        ("melpa" . 50)
        ("gnu" . 50)
        ("cselpa" . 50)
        ("nongnu" . 0)))

;; Normal startup activates packages before init.el; -Q/manual loading does not.
(unless package-activated-list
  (package-initialize))

(require 'use-package)
(require 'use-package-ensure)
(setq use-package-always-ensure t)

(defun lambda-package-selected ()
  "Return package.el selections, including version-controlled packages."
  (seq-union package-selected-packages
             (mapcar #'car (bound-and-true-p package-vc-selected-packages))))

(defun lambda-package-show-list (packages)
  "Display PACKAGES without showing the entire archive for an empty list."
  (if packages
      (package-show-package-list packages)
    (message "No matching packages")))

(defun lambda-package-list-packages ()
  "Browse packages explicitly selected in package.el."
  (interactive)
  (lambda-package-show-list (lambda-package-selected)))

(defun lambda-package-list-auto-packages ()
  "Browse active dependencies of selected packages."
  (interactive)
  (let ((selected (lambda-package-selected)))
    (lambda-package-show-list
     (seq-difference
      (seq-intersection package-activated-list (lambda-package-dependencies selected))
      selected))))

(defun lambda-package-dependencies (packages)
  "Return PACKAGES and their transitive dependencies, visiting each name once."
  (let ((pending packages)
        (seen (make-hash-table :test #'eq))
        used)
    (while pending
      (let* ((item (pop pending))
             (name (if (package-desc-p item) (package-desc-name item) item)))
        (unless (or (null name) (gethash name seen))
          (puthash name t seen)
          ;; An installed package can override a built-in version.
          (let ((desc (if (package-desc-p item) item
                        (cadr (assq name package-alist)))))
            (when (or desc (not (package-built-in-p name)))
              (push name used))
            (when desc
              (dolist (req (package-desc-reqs desc))
                (push (car req) pending)))))))
    (nreverse used)))

(defun lambda-package-get-used-pkgs ()
  "Return explicitly selected packages and their dependencies."
  (lambda-package-dependencies (lambda-package-selected)))

(defun lambda-package-get-pkg-with-reqs (package)
  "Return PACKAGE and its transitive dependencies."
  (lambda-package-dependencies (list package)))

(defun lambda-package-list-unused-packages ()
  "Browse active packages outside the selected dependency tree."
  (interactive)
  (lambda-package-show-list
   (seq-difference package-activated-list (lambda-package-get-used-pkgs))))

(use-package compat
  :ensure t)

(provide 'lambda-package)

;;; lambda-package.el ends here
