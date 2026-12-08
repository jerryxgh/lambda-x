;;; lambda-dired-subtree.el ---  -*- lexical-binding: t -*-

;; Time-stamp: <2025-02-17 15:09:17 Guanghui Xu>

;;; Commentary:
;; Configuration for dired-subtree.

;;; Code:

(require 'lambda-evil)

(defun lambda-dired-subtree-show-icons ()
  "Show Treemacs icons beside filenames in the newly inserted subtree."
  (when (and (display-graphic-p) (bound-and-true-p treemacs-icons-dired-mode))
    (save-excursion
      (save-restriction
        (dired-subtree-narrow)
        (goto-char (point-min))
        (while (not (eobp))
          (when-let* ((file (dired-get-filename nil t))
                      ((dired-move-to-filename)))
            (let ((overlay (make-overlay (point) (1+ (point)))))
              (overlay-put overlay 'evaporate t)
              (overlay-put overlay 'before-string
                           (if (file-directory-p file)
                               (treemacs-icon-for-dir file 'closed)
                             (treemacs-icon-for-file file)))))
          (forward-line 1))))))

(use-package dired-subtree
  :ensure t
  ;; Install Evil overrides before terminal TAB can invoke `evil-jump-forward'.
  :demand t
  :bind (:map dired-mode-map
              ("<tab>" . dired-subtree-cycle)
              ("TAB" . dired-subtree-cycle))
  :config
  (add-hook 'dired-subtree-after-insert-hook #'lambda-dired-subtree-show-icons 90)
  ;; Override Evil Collection's higher-priority subtree toggle binding.
  (evil-define-key 'normal dired-mode-map
    (kbd "<tab>") #'dired-subtree-cycle
    (kbd "TAB") #'dired-subtree-cycle))

(provide 'lambda-dired-subtree)

;;; lambda-dired-subtree.el ends here
