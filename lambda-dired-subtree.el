;;; lambda-dired-subtree.el ---  -*- lexical-binding: t -*-

;; Time-stamp: <2025-02-17 15:09:17 Guanghui Xu>

;;; Commentary:
;; Configuration for dired-subtree.

;;; Code:

(require 'lambda-evil)

(defun lambda-dired-subtree-set-directory-icon (state)
  "Show the Treemacs icon for STATE and return its column before indentation."
  (when (and (display-graphic-p) (bound-and-true-p treemacs-icons-dired-mode))
    (save-excursion
      (when-let* ((dir (dired-get-filename nil t))
                  ((dired-move-to-filename))
                  (icon (treemacs-icon-for-dir dir state)))
        (if-let* ((overlay (seq-find (lambda (ov) (overlay-get ov 'lambda-dired-icon))
                                     (overlays-at (point)))))
            (let ((padding (overlay-get overlay 'lambda-dired-icon-padding)))
              (overlay-put overlay 'before-string (concat padding icon))
              (+ (current-column) (length padding)))
          ;; Top-level icons are propertized text inserted before the filename.
          (let* ((other (treemacs-icon-for-dir dir (if (eq state 'open) 'closed 'open)))
                 (start (- (point) (length other))))
            (when (and (>= start (line-beginning-position))
                       (string= other (buffer-substring-no-properties start (point))))
              (with-silent-modifications
                (delete-region start (point))
                (prog1 (current-column)
                  (insert icon))))))))))

(defun lambda-dired-subtree-close-icon ()
  "Restore the closed icon on the directory row after removing its subtree."
  (lambda-dired-subtree-set-directory-icon 'closed))

(defun lambda-dired-subtree-show-icons ()
  "Show Treemacs icons beside filenames in the newly inserted subtree."
  (when (and (display-graphic-p) (bound-and-true-p treemacs-icons-dired-mode))
    (let ((parent-column (save-excursion
                           (dired-subtree-up)
                           (lambda-dired-subtree-set-directory-icon 'open))))
      (save-excursion
        (save-restriction
          (dired-subtree-narrow)
          (goto-char (point-min))
          (while (not (eobp))
            (when-let* ((file (dired-get-filename nil t))
                        ((dired-move-to-filename)))
              ;; ls computes column widths separately for each listing.
              (let* ((column (current-column))
                     (padding (propertize
                               (make-string (max 0 (- (or parent-column column) column)) ?\s)
                               'invisible 'dired-hide-details-detail))
                     (icon (if (file-directory-p file)
                               (treemacs-icon-for-dir file 'closed)
                             (treemacs-icon-for-file file)))
                     (overlay (make-overlay (point) (1+ (point)))))
                (overlay-put overlay 'lambda-dired-icon t)
                (overlay-put overlay 'lambda-dired-icon-padding padding)
                (overlay-put overlay 'evaporate t)
                (overlay-put overlay 'before-string (concat padding icon))))
            (forward-line 1)))))))

(use-package dired-subtree
  :ensure t
  ;; Install Evil overrides before terminal TAB can invoke `evil-jump-forward'.
  :demand t
  :bind (:map dired-mode-map
              ("<tab>" . dired-subtree-cycle)
              ("TAB" . dired-subtree-cycle))
  :config
  (add-hook 'dired-subtree-after-insert-hook #'lambda-dired-subtree-show-icons 90)
  (add-hook 'dired-subtree-after-remove-hook #'lambda-dired-subtree-close-icon)
  ;; Override Evil Collection's higher-priority subtree toggle binding.
  (evil-define-key 'normal dired-mode-map
    (kbd "<tab>") #'dired-subtree-cycle
    (kbd "TAB") #'dired-subtree-cycle))

(provide 'lambda-dired-subtree)

;;; lambda-dired-subtree.el ends here
