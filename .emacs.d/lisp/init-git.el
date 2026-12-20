;;; init-git.el --- Git configuration -*- lexical-binding: t -*-
;;; Commentary:
;; Magit, with word-level highlighting inside every diff hunk
;;
;;; Code:

(use-package magit
  :bind ("C-x g" . magit-status)
  :custom
  (magit-diff-refine-hunk 'all))

(use-package git-link
  :commands git-link)

(provide 'init-git)
;;; init-git.el ends here
