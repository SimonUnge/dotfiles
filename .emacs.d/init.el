;;; init.el --- Simon's Emacs configuration -*- lexical-binding: t -*-
;;; Commentary:
;; A modular configuration that uses use-package, with settings grouped
;; into the files under lisp/.
;;
;;; Code:

(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

;; Custom writes machine-local state (package-selected-packages and the
;; like) to a gitignored file instead of here.
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file t)

(require 'init-packages)  ;; Must be loaded first to set up use-package
(require 'init-env)
(require 'init-ui)
(require 'init-editing)
(require 'init-git)
(require 'init-erlang)
(require 'init-scala)
(require 'init-org)
(require 'init-search)
(require 'init-claude)

(provide 'init)
;;; init.el ends here
