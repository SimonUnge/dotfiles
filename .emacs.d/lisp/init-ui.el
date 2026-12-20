;;; init-ui.el --- UI configuration -*- lexical-binding: t -*-
;;; Commentary:
;; Visual settings, minibuffer completion and in-buffer completion
;;
;;; Code:

(show-paren-mode t)
(electric-indent-mode -1)
(setq Man-notify-method 'pushy)

;; Minibuffer completion
(use-package vertico
  :init (vertico-mode))

(use-package orderless
  :custom
  (completion-styles '(orderless basic)))

(use-package marginalia
  :init (marginalia-mode))

;; Remember minibuffer history across restarts, which vertico sorts by
(use-package savehist
  :ensure nil
  :init (savehist-mode))

(use-package consult
  :bind (("C-x b"   . consult-buffer)
         ("M-y"     . consult-yank-pop)
         ("M-g g"   . consult-goto-line)
         ("M-g i"   . consult-imenu)
         ("M-s r"   . consult-ripgrep)
         ("M-s l"   . consult-line)))

;; In-buffer completion popup, fed by eglot through completion-at-point.
;; Emacs 31 has child frames in a TTY, so corfu needs no terminal shim.
(use-package corfu
  :custom
  (corfu-auto t)
  :init (global-corfu-mode))

;; Whitespace visualization, limited to buffers that hold source text
(use-package whitespace
  :ensure nil
  :custom
  (whitespace-style '(face empty tabs lines-tail trailing))
  (whitespace-line-column 120)
  (whitespace-global-modes '(prog-mode org-mode))
  :config
  (global-whitespace-mode t))

(global-set-key (kbd "<f8>") 'execute-extended-command)

;; OSC 52 clipboard: kills reach the system clipboard through tmux,
;; locally and over ssh
(use-package clipetty
  :hook (after-init . global-clipetty-mode))

(with-eval-after-load "org-tree-slide"
  (define-key org-tree-slide-mode-map (kbd "<f9>") 'org-tree-slide-move-previous-tree)
  (define-key org-tree-slide-mode-map (kbd "<f10>") 'org-tree-slide-move-next-tree))

(provide 'init-ui)
;;; init-ui.el ends here
