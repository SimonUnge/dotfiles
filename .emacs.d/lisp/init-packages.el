;;; init-packages.el --- Package management setup -*- lexical-binding: t -*-
;;; Commentary:
;; Sets up package.el and use-package
;;
;;; Code:

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(package-initialize)

;; Log async native-compile warnings to *Warnings* without popping it up
(setq native-comp-async-report-warnings-errors 'silent)

(require 'use-package)
(setq use-package-always-ensure t)

(provide 'init-packages)
;;; init-packages.el ends here
