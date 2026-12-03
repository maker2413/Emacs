;; early-init.el --- Early initialization -*- lexical-binding: t -*-

;; Set frame parameters before GUI is initialized (fixes GNOME Wayland launcher issue)
;; Only apply on GNOME to avoid affecting other systems
(when (and (getenv "XDG_CURRENT_DESKTOP")
           (string-match-p "GNOME" (getenv "XDG_CURRENT_DESKTOP")))
  (add-to-list 'default-frame-alist '(fullscreen . maximized))
  (if (display-graphic-p)
      (scroll-bar-mode -1))
  (tool-bar-mode -1)
  (tooltip-mode -1)
  (require 'fringe)
  (set-fringe-mode 10)
  (menu-bar-mode -1))

(setq gc-cons-threshold (* 100 1024 1024))
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 16 1024 1024))))

(when (featurep 'native-compile)
  ;; Silence background native-comp warnings from third-party packages
  (setq native-comp-async-report-warnings-errors 'silent))

(setq site-run-file nil)
(setq inhibit-default-init t)

(add-to-list 'warning-suppress-types '(files))
