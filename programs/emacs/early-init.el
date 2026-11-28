;;; -*- lexical-binding: t -*-

;; UI
(menu-bar-mode -1)
(tool-bar-mode -1)
(scroll-bar-mode -1)
(setq frame-inhibit-implied-resize t)

;; Startup speed: no file name handlers and no garbage collection while
;; loading, both restored once init is done.
(defvar st/file-name-handler-alist-original file-name-handler-alist)
(setq file-name-handler-alist nil)
(setq gc-cons-threshold 402653184
      gc-cons-percentage 0.6)
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq file-name-handler-alist
                  (delete-dups (append file-name-handler-alist
                                       st/file-name-handler-alist-original)))
            (setq gc-cons-threshold (* 16 1024 1024)
                  gc-cons-percentage 0.1)))
