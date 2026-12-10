;;; -*- lexical-binding: t; coding: utf-8 -*-
;;; Native Emacs: startup performance, and keeping generated files out.

(defvar my/--file-name-handler-alist file-name-handler-alist)
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 1.0
      file-name-handler-alist nil
      inhibit-compacting-font-caches t
      package-enable-at-startup nil
      package-quickstart t
      native-comp-async-report-warnings-errors 'silent
      warning-minimum-level :error
      frame-resize-pixelwise t
      read-process-output-max (* 1024 1024))

;; modifyOtherKeys only: the selection queries wait for an answer that
;; some terminals never send.
(setq xterm-extra-capabilities '(modifyOtherKeys)
      inhibit-default-init t)

;;; --- GUI chrome ------------------------------------------------------
;; No menu bar, no tool bar.  Set here so the first GUI frame never shows
;; them even for a moment.
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)

;; Same family and size as the terminal: ~/.Xresources has
;; XTerm*faceName: Monospace:style=Bold and XTerm*faceSize: 9.
(add-to-list 'default-frame-alist '(font . "Monospace-9"))

;;; --- generated files live in ~/.cache/emacs --------------------------
;; So ~/.emacs.d holds nothing but the configuration itself.
(defvar my/cache-dir
  (expand-file-name "emacs/" (or (getenv "XDG_CACHE_HOME") "~/.cache/")))

(when (or (file-directory-p my/cache-dir)
          (progn (ignore-errors (make-directory my/cache-dir t))
                 (file-directory-p my/cache-dir)))
  (setq package-quickstart-file
        (expand-file-name "package-quickstart.el" my/cache-dir))
  (when (fboundp 'startup-redirect-eln-cache)
    (startup-redirect-eln-cache (expand-file-name "eln-cache/" my/cache-dir)))
  ;; The crash-recovery list Emacs rewrites at every exit.
  (let ((dir (expand-file-name "auto-save-list/" my/cache-dir)))
    (when (or (file-directory-p dir)
              (progn (ignore-errors (make-directory dir t))
                     (file-directory-p dir)))
      (setq auto-save-list-file-prefix (expand-file-name ".saves-" dir)))))

(defun my/early-restore-runtime ()
  "Restore GC settings and file-name handlers after startup."
  (setq gc-cons-threshold (* 128 1024 1024)
        gc-cons-percentage 0.2)
  (when (boundp 'my/--file-name-handler-alist)
    (setq file-name-handler-alist my/--file-name-handler-alist)))
(add-hook 'emacs-startup-hook #'my/early-restore-runtime)
