;;; emacs/base.el -*- lexical-binding: t; -*-

(use-package no-littering :demand t
  :config
  (no-littering-theme-backups))

(use-package aio :defer t)

(use-package diminish :defer t)

(use-package general :demand t)

(use-package hydra :defer t)

(use-package compat :defer t)

(use-package persist :defer t)

(use-package impatient-mode :defer t)

(use-package fringe-helper :demand t)

(use-package pulse
  :custom
  (pulse-delay 0.02)
  (pulse-iterations 10)
  (pulse-face-duration 0.02)
  :config
  (defun +emacs--pulse-in-window (beg end &optional face)
    "Pulse BEG..END in the selected window only."
    (let ((ov (make-overlay beg end)))
      (overlay-put ov 'window (selected-window))
      (overlay-put ov 'pulse-delete t)
      (pulse-momentary-highlight-overlay ov (or face 'highlight))))

  (defun +emacs-pulse-line (&rest _)
    "Pulse the current line in the selected window only."
    (interactive)
    (+emacs--pulse-in-window (line-beginning-position)
                             (line-beginning-position 2)))

  (defun +emacs-pulse-window (&rest _)
    "Pulse the visible part of the selected window only."
    (interactive)
    (when (seq-some (lambda (f) (eq (frame-focus-state f) t)) (frame-list))
      (+emacs--pulse-in-window (point-min) (point-max))))

  (advice-add #'bookmark-jump :after #'+emacs-pulse-line))

(defun emacs-copy-buffer-file-name ()
  (interactive)
  (if-let* ((buffer-file-name buffer-file-name))
      (kill-new buffer-file-name)
    (user-error "Buffer is not a file.")))
