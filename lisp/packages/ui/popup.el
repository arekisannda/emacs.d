;;; ui/popup.el -*- lexical-binding: t; -*-

(require 'util-windows)

(use-package transient
  :custom
  (transient-show-popup t)
  (transient-display-buffer-action
   '(display-buffer-in-side-window
     (side . bottom)
     (dedicated . t)
     (inhibit-same-window . t)))
  (transient-mode-line-format nil)
  (transient-force-fixed-pitch t))

(use-package casual)

(use-package posframe
  :custom
  (posframe-inhibit-double-buffering t)
  (posframe-mouse-banish-function #'posframe-mouse-banish-simple)
  :config
  (defun +frame-force-paint (&optional frame)
    (let ((f (or frame (selected-frame))))
      (when (frame-parent f)
        (run-with-timer
         0 nil
         (lambda (target)
           (when (and (frame-live-p target)
                      (frame-visible-p target))
             (force-window-update target)
             (redraw-frame target)))
         f))))

  (advice-add 'make-frame-visible :after #'+frame-force-paint)

  (defun +posframe-show-refresh (buffer &rest _)
    (posframe-refresh buffer))

  (advice-add #'posframe-show :after #'+posframe-show-refresh)

  (defun +posframe-theme-refresh (&rest _)
    (posframe-delete-all))

  (add-hook 'enable-theme-functions #'+posframe-theme-refresh)

  (defun +posframe--make-frame-invisible (frame)
    "`make-frame-invisible' replacement to hide FRAME safely."
    (when (and (frame-live-p frame)
               (frame-visible-p frame))
      (make-frame-invisible frame)))

  (advice-add #'posframe--make-frame-invisible :override #'+posframe--make-frame-invisible))

(use-package which-key
  :custom
  (which-key-idle-delay 0.5)
  (which-key-dont-use-unicode t)
  (which-key-popup-type 'side-window)
  (which-key-sort-order 'which-key-description-order)
  (which-key-show-prefix 'echo)
  (which-key-side-window-slot 0)
  (which-key-side-window-location 'bottom)
  (which-key-max-display-columns nil)
  (which-key-side-window-max-width 0)
  (which-key-min-column-description-width 30)
  (which-key-preserve-window-configuration t)
  ;; (which-key-custom-hide-popup-function
  ;;  (lambda ()
  ;;    (when (buffer-live-p which-key--buffer)
  ;;      ;; in case which-key buffer was shown in an existing window, `quit-window'
  ;;      ;; will re-show the previous buffer, instead of closing the window
  ;;      (quit-windows-on which-key--buffer)
  ;;      (when (and which-key-preserve-window-configuration
  ;;                 which-key--saved-window-configuration)
  ;;        (set-window-configuration which-key--saved-window-configuration)
  ;;        (setq which-key--saved-window-configuration nil)))))

  ;; (which-key-custom-show-popup-function #'+which-key--show-buffer-root-window)

  ;; (which-key-custom-popup-max-dimensions-function
  ;;  (lambda (&optional _)
  ;;    (cons 30 (let ((edges (window-edges (frame-root-window))))
  ;;               (- (nth 2 edges) (nth 0 edges)))
  ;;          )))
  :config
  (defun which-key--show-buffer-side-window-override (act-popup-dim)
    "Show which-key buffer when popup type is side-window.
Always shown in the parent frame when a sub frame is selected."
    (let ((target (util/windows-sub-frame-parent-window)))
      ;; Save the parent frame's configuration while the sub frame is
      ;; still selected, so restoring it re-selects the sub frame.
      (when (and which-key-preserve-window-configuration
                 (not which-key--saved-window-configuration))
        (setq which-key--saved-window-configuration
              (current-window-configuration (window-frame target))))
      (with-selected-window target
        (let* ((height (car act-popup-dim))
               (width (cdr act-popup-dim))
               (alist `((window-width  . util/windows-popup-fit-window-to-buffer)
                        (window-height . util/windows-popup-fit-window-to-buffer)
                        (side          . ,which-key-side-window-location)
                        (slot          . ,which-key-side-window-slot)))
               window)
          (which-key--debug-message "Allow imprecise fit: %s
Display window alist: %s"
                                    which-key-allow-imprecise-window-fit
                                    alist)
          ;; Previously used `display-buffer-in-major-side-window' here, but
          ;; apparently that is meant to be an internal function. See emacs bug #24828
          ;; and advice given there.
          (setq window
                (cond
                 ((eq which-key--multiple-locations t)
                  ;; possibly want to switch sides in this case so we can't reuse the window
                  (delete-windows-on which-key--buffer)
                  (display-buffer-in-side-window which-key--buffer alist))
                 ((get-buffer-window which-key--buffer)
                  (display-buffer-reuse-window which-key--buffer alist))
                 (t
                  (display-buffer-in-side-window which-key--buffer alist))
                 ))

          (window-preserve-size window nil t)
          (emacs-alt-face-setup window which-key--buffer)
          ))))

  (defun +which-key--side-window-max-dimensions-parent (fn &rest args)
    "Compute which-key side-window dimensions against the parent frame."
    (with-selected-frame (window-frame (util/windows-sub-frame-parent-window))
      (apply fn args)))

  (advice-add #'which-key--side-window-max-dimensions :around
              #'+which-key--side-window-max-dimensions-parent)

  (advice-add #'which-key--show-buffer-side-window :override #'which-key--show-buffer-side-window-override)

  (defun +which-key--show-buffer-root-window (&optional _)
    (when (and which-key-preserve-window-configuration
               (not which-key--saved-window-configuration))
      (setq which-key--saved-window-configuration (current-window-configuration)))
    (let* ((alist `((window-width  . #'util/windows-popup-fit-window-to-buffer)
                    (window-height . #'util/windows-popup-fit-window-to-buffer)
                    (window-popup  . bottom)
                    (dedicated     . t)))
           window)

      (emacs-alt-face-setup window which-key--buffer)
      (+mode-line-setup window which-key--buffer)

      (cond
       ((eq which-key--multiple-locations t)
        (delete-windows-on which-key--buffer)
        (setq window (split-window (frame-root-window nil) nil nil))
        (window--display-buffer which-key--buffer window 'window alist)
        (util/windows-popup-fit-window-to-buffer window)
        )
       ((get-buffer-window which-key--buffer)
        (setq window (display-buffer-reuse-window which-key--buffer alist)))
       (t
        (setq window (split-window (frame-root-window nil) nil nil))
        (window--display-buffer which-key--buffer window 'window alist)
        (util/windows-popup-fit-window-to-buffer window)
        ))
      (set-window-parameter window 'window-popup 'bottom)
      ))
  :hook
  (after-init . which-key-mode))
