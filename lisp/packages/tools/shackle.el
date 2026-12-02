;;; tools/shackle.el -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'util-strings)
(require 'util-windows)
(require 'util-helpers)

(defun +shackle-get-dimensions (side)
  (let ((min-width (or (and (eq side 'left) util/windows-min-left-width)
                       (and (eq side 'right) util/windows-min-right-width)))
        (max-width (or (and (eq side 'left) util/windows-min-left-width)
                       (and (eq side 'right) util/windows-max-width)))
        (min-height util/windows-min-bottom-height)
        (avail-width (let ((edges (window-edges (frame-root-window))))
                       (- (nth 2 edges) (nth 0 edges) util/windows-min-left-width))))
    `((window-width . ,(and (cl-find side '(left right))
                            (min max-width
                                 (max min-width
                                      (/ avail-width (/ (frame-width) util/windows-max-width))))))
      (window-height . ,(and (cl-find side '(bottom top)) min-height))
      )))

(defun +shackle-switch-function (buffer-or-name action-list)
  "Return action from ACTION-LIST for BUFFER-OR-NAME."
  (cl-loop for (condition . plist) in action-list
           when (shackle--match buffer-or-name condition plist)
           return plist
           finally return nil))

(defcustom shackle-disable-list nil
  "List of conditions to be disabled by `shackle'."
  :type '(choice :tag "Condition"
                 (symbol :tag "Major mode")
                 (string :tag "Buffer name")
                 (repeat (choice
                          (symbol :tag "Major mode")
                          (string :tag "Buffer name")))
                 (list :tag "Custom function"
                       (const :tag "Custom" :custom) function)))


(defun +shackle-display-side-bottom-preset-size-0 ()
  `( :custom util/windows-display-buffer-in-side-window
     :side bottom
     :slot 0
     :flags (enable-alt-face disable-mode-line)
     :fixed nil
     :dedicated t))

(defun +shackle-display-side-bottom-preset-select-size-0 ()
  `(,@(+shackle-display-side-bottom-preset-size-0) :select t))

(defun +shackle-display-side-left-preset-size-0 ()
  `( :custom util/windows-display-buffer-in-side-window
     :side left
     :slot 0
     :size ,util/windows-min-left-width
     :fixed width))

(defun +shackle-display-side-left-preset-size-1 ()
  `( :custom util/windows-display-buffer-in-side-window
     :side left
     :slot 1
     :size ,util/windows-min-left-width
     :fixed width))

(defun +shackle-display-side-right-preset-0 ()
  `( :custom util/windows-display-buffer-in-side-window
     :side right
     :slot 0
     :flags (enable-alt-face)
     :fixed width))

(defun +shackle-display-right-select-preset-0 ()
  `(,@(+shackle-display-side-right-preset-0) :select t))

(defun +shackle-display-side-right-preset-1 ()
  `( :custom util/windows-display-buffer-in-side-window
     :side right
     :slot 1
     :flags (enable-alt-face)
     :fixed width))

(defun +shackle-display-side-right-select-preset-1 ()
  `(,@(+shackle-display-side-right-preset-1) :select t))

(defun +shackle-display-side-right-preset-2 ()
  `( :custom util/windows-display-buffer-in-side-window
     :side right
     :slot 2
     :flags (enable-alt-face)
     :fixed width))

(defun +shackle-display-side-right-select-preset-2 ()
  `(,@(+shackle-display-side-right-preset-2) :select t))

(defun +shackle-display-aux-preset ()
  `( :custom util/windows-display-buffer-in-aux-window
     :flags (enable-alt-face)
     :size 0.3))

(defun +shackle-display-popup-preset ()
  `( :custom util/windows-display-buffer-in-popup-window
     :size 0.3
     :fixed height))

(defun +shackle-display-popup-preset-select ()
  `(,@(+shackle-display-popup-preset) :select t))

(defun +shackle-display-in-popup-frame (buffer &optional alist plist)
  (windex-frame-display-buffer
   buffer
   `(,@alist
     (prefix . ,(format "[Emacs Tool] "))
     (width . 160)
     (height . 60)
     (init-buffer . ,buffer)
     (popup . t))
   ))

(use-package shackle :after windex
  :custom
  (util/windows-display-buffer-by-condition-switch-function #'+shackle-switch-function)
  (util/windows-max-width 100)
  (util/windows-min-bottom-height 20)
  (util/windows-max-bottom-height 30)
  (util/windows-min-left-width 54)
  (treemacs-width util/windows-min-left-width)
  (shackle-default-rule nil)

  (util/windows-sub-frame-allow-list
   '("^ widget-choose$"
     "^ \\*transient\\*$"))

  (shackle-disable-list
   `("^ \\*which-key\\*$"
     "^\\*Org Agenda .*\\*$"
     "^\\*Org Agenda\\*$"
     org-agenda-mode
     util/windows-temporary-buffer-name
     leetcode--problems-mode
     leetcode--problem-detail-mode))

  (shackle-rules
   `((("^\\*Capture\\*$"
       "^\\*Warnings\\*$"
       "^\\*Flymake log\\*$"
       "^\\*Activities (error): .*\\*$"
       "^\\*Org Links\\*$"
       "^\\*Org Preview.*\\*$"
       "^ \\*http.*\\*")
      :ignore t)

     (".*"
      :if (lambda (&rest _) (tty-type))
      :same t :select t)

     (("^ \\*Treemacs-Buffer-Tab.*"
       treemacs-mode)
      ,@(+shackle-display-side-left-preset-size-0)
      :dedicated t)

     (("^\\*Man.*\\*$"
       "^\\*WoMan.*\\*$"
       "^\\*eww\\*$"
       "^\\*w3m\\*$"
       "^\\*Claude.*\\*$"
       "^\\Claude.*\\$"

       agent-shell-mode
       ghostel-claude-mode
       rfc-mode
       w3m-mode
       eww-mode
       devdocs-mode
       Info-mode)
      :custom util/windows-display-buffer-by-condition
      :fallback (:same t :select t)
      :conditions
      (((".*")
        :if (lambda (window &rest _)
              (or (window-parameter window 'window-side)
                  (window-parameter window 'window-popup)))
        :mru t :select t :reuse t)

       ((".*")
        :if (lambda (window &rest _)
              (and (not (and (window-parameter window 'window-side)
                             (window-parameter window 'window-popup)))
                   (window-dedicated-p window)))
        :mru t :select t :reuse t)
       ))

     ((scad-preview-mode
       dashboard-mode
       pdf-view-mode)
      :same t :select t)

     (("^\\*excali .*\\*.*$"

       calc-mode
       magit-mode
       code-review-mode
       pr-review-mode
       forge-repository-list-mode
       excali-mode)
      :custom util/windows-display-buffer-by-condition
      :fallback
      (:action +shackle-display-in-popup-frame)
      :conditions
      (((".*")
        :if (lambda (window &rest _) (frame-parameter (selected-frame) 'popup))
        :mru t :select t :reuse t)

       (("^\\*excali .*\\*.*$"

         calc-mode
         magit-mode
         code-review-mode
         pr-review-mode
         forge-repository-list-mode
         excali-mode)
        :mru t :select t :reuse t)
       ))

     (("^\\*eldoc.*\\*$"
       "^ \\*eglot doc\\*$"
       "^\\*yasnippet-capf-doc\\*$"
       "^\\*corfu doc.*\\*$"
       "^\\*org-roam\\*$"
       "^\\*Shortdoc.*\\*$"
       "^\\*diff-hl-show-hunk-buffer\\*"

       helpful-mode
       org-roam-mode
       evil-list-view-mode)
      ,@(+shackle-display-aux-preset))

     (("^\\*notes .*\\*$"
       "^\\*Code Review Comment\\*$"
       "^COMMIT_EDITMSG$"
       "^\\*om-dash-edit\\*$"
       "^\\*Dictionary\\*.*$"
       "\\*Gnuplot Trail\\*"
       "\\*Gnuplot Commands\\*"
       "^\\*Org Preview.*\\*$"
       "^\\*Org Src.*\\*$"

       google-translate-mode
       calc-trail-mode
       dictionary-mode
       pr-review-input-mode
       forge-post-mode
       code-review-comment-mode
       flymake-diagnostics-buffer-mode)
      ,@(+shackle-display-aux-preset)
      :select t)

     ((dape-info-watch-mode
       dape-info-scope-mode)
      ,@(+shackle-display-right-select-preset-0)
      :dedicated t
      :size +shackle-get-dimensions)

     ((dape-info-stack-mode
       dape-info-modules-mode
       dape-info-sources-mode)
      ,@(+shackle-display-side-right-preset-1)
      :dedicated t
      :size +shackle-get-dimensions)

     ((dape-info-breakpoints-mode
       dape-info-threads-mode)
      ,@(+shackle-display-side-left-preset-size-1)
      :dedicated t
      :size +shackle-get-dimensions)

     (("^\\*Shell Command Output\\*$"
       "^\\*detached-session-info\\*$"
       messages-buffer-mode
       detached-log-mode
       shell-command-mode
       compilation-mode)
      ,@(+shackle-display-popup-preset))

     (("^\\*Error\\*$"
       "^\\*Dired log\\*$"
       "^\\*latex-scratch\\*$"
       "^\\*org-scratch\\*$"
       "^\\*remark-notes\\*$"
       "^\\*\\(.*-\\)?eshell\\*$"
       "^ \\*.* stderr\\*$"
       "^\\*.* events\\*$"
       "^\\*detached-list\\*$"
       "^\\*envrc\\*$"
       "^\\*ChatGPT.*\\*$"
       "^\\*Diff\\*$"
       "^\\*scratch\\*$"
       "^\\*shell\\*$"
       "^\\*Ibuffer\\*$"
       "^\\*Nix-REPL\\*$"
       "^\\*leetcode-result-.*\\*$"
       "^\\*leetcode-testcase-.*\\*$"
       "^\\*Bookmark List\\*$"
       "^\\*Activities\\*$"
       "^\\*Org Preview LaTex Output\\*$"
       bookmark-menu-mode
       dape-repl-mode
       ibuffer-mode
       git-rebase-mode
       detached-list-mode
       ert-results-mode
       dired-mode
       eshell-mode
       comint-mode
       grep-mode
       log4e-mode
       occur-mode
       xref--xref-buffer-mode
       flymake-project-diagnostics-mode
       lisp-interaction-mode
       term-mode
       vterm-mode
       ghostel-mode
       embark-collect-mode
       tabulated-list-mode)
      ,@(+shackle-display-popup-preset-select))


     (("^\\*diff-hl\\*"
       "^\\*diff-hl-revert\\*"
       "^\\*diff-hl-show-hunk-diff-buffer\\*"
       "^\\*Deletions\\*$"
       "^ widget-choose$"
       "^\\*Ibuffer confirmation\\*"
       "^\\*Local Variables\\*$"
       "^\\*Completions\\*$"
       "^\\*Backtrace\\*$"
       "^\\*Org .*\\*$"
       "^\\*Command Line\\*$"
       "^\\*trace-output\\*$"
       "^ \\*Agenda Commands\\*$"
       "^\\*Edit Formulas\\*"
       "^\\*Select Link\\*$"
       "^ \\*CDLaTeX Help\\*"
       "^\\*Org Select\\*$"
       "\\*Multiple Choice Help\\*"
       "^\\*Choices\\*$"

       calendar-mode
       evil-command-window-mode
       backtrace-mode)
      ,@(+shackle-display-side-bottom-preset-select-size-0))

     (("^ \\*transient\\*$")
      ,@(+shackle-display-side-bottom-preset-size-0))

     ;;; base mode fallback
     (("^\\*Customize Apropos\\*$"
       "^\\*Customize .*\\*$"
       "^\\*Customize.*\\*$"

       help-mode
       Custom-mode
       special-mode)
      :flags (enable-alt-face)
      :width (lambda (total)
               (min total
                    (alist-get 'window-width (+shackle-get-dimensions 'right))))
      :border-color ,(doom-color 'vertical-bar)
      :position posframe-poshandler-frame-top-right-corner
      :custom util/windows-display-buffer-in-sub-frame
      :size +shackle-get-dimensions)

     ((org-mode)
      :if (lambda (_ buffer)
            (or (org-agenda-file-p (buffer-file-name buffer))
                (org-agenda-file-p (buffer-file-name (buffer-base-buffer buffer)))
                ))
      :custom util/windows-display-buffer-by-condition
      :fallback (:same t :select t)
      :conditions
      (((org-agenda-mode)
        :if (lambda (&rest _) org-agenda-follow-mode)
        ,@(+shackle-display-aux-preset)
        :select t
        :action util/windows-display-buffer-in-aux-window)
       ))

     ((prog-mode
       text-mode
       conf-mode
       outline-mode
       fundamental-mode)
      :if (lambda (&rest _)
            (util/windows-aux-window-p (selected-window)))
      :custom util/windows-display-buffer-in-aux-source-window)

     ((".*")
      :if (lambda (_ buffer)
            (if-let* ((buf-name (buffer-file-name buffer)))
                (when (or (string-prefix-p "/tmp" buf-name)
                          (string-match-p ".*\/.claude\/.*" buf-name))
                  (with-current-buffer buffer
                    (add-hook 'kill-buffer-query-functions
                              (lambda ()
                                (when (and (buffer-file-name)
                                           (buffer-modified-p))
                                  (save-buffer))
                                t)
                              nil t))
                  t)
              ))
      :custom util/windows-display-buffer-in-popup-window
      ,@(+shackle-display-popup-preset-select))

     ((prog-mode
       text-mode
       conf-mode
       outline-mode
       fundamental-mode)
      :custom util/windows-display-buffer-by-condition
      :fallback (:same t :select t)
      :conditions
      (((org-agenda-mode)
        :if (lambda (&rest _) org-agenda-follow-mode)
        :action util/windows-display-buffer-in-popup-window
        ,@(+shackle-display-popup-preset-select))

       ((".*")
        :if (lambda (window &rest _)
              (or (window-parameter window 'window-side)
                  (window-parameter window 'window-popup)))
        :mru t :select t :reuse t)

       ((".*")
        :if (lambda (window &rest _)
              (and (not (and (window-parameter window 'window-side)
                             (window-parameter window 'window-popup)))
                   (window-dedicated-p window)))
        :mru t :select t :reuse t)

       ((prog-mode
         text-mode
         conf-mode
         outline-mode)
        :same t :select t)
       ))

     (("^\\*.*\\*$")
      ,@(+shackle-display-popup-preset-select))

     ))
  :config
  (util/dedup-add-to-list 'evil-motion-state-modes 'leetcode--problem-detail-mode)

  (defvar +shackle-ignore-checks nil)

  (defun +shackle-condition-ignore-check (orig-func &rest args)
    (let* ((buffer (get-buffer-create (nth 0 args)))
           (buffer-name (buffer-name buffer))
           (buffer-mode (buffer-local-value 'major-mode buffer)))
      (unless (or
               +shackle-ignore-checks
               (cl-some
                (lambda (e)
                  (cond
                   ((and (stringp e) (string-match-p e buffer-name)) t)
                   ((stringp e) (string= buffer-name e))
                   ((symbolp e) (eq buffer-mode e))))
                shackle-disable-list))
        (apply orig-func args))))

  (advice-add #'shackle-display-buffer-condition :around #'+shackle-condition-ignore-check)

  (defun +shackle--match (buffer-or-name condition plist)
    "Action match function.
When BUFFER-OR-NAME matches CONDITION, PLIST is returned."
    (let* ((buffer (get-buffer buffer-or-name))
           (buffer-major-mode (buffer-local-value 'major-mode buffer))
           (buffer-name (buffer-name buffer))
           (condition-if (plist-get plist :if)))
      (when (or (not condition-if)
                (and condition-if (funcall condition-if (selected-window) buffer)))
        (when (or (and (symbolp condition)
                       (provided-mode-derived-p buffer-major-mode condition))
                  (and (stringp condition)
                       (or (string-match condition buffer-name)
                           (string= condition buffer-name)))
                  (and (consp condition)
                       (or (and (eq (car condition) :custom)
                                (funcall (cadr condition) buffer))
                           (cl-some (lambda (c)(shackle--match buffer-or-name c plist))
                                    condition))))
          plist))))

  (advice-add #'shackle--match :override #'+shackle--match)

  (defun +shackle--display-buffer-same (buffer alist)
    "Display BUFFER in the currently selected window.
ALIST is passed to `shackle--window-display-buffer' internally."
    (unless (window-minibuffer-p)
      (let ((window (display-buffer-same-window buffer alist)))
        (prog1 window
          (when shackle-inhibit-window-quit-on-same-windows
            (shackle--inhibit-window-quit window))))))

  (advice-add #'shackle--display-buffer-same :override #'+shackle--display-buffer-same)

  (defun +shackle-quit-restore-window-around (fn &optional window bury-or-kill)
    (let ((buffer (window-buffer window)))
      (with-current-buffer buffer
        (if (eq (frame-parameter (selected-frame) 'init-buffer) buffer)
            (delete-frame)
          (funcall fn window bury-or-kill)))
      ))

  (advice-add #'quit-restore-window :around #'+shackle-quit-restore-window-around)

  (defun +shackle-quit-aux-window ()
    (when-let* ((window (util/windows-get-aux-window (selected-window))))
      (when (window-live-p window)
        (delete-window window)
        t)))

  (defun +shackle--keyboard-quit (&rest _)
    (and (eq this-command 'keyboard-quit)
         (not (region-active-p))
         (not (active-minibuffer-window))
         (not defining-kbd-macro)
         (not executing-kbd-macro)
         (+shackle-quit-aux-window)))

  (advice-add #'keyboard-quit :before-until #'+shackle--keyboard-quit)

  ;; add `shackle-mode` guard to prevent adding duplicates in
  ;; `display-buffer-alist`
  (unless shackle-mode (shackle-mode t)))
