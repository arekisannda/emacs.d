;;; org/core.el -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'util-strings)
(require 'util-lang)
(require 'mule-util)

(defcustom +org-auto-hide-block-languages '()
  "List of languages to auto hide."
  :type '(repeat string)
  :group 'org)

(defun +org-fold-auto-hide-block-languages ()
  "Fold blocks matching languages in `+org-auto-hide-block-languages'."
  (interactive)
  (org-block-map
   (lambda ()
     (let* ((element (org-element-at-point))
            (lang (org-element-property :language element))
            (params (org-element-property :parameters element))
            (hidden (and params (string-match-p ":hidden t" params))))
       (if (or hidden (cl-some (lambda (l) (equal lang l)) +org-auto-hide-block-languages))
           (org-fold--hide-wrapper-toggle element 'block 'hide nil))))))

(defun +org-mode-setup ()
  "Setup to run for `org-mode` major modes."
  (setq-local face-font-rescale-alist
              `(("-cdac$" . 1.3)
                (,(font-spec :family "Source Han Sans") . 1.3))
              )
  (setq-local help-at-pt-display-when-idle t)
  (let ((font-family (org-entry-get (point-min) "font-family" t))
        (font-height (org-entry-get (point-min) "font-height" t)))
    (when (or font-family font-height)
      (setq-local buffer-face-mode-face
                  (append (and font-family `(:family ,font-family))
                          (and font-height `(:height ,(string-to-number font-height)))))))

  (visual-line-mode 1)
  (org-modern-mode 1)
  (flyspell-mode 1)
  (completion-preview-mode 1)
  (diff-hl-mode 1)
  (yas-minor-mode 1)

  (util/add-capf-hooks t
    (cape-capf-super
     #'+cape-dabbrev-dict)
    #'cape-file
    #'cape-tex
    #'cape-elisp-block)

  (util/remove-capf-hooks t
    #'pcomplete-completions-at-point
    t))

(defun +org-keyword-true-p (keyword)
  (let ((value (cadr (assoc keyword (org-collect-keywords (list keyword))))))
    (and value
         (member (downcase (string-trim value)) '("t" "yes" "true"))
         t)))

(defun +org-babel-maybe-execute-on-save ()
  (when (and (derived-mode-p 'org-mode)
             (+org-keyword-true-p "BABEL_EXECUTE_ON_SAVE"))
    (org-babel-execute-buffer)))

(add-hook 'before-save-hook #'+org-babel-maybe-execute-on-save)

(use-package org
  :custom
  (+org-auto-hide-block-languages '("mermaid" "emacs-lisp"))

  (org-pretty-entities-include-sub-superscripts nil)
  (org-use-tag-inheritance nil)
  (org-link-descriptive t)
  (org-link-frame-setup '((file . find-file)))
  (org-startup-with-inline-images t)
  (org-startup-with-link-previews t)
  (org-image-align 'left)
  (org-image-actual-width nil)
  (org-startup-indented t)
  (org-auto-align-tags nil)
  (org-tags-column 0)
  (org-catch-invisible-edits 'show-and-error)
  (org-special-ctrl-a/e t)
  (org-insert-heading-respect-content t)
  (org-cycle-level-faces nil)
  (org-read-date-popup-calendar nil)
  (org-read-date-display-live t)

  (org-hide-emphasis-markers t)
  (org-pretty-entities t)
  (org-ellipsis (concat " " (truncate-string-ellipsis) " ")) ;; folding symbol
  (org-use-sub-superscripts '{})

  (org-fontify-whole-heading-line t)
  (org-fontify-done-headline t)
  (org-fontify-quote-and-verse-blocks t)

  (org-src-block-faces nil)
  (org-confirm-babel-evaluate nil)
  (org-plantuml-exec-mode 'plantuml)

  (org-expiry-inactive-timestamps t)

  (org-columns-default-format "%50ITEM %TODO %2PRIORITY %EFFORT %TAGS")

  (org-todo-keywords
   '((sequence "TODO" "ONGOING" "TESTING" "PENDING" "|" "DONE" "VOID" )))

  (org-todo-keyword-faces
   `(("TODO"    . (
                   :inherit default
                   :weight bold
                   :foreground ,(doom-darken (doom-color 'red) 0.2)))
     ("ONGOING" . (
                   :inherit default
                   :weight bold
                   :foreground ,(doom-darken (doom-color 'orange) 0.2)))
     ("TESTING" . (
                   :inherit default
                   :weight bold
                   :foreground ,(doom-darken (doom-color 'yellow) 0.2)))
     ("PENDING" . (
                   :inherit default
                   :weight bold
                   :foreground ,(doom-darken (doom-color 'yellow) 0.2)))
     ("DONE"    . (
                   :inherit default
                   :weight bold
                   :foreground ,(doom-darken (doom-color 'green) 0.2)))
     ("VOID"    . (
                   :inherit default
                   :weight bold
                   :foreground ,(doom-darken (doom-color 'fg-alt) 0.2)))
     ))

  (org-agenda-deadline-faces
   '((1.00001 . org-warning)
     (1.00000 . org-imminent-deadline)
     (0.50000 . org-upcoming-deadline)
     (0.00000 . org-upcoming-distant-deadline)))

  (org-priority-highest ?A)
  (org-priority-lowest ?E)
  (org-priority-default ?E)

  (org-priority-faces
   '((?A . (:foreground "#ffffff" :weight semibold))
     (?B . (:foreground "#ff0000" :weight semibold))
     (?C . (:foreground "#ffff00" :weight semibold))
     (?D . (:foreground "#00d200" :weight semibold))
     (?E . (:foreground "#008eff" :weight semibold))))

  :config
  (utils/custom-set-faces org
    (org-column-title
     ((nil :foreground ,(doom-color 'vertical-bar))))
    (org-imminent-deadline
     ((nil :inherit unspecifed :foreground ,(doom-color 'fg))))
    (org-upcoming-deadline
     ((nil :inherit unspecifed :foreground ,(doom-color 'fg-alt))))
    (org-upcoming-distant-deadline
     ((nil :inherit unspecifed :foreground ,(doom-color 'grey))))
    (org-column
     ((nil :background unspecified)))
    (org-column-title
     ((nil :foreground ,(doom-color 'grey))))
    (org-priority
     ((nil :foreground unspecified)))
    )

  (defun +org-column-setup (&rest _)
    (setq-local evil-cross-lines t)
    (mapcar (lambda (face) (face-remap-set-base face :height 1.0))
            '( org-level-1 org-level-2 org-level-3 org-level-4
               org-level-5 org-level-6 org-level-7 org-level-8))
    (org-columns-content))

  (defun +org-column-teardown (&rest r)
    (kill-local-variable 'evil-cross-lines)
    (mapc #'face-remap-reset-base
          '( org-level-1 org-level-2 org-level-3 org-level-4
             org-level-5 org-level-6 org-level-7 org-level-8)))

  (advice-add 'org-columns :before #'+org-column-setup)
  (advice-add 'org-columns-quit :after #'+org-column-teardown)

  (defun +org-open-table-cell-link ()
    "In an org table, open the link in the current cell (or row).
Return non-nil if a link was opened, so `org-open-at-point' stops."
    (when (org-at-table-p)
      (let* ((cell-beg (save-excursion (skip-chars-backward "^|\n") (point)))
             (cell-end (save-excursion (skip-chars-forward "^|\n") (point)))
             (link (save-excursion
                     (goto-char cell-beg)
                     (or (when (re-search-forward org-link-bracket-re cell-end t)
                           (match-string-no-properties 0))
                         ;; no link in this cell: use first link in the row
                         (progn
                           (goto-char (line-beginning-position))
                           (when (re-search-forward org-link-bracket-re
                                                    (line-end-position) t)
                             (match-string-no-properties 0)))))))
        (when link
          (org-link-open-from-string link)
          t))))

  (add-hook 'org-open-at-point-functions #'+org-open-table-cell-link)

  :hook
  (org-mode . +org-mode-setup)
  (org-mode . +org-fold-auto-hide-block-languages))

(use-package org-contrib :after org
  :config
  (require 'ox-extra)
  (ox-extras-activate '(latex-header-blocks ignore-headlines)))
