;;; alc-org.el --- Org-mode configuration -*- lexical-binding: t; -*-

;; Author: Anthony Le Cigne

;;; Commentary:

;; This file contains my Org-mode and Org-related configuration.
;;
;; Since Org-mode plays such a central role in the modern Emacs workflow, it was
;; separated from the tools modules as some kind of "tool of choice" :)

;;; Code:

;; * Org setup

(use-package org
  ;; Outline-based notes management and organizer.
  ;; https://orgmode.org/
  :straight t
  :bind (("C-c l" . org-store-link)
         ("C-c a" . org-agenda)
         ("C-c b" . org-iswitchb)
         ("C-c c" . org-capture)
         ("<f7>" . org-agenda)
         :map org-mode-map
         ("C-c f" . org-footnote-new)
         ("C-c C" . alc-org-insert-cookie))
  :init
  (defconst alc-org-calendar-file
    (expand-file-name "alc-calendar.org" alc-my-lisp-dir)
    "SwanEmacs-owned source of computed calendar events.")

  (setq org-agenda-files (list alc-org-calendar-file))
  :config
  (require 'alc-org-main))

;; * Org-roam

(use-package org-roam
  ;; Org-roam
  ;; https://github.com/org-roam/org-roam
  ;; https://www.orgroam.com/manual.html
  :straight t
  :init
  (setq org-roam-v2-ack t)
  :bind (("C-c n f" . org-roam-node-find)
         ("C-c n r" . org-roam-node-random)
         (:map org-mode-map
               (("C-c n i" . org-roam-node-insert)
                ("C-c n o" . org-id-get-create)
                ("C-c n t" . org-roam-tag-add)
                ("C-c n a" . org-roam-alias-add)
                ("C-c n l" . org-roam-buffer-toggle))))
  :config
  (setq org-roam-node-display-template
        (concat "${title:*} "
                (propertize "${tags:50}" 'face 'org-tag)))
  (org-roam-setup))

(use-package org-roam-ui
  ;; A graphical frontend for exploring your org-roam Zettelkasten.
  ;; https://github.com/org-roam/org-roam-ui
  :straight t
  :after org-roam
  :config
  (setq org-roam-ui-sync-theme t
        org-roam-ui-follow t
        org-roam-ui-update-on-save t
        org-roam-ui-open-on-start t))

(use-package consult-org-roam
  ;; A bunch of convenience functions for operating org-roam with the help of
  ;; consult.
  ;; https://github.com/jgru/consult-org-roam
  :after (consult org-roam)
  :straight t)

;; * Other Org-related packages

;; ** Contrib

(use-package org-contrib
  ;; Unmaintained add-ons for Org-mode.
  ;; https://elpa.nongnu.org/nongnu/org-contrib.html
  :straight t)

;; TODO useful?
(with-eval-after-load 'org
  (add-to-list 'org-modules 'org-expiry))

(use-package org-expiry
  ;; Expiry mechanism for Org entries.
  ;; https://git.sr.ht/~bzg/org-contrib/tree/master/item/lisp/org-expiry.el
  :after org
  :demand t  ; no autoloads
  :disabled
  :config
  ;; Track heading creation in a PROPERTIES drawer. It also works for TODO
  ;; headings since `org-insert-todo-heading' calls `org-insert-heading'.
  ;;
  ;; `org-expiry-insinuate' would do this for an editing session (and a few more
  ;; things). I don't really use it that way.
  (defadvice org-insert-heading
      (after alc-org-insert-heading-created-advice activate)
    (org-expiry-insert-created))
  (ad-activate 'org-insert-heading)

  ;; Do the same for org-capture since `org-insert-heading' is not called
  ;; explicitely.
  (add-hook 'org-capture-before-finalize-hook #'org-expiry-insert-created)

  ;; Don't show these timestamps in the agenda.
  (setq org-expiry-inactive-timestamps t))

(use-package org-inlinetask
  ;; Tasks independent of outline hierarchy.
  ;; https://git.savannah.gnu.org/cgit/emacs/org-mode.git/tree/lisp/org-inlinetask.el
  :init
  (put 'org-inlinetask-min-level 'safe-local-variable #'numberp)
  :commands org-inlinetask-insert-task
  :bind (:map org-mode-map ("C-c C-x t" . org-inlinetask-insert-task)))

(use-package org-crypt
  ;; Public Key Encryption for Org Entries.
  ;; https://git.savannah.gnu.org/cgit/emacs/org-mode.git/tree/lisp/org-crypt.el
  :after org
  :hook (org-mode . (lambda ()
                      (add-hook 'before-save-hook #'org-encrypt-entries nil t)))
  :bind (("C-c z" . org-decrypt-entry))
  :config
  (add-to-list 'org-tags-exclude-from-inheritance "crypt")
  (setq org-crypt-key "F62FE7A4"))

;; ** Others

(use-package org-ql
  ;; This package provides a query language for Org files.
  ;; https://github.com/alphapapa/org-ql
  :straight t)

(when (eq system-type 'gnu/linux)
  (use-package org-bullets
    ;; UTF-8 bullets for org-mode.
    ;; https://github.com/integral-dw/org-bullets
    :straight t
    :hook (org-mode . (lambda () (org-bullets-mode 1)))))

(use-package org-sticky-header
  ;; Show off-screen Org heading at top of window.
  ;; https://github.com/alphapapa/org-sticky-header
  :straight t
  :disabled
  :config
  (setq org-sticky-header-full-path 'full))

(use-package toc-org
  ;; `toc-org' is an Emacs utility to have an up-to-date table of contents in
  ;; the org files without exporting (useful primarily for readme files on
  ;; GitHub).
  ;; https://github.com/snosov1/toc-org
  :straight t
  :hook (org-mode . toc-org-enable))

;; TODO Delete this package and use org-present only?
(use-package org-tree-slide
  ;; A presentation tool for org-mode based on the visibility of outline trees.
  ;; https://github.com/takaxp/org-tree-slide
  :straight t
  :custom
  (org-tree-slide-activate-message "Presentation started...")
  (org-tree-slide-deactivate-message "Presentation finished.")
  :init
  (defun alc-org-tree-slide-setup ()
    (hide-mode-line-mode 1)
    (org-display-inline-images)
    (let ((text-scale-mode-amount 2))
      (text-scale-mode 1)))

  (defun alc-org-tree-slide-end ()
    (hide-mode-line-mode 0)
    (text-scale-mode 0))

  (add-hook 'org-tree-slide-play-hook 'alc-org-tree-slide-setup)
  (add-hook 'org-tree-slide-stop-hook 'alc-org-tree-slide-end)
  :bind (:map org-tree-slide-mode-map
              ("<f9>" . org-tree-slide-move-previous-tree)
              ("<f10>" . org-tree-slide-move-next-tree)))

(use-package org-present
  ;; Ultra-minimalist presentation minor-mode for Emacs org-mode.
  ;; https://github.com/rlister/org-present
  :straight t
  :config

  ;; The cursor can be hidden with (internal-show-cursor (selected-window) nil)

  (defun alc-org-present-setup ()
    ;; General
    (toggle-frame-fullscreen)
    (setq header-line-format " ")
    (hide-mode-line-mode 1)
    ;; org
    (org-display-inline-images)
    ;; org-present
    (org-present-big))

  (add-hook 'org-present-mode-hook 'alc-org-present-setup)

  (defun alc-org-present-tear-down ()
    ;; General
    (toggle-frame-fullscreen)
    (setq header-line-format nil)
    (hide-mode-line-mode 0)
    ;; org
    (org-remove-inline-images)
    ;; org-present
    (org-present-small))

  (add-hook 'org-present-mode-quit-hook 'alc-org-present-tear-down))

(use-package org-hide-drawers
  ;; Hide drawers in org-mode with overlays[1]. Replace org-tidy[2] in my
  ;; configuration.
  ;; [1] https://github.com/krisbalintona/org-hide-drawers
  ;; [2] https://github.com/jxq0/org-tidy
  :hook (org-mode . org-hide-drawers-mode)
  :bind (:map org-mode-map ("C-c h" . alc-org-hide-drawers-toggle))
  :straight t
  :delight
  :config
  (setq org-hide-drawers-hide-top-level-properties-drawer nil)

  (defun alc-org-hide-drawers-toggle (&optional all)
    "Toggle drawers in the current heading.
With prefix argument ALL, toggle drawers in the entire buffer."
    (interactive "P")
    (if all
        (org-hide-drawers-toggle)
      (save-excursion
        (org-back-to-heading t)
        (let ((begin (point))
              (end (org-entry-end-position)))
          (save-restriction
            (narrow-to-region begin end)
            (org-hide-drawers-toggle)))))))

(use-package demo-it
  ;; An Emacs package for running demonstrations, screencasts and presentations
  ;; from within Emacs.
  ;; https://github.com/howardabrams/demo-it
  :straight t)

;; ** Recurring appointments

(defun org-edna-action/alc-org-flush-log! (_last-entry)
  "Store a pending timestamp log before another Edna action replaces it.
Edna syntax: alc-org-flush-log!().
Use between state and planning changes in a trigger.  Interactive note
prompts are not handled by this action; use timestamp logging for the
automated transitions."
  (when (and org-log-setup (memq org-log-note-how '(time state)))
    (save-window-excursion
      (save-excursion
        (org-add-log-note)))))

(use-package org-edna
  ;; Edna provides an extensible means of specifying conditions which must be
  ;; fulfilled before a task can be completed and actions to take once it is.
  ;; https://savannah.nongnu.org/projects/org-edna-el/
  :straight t
  :after org
  :demand t
  :delight
  :config
  (org-edna-mode 1))

(use-package org-transclusion
  ;; Org-transclusion lets you insert a copy of text content via a file link or
  ;; ID link within an Org file.
  ;; https://github.com/nobiot/org-transclusion
  :straight t)

(use-package orgit
  ;; Support for Org links to Magit buffers
  ;; https://github.com/magit/orgit
  :straight t
  :after (magit org))

(use-package ob-restclient
  ;; An org-mode extension to restclient.el
  ;; https://github.com/alf/ob-restclient.el
  :straight t
  :after (org restclient))

;; * Wrapping up

(provide 'alc-org)

;;; alc-org.el ends here
