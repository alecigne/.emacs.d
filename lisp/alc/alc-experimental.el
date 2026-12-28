;;; alc-experimental.el --- Experimental and in-progress configuration -*- lexical-binding: t; -*-

;; Author: Anthony Le Cigne

;;; Commentary:

;; This file is an incubator for experimental and in-progress configuration,
;; i.e. new ideas and packages.
;;
;; Anything here is subject to frequent change, removal, or promotion to the
;; core or tools modules.

;;; Code:

;; * Small tweaks

;; * Avy

(use-package avy
  :straight t
  :bind (("M-j" . avy-goto-char-timer)
         ;; ("C-:"   . avy-goto-char)
         ;; ("C-,"   . avy-goto-char-2)
         ;; ("M-g w" . avy-goto-word-1)
         ("M-g M-g" . avy-goto-line)
         )
  :custom
  (avy-keys '(?q ?s ?d ?f ?g ?h ?j ?k ?l ?m))
  (avy-background t)
  (avy-style 'de-bruijn)
  :config
  (setq avy-all-windows 'all-frames)
  (setq avy-all-windows-alt t)
  (setq avy-dispatch-alist
        '((?M . avy-action-mark)
          (?c . avy-action-copy)
          (?y . avy-action-yank)
          (?x . avy-action-kill-move)
          (?K . avy-action-kill-stay)
          (?t . avy-action-teleport)
          (?w . avy-action-ispell)
          (?z . avy-action-zap-to-char))))

(use-package ace-window
  :straight t
  :bind (("M-o" . ace-window))
  :custom
  (aw-keys '(?q ?s ?d ?f ?g ?h ?j ?k ?l ?m))
  (aw-background t)
  :config
  ;; Keep swap and buffer selection off the AZERTY hint keys.
  (setq aw-dispatch-alist
        (cl-sublis '((?m . ?w) (?j . ?J)) aw-dispatch-alist)))

;; * Pulsar

(use-package pulsar
  ;; Emacs package to pulse the current line after running select functions.
  ;; https://github.com/protesilaos/pulsar
  :straight t
  :disabled t
  :init
  (pulsar-global-mode 1)
  :custom
  (pulsar-pulse-functions
   '(;; Consult
     consult-line
     ;; Outline
     outline-backward-same-level
     outline-forward-same-level
     outline-next-visible-heading
     outline-previous-visible-heading
     outline-up-heading))
  :bind ("<f8>" . pulsar-pulse-line)
  :config
  (with-eval-after-load 'consult
    (add-hook 'consult-after-jump-hook #'pulsar-recenter-top)
    (add-hook 'consult-after-jump-hook #'pulsar-pulse-line)))

;; * consult-projectile

(use-package consult-projectile
  ;; A package to incorporate projectile into consult.
  ;; https://gitlab.com/OlMon/consult-projectile
  :straight t)

;; * org-roam-latte

(use-package org-roam-latte
  ;; Org-roam Latte is a minor mode that automatically highlights unlinked
  ;; references to existing
  ;; https://github.com/yad-tahir/org-roam-latte
  :after org-roam
  :straight t)

;; * jinja2-mode

(use-package jinja2-mode
  ;; Jinja2 mode for Emacs.
  ;; https://github.com/paradoxxxzero/jinja2-mode
  :straight t)

;; * Denote

(use-package denote
  :straight t
  :hook (dired-mode . denote-dired-mode)
  :bind
  (:prefix-map denote-prefix-map
   :prefix-docstring "Prefix map for Denote."
   :prefix "C-c o"
   ("n" . denote)
   ("r" . denote-rename-file)
   ("l" . denote-link)
   ("b" . denote-backlinks))
  :config
  (setq denote-file-type 'org)
  (setq denote-prompts '(title))
  (denote-rename-buffer-mode 1))

(use-package consult-denote
  :straight t
  :after denote consult
  :bind
  (("C-c o f" . consult-denote-find)
   ("C-c o s" . consult-denote-grep))
  :config
  (setq consult-denote-grep-command #'consult-ripgrep)
  (consult-denote-mode 1))

;; * "Consult Org titles"
;; This lists all Org files in a project and display their titles with consult.

;; Quick, fast, dirty. In particular, this doesn't load Org mode in every file
;; (which could be necessary e.g. with org-collect-keywords)
(defun alc-org-project-pages--title (file)
  "Return FILE's Org title, or its base name."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((case-fold-search t))
      (goto-char (point-min))
      (if (re-search-forward "^[ \t]*#\\+title:[ \t]*\\(.*\\)$" nil t)
          (string-trim (match-string-no-properties 1))
        (file-name-base file)))))

(defun alc-org-project-pages--files ()
  "Return absolute paths of .org files in the current project."
  (let* ((project (or (project-current) (user-error "Not inside a project")))
         (root (project-root project)))
    (mapcar (lambda (f)
              (if (file-name-absolute-p f) f (expand-file-name f root)))
            (seq-filter
             (lambda (f) (string-match-p "\\.org\\(?:_archive\\)?\\'" f))
             (project-files project)))))

(defun alc-consult-org-project-page ()
  "Open an Org file from the current project, completing on Org title."
  (interactive)
  (let ((file
         (consult--read
          (mapcar
           (lambda (file)
             (cons (alc-org-project-pages--title file) file))
           (alc-org-project-pages--files))
          :prompt "Org page: "
          :sort nil
          :require-match t
          :lookup #'consult--lookup-cdr
          :category 'file
          :history 'file-name-history)))
    (find-file file)))

;; * Wrapping up

(provide 'alc-experimental)

;;; alc-experimental.el ends here
