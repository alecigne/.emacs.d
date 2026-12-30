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

;; * Git

(defun alc-git-root ()
  "Return the Git working tree root containing `default-directory', or nil."
  (when-let* ((root (ignore-errors
                      (car (process-lines "git" "rev-parse" "--show-toplevel")))))
    (file-name-as-directory root)))

(use-package with-editor
  :straight t)

(use-package emacs
  ;; git repl is provided by https://github.com/tj/git-extras
  :if (executable-find "git-repl")
  :demand t
  :config
  (defun alc-git-repl--parse-status (lines)
    "Return the branch and change counts from Git porcelain v2 LINES as a plist."
    (let ((staged 0) (unstaged 0) (untracked 0) (conflicts 0)
          (ahead 0) (behind 0) branch)
      (dolist (line lines)
        (pcase line
          ((rx bos "# branch.head " (let name (+ any)))
           (setq branch name))
          ((rx bos "# branch.ab +" (let plus (+ digit)) " -" (let minus (+ digit)))
           (setq ahead (string-to-number plus)
                 behind (string-to-number minus)))
          ;; A tracked file can have both staged and unstaged changes.
          ((rx bos (any "12") " " (let index any) (let worktree any))
           (unless (equal index ".") (cl-incf staged))
           (unless (equal worktree ".") (cl-incf unstaged)))
          ((rx bos "? ") (cl-incf untracked))
          ((rx bos "u ") (cl-incf conflicts))))
      (list :branch branch :ahead ahead :behind behind
            :staged staged :unstaged unstaged
            :untracked untracked :conflicts conflicts)))

  (defun alc-git-repl--header (status)
    "Format the parsed STATUS plist for the REPL header."
    (cl-destructuring-bind (&key branch ahead behind staged unstaged untracked conflicts)
        status
      (cl-flet ((badge (count symbol face label)
                  (when (> count 0)
                    (propertize (format "  %s%d" symbol count)
                                'face face 'help-echo label))))
        (concat "  " (file-name-nondirectory (directory-file-name default-directory))
                (propertize (concat "  ⎇ " branch) 'face 'font-lock-function-name-face)
                (when (zerop (+ staged unstaged untracked conflicts))
                  (propertize "  ✓" 'face 'success 'help-echo "Clean working tree"))
                (badge conflicts "✖" 'error "Conflicts")
                (badge staged "●" 'success "Staged")
                (badge unstaged "✚" 'warning "Unstaged")
                (badge untracked "?" 'shadow "Untracked")
                (badge ahead "↑" 'font-lock-constant-face "Ahead of upstream")
                (badge behind "↓" 'warning "Behind upstream")))))

  (defun alc-git-repl--refresh (buffer)
    "Update BUFFER's header without running Git during redisplay."
    (when (and (buffer-live-p buffer) (get-buffer-window buffer t))
      (with-current-buffer buffer
        (let ((lines (ignore-errors
                       (process-lines "git" "--no-optional-locks" "status"
                                      "--porcelain=v2" "--branch" "-uall"))))
          (setq-local header-line-format
                      (if lines
                          (let ((status (alc-git-repl--parse-status lines)))
                            (string-replace "%" "%%" (alc-git-repl--header status)))
                        "  Git status unavailable"))))))

  (defun alc-git-repl--copy ()
    "Copy the active region or forward M-w to the terminal."
    (interactive)
    (if (use-region-p)
        (call-interactively #'kill-ring-save)
      (term-send-raw-meta)))

  (defun alc-git-repl--start (name)
    "Start a Git REPL named NAME and return its buffer."
    (require 'with-editor)
    (save-window-excursion
      ;; git-repl reads Git commands, so it cannot run a shell's export command.
      (with-environment-variables
          (("GIT_EDITOR" with-editor-sleeping-editor)
           ("GIT_SEQUENCE_EDITOR" with-editor-sleeping-editor))
        (ansi-term "git-repl" name))
      ;; Keep these character-mode bindings local to this REPL.
      (setq-local term-raw-map (copy-keymap term-raw-map))
      (keymap-set term-raw-map "M-w" #'alc-git-repl--copy)
      (keymap-set term-raw-map "C-y" #'term-paste)
      (use-local-map term-raw-map)
      (let* ((buffer (current-buffer))
             (process (get-buffer-process buffer))
             timer)
        (with-editor-set-process-filter process #'with-editor-emulate-terminal)
        ;; Wait for terminal output to settle before refreshing the header.
        (add-function :after (process-filter process)
                      (lambda (_process _output)
                        (when timer (cancel-timer timer))
                        (setq timer (run-at-time 0.3 nil #'alc-git-repl--refresh buffer))))
        ;; Kill the REPL buffer after the terminal's own exit cleanup runs.
        (add-function :after (process-sentinel process)
                      (lambda (process _event)
                        (when (and (memq (process-status process) '(exit signal))
                                   (buffer-live-p buffer))
                          (kill-buffer buffer))))
        buffer)))

  (defun alc-git-repl ()
    "Start or reveal the current working tree's Git REPL on the right."
    (interactive)
    (let* ((default-directory (or (alc-git-root)
                                  (user-error "Not inside a Git working tree")))
           (name (concat "git-repl: " (abbreviate-file-name default-directory)))
           (buffer (get-buffer (concat "*" name "*"))))
      (pop-to-buffer (or buffer (alc-git-repl--start name))
                     '(display-buffer-in-side-window
                       (side . right)
                       (window-width . 0.5)))
      (alc-git-repl--refresh (current-buffer)))))

;; * Wrapping up

(provide 'alc-experimental)

;;; alc-experimental.el ends here
