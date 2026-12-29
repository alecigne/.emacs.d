;;; init.el --- Initialize SwanEmacs  -*- lexical-binding: t; -*-

;;; Commentary:

;; Set up package management and the load path, then load the
;; SwanEmacs configuration modules.

;;; Code:

;; * Package management

(setq custom-file (expand-file-name "custom.el" user-emacs-directory))

;; Hide warning about package still requiring 'cl
(setq byte-compile-warnings '(cl-functions))

;; ** Bootstrap straight.el

;; Track saves interactively without scanning every repository at startup.
;; Batch commands such as just test keep straight's default startup scan.
(unless noninteractive
  (setq straight-check-for-modifications '(check-on-save find-when-checking)))

(defun alc-straight-bootstrap-git (&rest args)
  "Run Git with ARGS and report failures during bootstrap."
  (with-temp-buffer
    (unless (equal 0 (apply #'process-file "git" nil t nil args))
      (error "straight.el bootstrap failed: git %s\n%s"
             (mapconcat #'identity args " ") (buffer-string)))))

;; Read the same pin that straight-freeze-versions writes.  On a fresh
;; install, check out that commit before running any code from the clone.
;; Leave existing checkouts alone so updates can be tested before freezing.
(let* ((root (expand-file-name "straight/" user-emacs-directory))
       (repo (expand-file-name "repos/straight.el/" root))
       (bootstrap (expand-file-name "bootstrap.el" repo)))
  (unless (file-exists-p bootstrap)
    (let ((commit (with-temp-buffer
                    (insert-file-contents
                     (expand-file-name "versions/default.el" root))
                    (cdr (assoc "straight.el" (read (current-buffer)))))))
      (unless (and (stringp commit)
                   (string-match-p "\\`[[:xdigit:]]\\{40\\}\\'" commit))
        (error "Missing or invalid straight.el pin in straight/versions/default.el"))
      (make-directory repo t)
      (let ((default-directory repo))
        (unless (file-directory-p ".git")
          (alc-straight-bootstrap-git
           "clone" "--no-checkout"
           "https://github.com/radian-software/straight.el" "."))
        (alc-straight-bootstrap-git "checkout" "-B" "main" commit))))
  (load bootstrap nil 'nomessage 'nosuffix))

;; A failed reset normally warns and falls back to the branch tip.
;; Abort inside the clone so straight cleans up the incomplete checkout.
(defun alc-straight-clone-locked (clone recipe commit &rest options)
  "Make checkout warnings fatal when CLONE is given a locked COMMIT."
  (if commit
      (cl-letf (((symbol-function 'straight--warn) #'error))
        (apply clone recipe commit options))
    (apply clone recipe commit options)))

(advice-add 'straight-vc-git-clone :around #'alc-straight-clone-locked)

;; ** use-package

;; Keep the bundled libraries even when use-package-chords requests them.
(straight-use-package '(use-package :type built-in))
(straight-use-package '(bind-key :type built-in))

(use-package use-package
  :custom
  (use-package-always-defer t))

(use-package delight
  ;; Enables you to customise the mode names displayed in the mode line. Useful
  ;; for use-package's :delight keyword
  ;; https://elpa.gnu.org/packages/delight.html
  :straight t)

(use-package use-package-chords
  ;; The :chords keyword allows you to define key-chord bindings for use-package
  ;; declarations in the same manner as the :bind keyword.
  ;; https://github.com/jwiegley/use-package/blob/master/use-package-chords.el
  :straight t
  :demand t
  :config (key-chord-mode 1))

;; * Directories

(use-package f
  ;; f.el, a library for working with files and directories
  ;; https://github.com/rejeep/f.el
  :straight t
  :demand t)

;; On Windows, I want the homedir to be `C:\Users\<username>' and not
;; `C:\Users\<username>\AppData\Roaming'.
(setq alc-home-dir
      (if (eq system-type 'windows-nt)
          (getenv "USERPROFILE")
        (getenv "HOME")))

(setq alc-tmp-dir (f-join alc-home-dir "tmp"))

(defun alc-load-secrets ()
  "Load GPG-encrypted lisp config."
  (interactive)
  (load-library (f-join alc-my-lisp-dir "alc-secrets.el.gpg")))

(let ((backup-dir (f-join alc-tmp-dir "emacs-backup")))
  (setq backup-directory-alist `(("." . ,backup-dir))))

(defvar alc-lisp-dir (expand-file-name "lisp/" user-emacs-directory)
  "Lisp directory.")

(defvar alc-my-lisp-dir (expand-file-name "alc/" alc-lisp-dir)
  "My personal lisp directory.")

;; * Loading init code

(add-to-list 'load-path alc-my-lisp-dir)
(require 'alc-core)
(require 'alc-tools)
(require 'alc-org)
(require 'alc-experimental)
(require 'alc-local nil t)
(load custom-file 'noerror 'nomessage)

;; * Wrapping up

(provide 'alc-init)

;;; init.el ends here
