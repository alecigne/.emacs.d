;;; alc-org-main.el --- Main Org configuration -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded by alc-org after Org is available.

;;; Code:

;; * Basics

(defconst alc-org-inbox-file
  (expand-file-name "inbox.org" org-directory)
  "File receiving unprocessed captures.")

(let* ((theme (alc-hex-from-string-palette alc-heading-palette))
       (faces '(org-level-1 org-level-2 org-level-3 org-level-4 org-level-5)))
  (cl-mapc (lambda (face color)
             (set-face-attribute face nil
                                 :foreground color
                                 :height 1.0))
           faces theme))

(setq org-use-speed-commands t
      org-startup-indented t
      org-special-ctrl-a/e t
      org-special-ctrl-k t
      org-startup-folded t
      org-image-actual-width nil)

(add-to-list 'org-speed-commands '("a" . org-archive-subtree))

(delight 'org-indent-mode nil "org-indent")

(defun alc-org-insert-cookie ()
  "Insert a cookie at the end of the current heading and update
    it, unless it is already here. In that case, delete it."
  (interactive)
  (save-excursion
    (unless (org-at-heading-p)
      (org-back-to-heading))
    (beginning-of-line)
    (if (not (looking-at ".* \\[[0-9]*/[0-9]*\\]"))
        (progn
          (org-end-of-line)
          (insert " [/]")
          (org-update-statistics-cookies nil))
      (progn
        (re-search-forward "\\(.*\\) \\[[0-9]*/[0-9]*\\]\\(.*\\)" nil t)
        (replace-match "\\1\\2"))
      (org-align-tags))))

(setq alc-org-insert-created-timestamp-format "[%Y-%m-%d %a %H:%M]"
      alc-org-insert-created-property "CREATED")

(defun alc-org-insert-created ()
  "Insert a CREATED property with the current date."
  (interactive)
  (let ((existing-date (org-entry-get (point) alc-org-insert-created-property))
        (now (format-time-string alc-org-insert-created-timestamp-format)))
    (when (null existing-date)
      (save-excursion
	  (org-entry-put
	   (point) alc-org-insert-created-property now)))))

(dolist (fn '(org-insert-heading org-toggle-heading))
  (advice-add fn :after #'(lambda (&rest _) (alc-org-insert-created))))

;; Do the same for org-capture since `org-insert-heading' is not called
;; explicitely.
(add-hook 'org-capture-before-finalize-hook #'alc-org-insert-created)

;; * Hyperlinks

(defvar alc-org-nas-dir "~/mnt/nas/"
  "Root directory for nas: links.
Override with `setq' in alc-local.el on machines with a different mount point.")

(add-to-list 'org-link-abbrev-alist '("nas" . alc-org-expand-nas-link))

(defun alc-org-expand-nas-link (path)
  "Expand a NAS PATH into a file link."
  (concat "file:" (file-name-as-directory alc-org-nas-dir) path))

(defun alc-org-store-nas-link (&optional _interactive)
  "Store a NAS link for a Dired entry under the NAS mount."
  (when (derived-mode-p 'dired-mode)
    (let ((file (dired-get-filename nil t))
          (root (file-name-as-directory (expand-file-name alc-org-nas-dir))))
      (when (and file (string-prefix-p root file))
        (org-link-store-props :type "nas"
                              :link (concat "nas:" (substring file (length root))))))))

(org-link-set-parameters "nas" :store #'alc-org-store-nas-link)

(add-to-list 'org-modules 'org-id)
(setq org-id-link-to-org-use-id 'create-if-interactive
      org-link-file-path-type 'relative)

(defun alc-org-delete-link ()
  "Delete an Org link by replacing it with its description, or its address if
it has none."
  ;; https://emacs.stackexchange.com/a/10714
  (interactive)
  (if (org-in-regexp org-link-bracket-re 1)
      (save-excursion
        (let ((remove (list (match-beginning 0) (match-end 0)))
              (description
               (if (match-end 2)
                   (org-match-string-no-properties 2)
                 (org-match-string-no-properties 1))))
          (apply 'delete-region remove)
          (insert description)))))

;; * Getting Things Done: todos, agenda, capture

(add-to-list 'org-modules 'org-habit t)
(setq org-habit-graph-column 100)

(setq org-treat-S-cursor-todo-selection-as-state-change nil
      org-treat-insert-todo-heading-as-state-change t
      org-confirm-babel-evaluate nil
      org-use-fast-todo-selection 'expert
      org-log-into-drawer t
      org-log-reschedule 'time
      ;; Recursive statistics cookies
      org-hierarchical-todo-statistics nil
      ;; Block DONE state on parent if a child isn't DONE
      org-enforce-todo-dependencies t
      org-provide-todo-statistics '("MAYB" "TODO" "PROG" "WAIT")
      ;; Do not dim DONE items
      org-fontify-done-headline nil)

;; Workflow tags
(setq alc-org-next-tag "next"
      alc-org-project-tag "project"
      alc-org-routine-tag "routine")

(add-to-list 'org-tag-alist `(,alc-org-project-tag . nil))
(add-to-list 'org-tag-alist `(,alc-org-next-tag . nil))
(add-to-list 'org-tag-alist `(,alc-org-routine-tag . nil))
(add-to-list 'org-tags-exclude-from-inheritance alc-org-project-tag)
(add-to-list 'org-tags-exclude-from-inheritance alc-org-next-tag)
(add-to-list 'org-tags-exclude-from-inheritance alc-org-routine-tag)

;; Task types are deliberately local properties: child tasks may represent
;; dependencies of a different type.
(add-to-list 'org-global-properties '("TYPE_ALL" . "buy clean"))

(setq org-todo-keywords
      '((sequence "TODO(t!)"
                  "MAYB(m!)"
                  "PROG(p!)"
                  "OPEN(o!)"
                  "WAIT(w@/!)"
                  "HOLD(h@/!)"
                  "|"
                  "DONE(d!)"
                  "GIVN(g@)"
                  "CNCL(c@)")))

(defface alc-org-mayb-kwd
  '((t (:weight bold :foreground "dark red")))
  "Face used to display tasks that might never be worked on.")

(defface alc-org-todo-kwd
  '((t (:weight bold :foreground "red")))
  "Face used to display tasks yet to be worked on.")

(defface alc-org-open-kwd
  '((t (:weight bold :foreground "royal blue")))
  "Face used to display tasks yet to be worked on.")

(defface alc-org-prog-kwd
  '((t (:weight bold :foreground "orange")))
  "Face used to display tasks in progress.")

(defface alc-org-done-kwd
  '((t (:weight bold :foreground "forest green")))
  "Face used to display done tasks.")

(setq org-todo-keyword-faces
      '(("MAYB" . alc-org-mayb-kwd)
        ("OPEN" . alc-org-open-kwd)
        ("TODO" . alc-org-todo-kwd)
        ("PROG" . alc-org-prog-kwd)
        ("WAIT" . alc-org-prog-kwd)
        ("HOLD" . alc-org-prog-kwd)
        ("DONE" . alc-org-done-kwd)
        ("GIVN" . alc-org-done-kwd)
        ("CNCL" . alc-org-done-kwd)))

(defun alc-org-cncl-subtree ()
  "Mark every active task in the current subtree as CNCL.

Headings without a TODO keyword and tasks already in a done state are
left unchanged. Ignore dependency blocking because every active task in
the subtree is being canceled together. When CNCL is configured to
request a note, log only the first active task in the subtree instead of
prompting for every canceled dependency."
  (interactive)
  (save-excursion
    (org-back-to-heading t)
    (let (tasks log-task)
      ;; `/!' matches active TODO entries only. Pushing each match
      ;; means descendants are visited before their parents below.
      (org-map-entries
       (lambda ()
         (push (point-marker) tasks))
       "/!" 'tree)
      (setq log-task (car (last tasks)))
      (unwind-protect
          (let ((org-inhibit-blocking t))
            (dolist (task tasks)
              (goto-char task)
              (let ((org-inhibit-logging
                     (or org-inhibit-logging
                         (not (eq task log-task)))))
                (org-todo "CNCL"))))
        (mapc (lambda (task)
                (set-marker task nil))
              tasks)))))

(add-to-list 'org-speed-commands '("x" . alc-org-cncl-subtree))

;; ** Scheduling history

(setf (alist-get 'schedule org-log-note-headings)
      "Scheduled to %s on %t"
      (alist-get 'delschedule org-log-note-headings)
      "Unscheduled from %S on %t")

(defun alc-org-log-initial-schedule (org-schedule-function &rest arguments)
  "Log the first schedule set by ORG-SCHEDULE-FUNCTION.
ARGUMENTS are the arguments originally passed to `org-schedule'."
  (let ((entry-marker (point-marker))
        (old-schedule (org-entry-get nil "SCHEDULED")))
    (unwind-protect
        (prog1 (apply org-schedule-function arguments)
          (when (and org-log-reschedule
                     (not old-schedule)
                     (buffer-live-p (marker-buffer entry-marker)))
            (with-current-buffer (marker-buffer entry-marker)
              (save-excursion
                (goto-char entry-marker)
                (let ((new-schedule (org-entry-get nil "SCHEDULED")))
                  (when new-schedule
                    (org-add-log-setup
                     'schedule new-schedule nil 'time)))))))
      (set-marker entry-marker nil))))

(unless (advice-member-p #'alc-org-log-initial-schedule #'org-schedule)
  (advice-add #'org-schedule :around #'alc-org-log-initial-schedule))

;; ** Capture

(defun alc-org-capture-finalize-task ()
  "Enter TODO and finish its log before finalizing a task capture."
  (save-excursion
    (org-back-to-heading t)
    (unless (org-get-todo-state)
      (org-todo "TODO")
      ;; `org-todo' normally defers this to `post-command-hook', but the
      ;; temporary capture buffer and its log marker are gone by then.
      (when org-log-setup
        (org-add-log-note)))))

;; The default value for `org-directory', `~/org', will be used.
(setq org-capture-templates
      `(;; New task
        ("t" "Capture [t]ask"
         entry
         (file ,alc-org-inbox-file)
         "* %?"
         :prepare-finalize alc-org-capture-finalize-task
         :kill-buffer t)
        ;; New note
        ("n" "Capture [n]ote"
         entry
         (file ,alc-org-inbox-file)
         ,(concat "* Note (taken from %a)\n" "\n" "%?\n")
         :kill-buffer t)))

;; Hacky combination of these SO answers:
;; - https://stackoverflow.com/a/28130043
;; - https://emacs.stackexchange.com/a/9451
(defun alc-org-todo-custom-date (&optional arg)
  "Like org-todo-yesterday, but prompt the user for a date. The
time of change will be 23:59 on that day"
  (interactive "P")
  (cl-flet ((end-of-day (time)
              (encode-time
               (cl-destructuring-bind (s mi h d mo y a b c) (decode-time time)
                 (list 59 59 23 d mo y)))))
    (cl-letf* ((now (current-time))
               (then (end-of-day (org-read-date nil t)))
               (days-diff (- (time-to-days now) (time-to-days then)))
               (hour (nth 2 (decode-time now)))
               (org-extend-today-until (+ 1 (* 24 (- days-diff 1)) hour))
               (org-use-effective-time t)
               (org-read-date-prefer-future nil)
               ((symbol-function #'org-current-effective-time)
                #'(lambda () then)))
	(if (eq major-mode 'org-agenda-mode)
          (org-agenda-todo arg)
        (org-todo arg)))))

;; ** Agenda

(defun alc-org-agenda-switch-to-heading ()
  "Go to the very beginning of corresponding heading, filling the frame."
  (interactive)
  (org-agenda-switch-to)
  (org-back-to-heading t)
  (org-reveal))

(with-eval-after-load 'org-agenda
  (keymap-set org-agenda-mode-map "<tab>" 'alc-org-agenda-switch-to-heading))

(setq org-agenda-format-date "%Y-%m-%d %a"
      org-agenda-prefix-format
      '((agenda . " %i %-16:c%?-12t% s")
        (todo . " %i %-16:c")
        (tags . " %i %-16:c")
        (search . " %i %-16:c"))
      org-agenda-window-setup 'only-window
      org-agenda-restore-windows-after-quit t)

;; I don't want to see these tags in the agenda
(setq org-agenda-hide-tags-regexp (regexp-opt `(,alc-org-next-tag
                                                ,alc-org-project-tag
                                                ,alc-org-routine-tag)))

(defun alc-org-agenda-delete-empty-date-lines ()
  "Delete date-header rows whose configured text is empty."
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (point-min))
      (while (< (point) (point-max))
        (if (and (get-text-property (point) 'day)
                 (looking-at-p "[[:space:]]*$"))
            (delete-region (point) (line-beginning-position 2))
          (forward-line))))))

(defun alc-org-agenda-block-has-entry-p (start end)
  "Return non-nil when the agenda block between START and END has an entry."
  (or (text-property-not-all start end 'org-marker nil)
      (text-property-not-all start end 'org-hd-marker nil)
      ;; Diary-style Org sexps, including computed calendar events, are
      ;; identified by their agenda entry type even when their marker does
      ;; not survive every rendering path.
      (text-property-not-all start end 'type nil)))

(defun alc-org-agenda-delete-empty-blocks ()
  "Delete empty blocks from a non-compact composite agenda."
  (let ((separator-regexp
         (when (characterp org-agenda-block-separator)
           (format "^%s\\{10,\\}[[:space:]]*$"
                   (regexp-quote
                    (char-to-string org-agenda-block-separator))))))
    (when (and separator-regexp (not org-agenda-compact-blocks))
      (let ((inhibit-read-only t)
            (block-end (point-max)))
        ;; Work backwards so deletions do not invalidate earlier positions.
        (save-excursion
          (goto-char (point-max))
          (while (re-search-backward separator-regexp nil t)
            (let ((separator-start (line-beginning-position))
                  (block-start (progn (forward-line) (point))))
              (unless (alc-org-agenda-block-has-entry-p
                       block-start block-end)
                (delete-region separator-start block-end))
              (setq block-end separator-start)
              (goto-char separator-start)))
          (unless (alc-org-agenda-block-has-entry-p (point-min) block-end)
            (goto-char block-end)
            (when (< (point) (point-max))
              (forward-line))
            (delete-region (point-min) (point))))))))

(defun alc-org-skip-subtree-when (func)
  (let ((subtree-end (save-excursion (org-end-of-subtree t))))
    (when (funcall func)
      subtree-end)))

(defun alc-org-skip-entry-when (func)
  (let ((entry-end (org-entry-end-position)))
    (when (funcall func)
      entry-end)))

(add-hook 'org-agenda-finalize-hook #'alc-org-agenda-delete-empty-blocks)
(add-hook 'org-agenda-finalize-hook #'alc-org-agenda-delete-empty-date-lines)

;; Some computed calendar entries are displayed in the agenda

(defun alc-org-diary-sunrise ()
  "Return today's sunrise as a diary entry."
  (replace-regexp-in-string
   "\\(Sunrise [^ ]*\\).*" "\\1"
   (diary-sunrise-sunset)))

(defun alc-org-diary-sunset ()
  "Return today's sunset as a diary entry."
  (replace-regexp-in-string
   ".*\\(unset [^ ]*\\).*(\\(.*\\)" "S\\1 (after \\2"
   (diary-sunrise-sunset)))

(defun alc-org-agenda-skip-astronomical-entry ()
  "Skip a SwanEmacs solar or lunar diary expression at point."
  (when (save-excursion
          (beginning-of-line)
          (looking-at-p
           (concat "%%(\\(?:alc-org-diary-\\(?:sunrise\\|sunset\\)"
                   "\\|diary-lunar-phases\\))")))
    (line-end-position)))

(require 'alc-org-agenda)

;; * Babel

(setq org-babel-clojure-backend 'cider)

(org-babel-do-load-languages
 'org-babel-load-languages
 '((dot . t)
   (lisp . t)
   (plantuml . t)
   (python . t)
   (shell . t)
   (clojure . t)
   (restclient . t)))

(provide 'alc-org-main)
;;; alc-org-main.el ends here
