;;; alc-modeline.el --- Custom Powerline theme -*- lexical-binding: t; -*-

;;; Commentary:

;; Display the current workspace, buffer and editing details in a
;; Powerline-based modeline.

;;; Code:

(defconst alc-perspective-icon
  (when (image-type-available-p 'xpm)
    (propertize " " 'display
                (create-image
                 "/* XPM */
static char *eye[] = {
\"15 9 2 1\",
\"  c None\",
\". c #ffffff\",
\"     .....     \",
\"   ..     ..   \",
\"  .   ...   .  \",
\" .   .....   . \",
\".    .....    .\",
\" .   .....   . \",
\"  .   ...   .  \",
\"   ..     ..   \",
\"     .....     \"};"
                 'xpm t :ascent 'center)))
  "Reusable eye bitmap to avoid emoji font lookup in the modeline.")

(defun alc-perspective-mode-line ()
  "Show an eye icon and the current perspective's short name."
  (when (and persp-mode (persp-curr))
    (concat (when (and alc-perspective-icon (display-images-p))
              (concat alc-perspective-icon " "))
            (alc-perspective-label (persp-current-name)))))

(defun alc-mode-line-buffer-name ()
  "Omit the perspective suffix on its own scratch buffer."
  (if (and persp-mode (equal (buffer-name) (persp-scratch-buffer)))
      "*scratch*"
    "%b"))

(defun alc-mode-line-vc ()
  "Show VC status with a branch symbol in place of the Git prefix."
  (when vc-mode
    (replace-regexp-in-string "^ Git[-:]" " ⎇ " vc-mode)))

(defun alc-mode-line-goto-percent (percent)
  "Move to PERCENT of the accessible buffer."
  (interactive "nGo to percentage (0–100): ")
  (unless (<= 0 percent 100)
    (user-error "Enter a percentage from 0 to 100"))
  (push-mark)
  (goto-char (+ (point-min) (round (* percent (- (point-max) (point-min))) 100.0))))

(defun alc-mode-line-major-menu ()
  "Open the current major mode's menu at the mouse."
  (interactive)
  (popup-menu (mouse-menu-major-mode-map) last-input-event))

(defun alc-mode-line-action (help command)
  "Build modeline properties for HELP and COMMAND once at load time."
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1]
                (lambda ()
                  (interactive "@")
                  (call-interactively command)))
    (list command 'local-map map 'mouse-face 'mode-line-highlight
          'help-echo (concat "Mouse-1: " help))))

(defconst alc-mode-line-actions
  (list (alc-mode-line-action "Switch perspective" #'alc-switch-perspective)
        (alc-mode-line-action "Switch project" #'projectile-switch-project)
        (alc-mode-line-action "Switch workspace buffer" #'alc-workspace-buffer)
        (alc-mode-line-action "Open Magit status" #'magit-status)
        (alc-mode-line-action "Open major mode menu" #'alc-mode-line-major-menu)
        (alc-mode-line-action "Go to line" #'goto-line)
        (alc-mode-line-action "Go to percentage" #'alc-mode-line-goto-percent)))

(defun alc-mode-line-button (command format face)
  "Render FORMAT with FACE and the click action for COMMAND."
  (apply #'propertize (powerline-raw format face)
         (alist-get command alc-mode-line-actions)))

(defun alc-powerline ()
  "Group workspace and buffer information on the left, editing details on the right."
  (let* ((active (powerline-selected-window-active))
         (outer (if active 'powerline-active0 'powerline-inactive0))
         (middle (if active 'powerline-active1 'powerline-inactive1))
         (center (if active 'powerline-active2 'powerline-inactive2))
         (left (if (display-graphic-p) #'powerline-wave-left #'powerline-utf-8-left))
         (right (if (display-graphic-p) #'powerline-wave-right #'powerline-utf-8-right))
         (editing (list (alc-mode-line-button 'alc-mode-line-major-menu
                                               '(" " mode-name "%n ") center)
                        (funcall right center middle)
                        (alc-mode-line-button 'goto-line '(" %l:%c ") middle)
                        (funcall right middle outer)
                        (alc-mode-line-button 'alc-mode-line-goto-percent '(" %p ") outer))))
    (concat
     (powerline-render
      (list (powerline-raw " " outer)
            (alc-mode-line-button 'alc-switch-perspective
                                  '((:eval (alc-perspective-mode-line))) outer)
            (alc-mode-line-button 'projectile-switch-project
                                  '((projectile-mode projectile--mode-line)) outer)
            (powerline-raw " " outer)
            (funcall left outer middle)
            (alc-mode-line-button 'alc-workspace-buffer
                                  '(" " (:propertize (:eval (alc-mode-line-buffer-name)) face bold)
                                    (:eval (when (buffer-modified-p) " *"))
                                    (buffer-read-only " RO") " ") middle)
            (funcall left middle center)
            (alc-mode-line-button 'magit-status
                                  '((:eval (alc-mode-line-vc))) center)
            (powerline-raw '("" mode-line-misc-info) center)))
     (powerline-fill center (powerline-width editing))
     (powerline-render editing))))

(use-package powerline
  :straight t
  :demand t
  :config
  (set-face-attribute 'mode-line nil :background "#204a87" :foreground "#ffffff")
  (set-face-attribute 'mode-line-inactive nil :background "#152f52" :foreground "#888888")
  (set-face-attribute 'powerline-active0 nil :background "#204a87")
  (set-face-attribute 'powerline-active1 nil :background "#3165a0")
  (set-face-attribute 'powerline-active2 nil :background "#152f52")
  (set-face-attribute 'powerline-inactive0 nil :background "#152f52")
  (set-face-attribute 'powerline-inactive1 nil :background "#1c395e")
  (set-face-attribute 'powerline-inactive2 nil :background "#102440")
  (setq-default mode-line-format '("%e" (:eval (alc-powerline)))))

(provide 'alc-modeline)
;;; alc-modeline.el ends here
