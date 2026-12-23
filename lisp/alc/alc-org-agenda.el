;;; alc-org-agenda.el --- SwanEmacs agenda views -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded by alc-org after configuring the shared workflow and calendar.
;; Resolve date-dependent blocks when the user opens a view.

;;; Code:

;; * Machinery

(defun alc-org-agenda-block-definition (name)
  "Return the resolved Org agenda block definition named NAME."
  (let* ((definition (copy-sequence
                      (or (alist-get name alc-org-agenda-block-definitions)
                          (error "Unknown Org agenda block: %s" name))))
         (block-function (plist-get definition :block-function)))
    (when block-function
      (setq definition
            (plist-put definition :block (funcall block-function))))
    definition))

(defun alc-org-agenda-block-form (name)
  "Return the agenda form for block NAME."
  (let ((definition (alc-org-agenda-block-definition name)))
    (pcase (plist-get definition :renderer)
      ('org-ql
       (require 'org-ql-search)
       `(org-ql-block ',(plist-get definition :query)
                      ((org-ql-block-header
                        ,(plist-get definition :title)))))
      ('agenda (plist-get definition :block))
      (renderer
       (error "Unknown Org agenda block renderer: %s" renderer)))))

(defun alc-org-agenda-view-definition (name)
  "Return the explicit or block-synthesized Org agenda view named NAME."
  (or (alist-get name alc-org-agenda-view-definitions)
      (let ((block (alist-get name alc-org-agenda-block-definitions)))
        (when (plist-get block :view)
          (list :title (plist-get block :title)
                :blocks (list name))))
      (error "Unknown Org agenda view: %s" name)))

(defun alc-org-agenda-open-view (name)
  "Open the named Org agenda view NAME."
  (let* ((org-agenda-buffer-name org-agenda-buffer-name)
         (view (alc-org-agenda-view-definition name))
         (title (plist-get view :title))
         (blocks (plist-get view :blocks)))
    (unless blocks
      (error "Org agenda view has no blocks: %s" name))
    (org-agenda-run-series
     title (list (mapcar #'alc-org-agenda-block-form blocks)))))

;; * Blocks

(defun alc-org-agenda-planning-this-month-block ()
  "Return an agenda block for the current calendar month."
  (let* ((decoded (decode-time))
         (month (nth 4 decoded))
         (year (nth 5 decoded))
         (first-day (format "%04d-%02d-01" year month))
         (days (calendar-last-day-of-month month year)))
    `(agenda ""
             ((org-agenda-overriding-header "Planning this month")
              (org-agenda-span ,days)
              (org-agenda-start-day ,first-day)
              (org-agenda-show-all-dates nil)
              (org-agenda-skip-function
               #'alc-org-agenda-skip-astronomical-entry)))))

(defun alc-org-agenda-review-past-week-block ()
  "Return a sparse review block covering the past seven days."
  '(agenda ""
           ((org-agenda-overriding-header "Past seven days")
            (org-agenda-start-day "-6d")
            (org-agenda-span 7)
            (org-agenda-start-on-weekday nil)
            (org-agenda-show-all-dates nil)
            (org-agenda-start-with-log-mode 'only)
            (org-agenda-log-mode-items '(closed state))
            (org-deadline-warning-days 0)
            (org-agenda-skip-function
             #'alc-org-agenda-skip-astronomical-entry))))

(defun alc-org-agenda-review-next-four-weeks-block ()
  "Return a sparse review block covering the next four weeks."
  '(agenda ""
           ((org-agenda-overriding-header "Next four weeks")
            (org-agenda-start-day "0d")
            (org-agenda-span 28)
            (org-agenda-show-all-dates nil)
            (org-agenda-entry-types '(:timestamp :sexp :scheduled))
            (org-agenda-skip-function
             #'alc-org-agenda-skip-astronomical-entry))))

(defun alc-org-agenda-skip-assigned (context)
  "Skip dated, deferred or next actions and entries outside CONTEXT.
A nil CONTEXT selects entries without either review context."
  (or (org-agenda-skip-entry-if 'timestamp)
      (alc-org-skip-entry-when
       (lambda ()
         (let ((tags (org-get-tags)))
           (or (member (org-get-todo-state) '("HOLD" "WAIT"))
               (member alc-org-next-tag tags)
               (if context
                   (not (member context tags))
                 (or (member "@computer" tags) (member "@outside" tags)))))))))

(defconst alc-org-agenda-block-definitions
  '(;; Past-week review: a sparse view of logged task activity.
    (review-past-week
     :title "Past seven days"
     :renderer agenda
     :block-function alc-org-agenda-review-past-week-block)
    (events-this-month
     :title "Events this month"
     :view t
     :renderer agenda
     :block (agenda ""
                    ((org-agenda-overriding-header "Events this month")
                     (org-agenda-entry-types '(:timestamp :sexp))
                     (org-agenda-span 'month)
                     (org-agenda-dim-blocked-tasks nil))))
    (unassigned
     :renderer agenda
     :block (todo ""
                  ((org-agenda-overriding-header "Unscheduled")
                   (org-agenda-skip-function
                    '(alc-org-agenda-skip-assigned nil)))))
    (at-computer
     :renderer agenda
     :block (todo ""
                  ((org-agenda-overriding-header "Unscheduled - @computer")
                   (org-agenda-skip-function
                    '(alc-org-agenda-skip-assigned "@computer")))))
    (outside
     :renderer agenda
     :block (todo ""
                  ((org-agenda-overriding-header "Unscheduled - @outside")
                   (org-agenda-skip-function
                    '(alc-org-agenda-skip-assigned "@outside")))))
    ;; Purchases: actionable items recorded as things to buy.
    (purchases
     :title "Purchases"
     :view t
     :renderer org-ql
     :query (and (todo)
                 (property "TYPE" "buy")))
    ;; In progress: active tasks that are not project headings.
    (in-progress
     :title "In progress"
     :renderer agenda
     :block (tags-todo "-project/PROG"
                       ((org-agenda-overriding-header "In progress"))))
    ;; Next actions: unscheduled TODO items tagged as next actions.
    (next-actions
     :title "Next actions"
     :view t
     :renderer agenda
     :block (tags-todo "next/TODO"
                       ((org-agenda-overriding-header "Next actions")
                        (org-agenda-skip-function
                         '(org-agenda-skip-entry-if 'scheduled)))))
    ;; Current projects: actionable project headings.
    (current-projects
     :title "Current projects"
     :view t
     :renderer agenda
     :block (tags-todo "project"
                       ((org-agenda-overriding-header "Current projects"))))
    ;; Waiting: tasks that depend on something else happening.
    (waiting
     :title "Waiting for something"
     :renderer agenda
     :block (todo "WAIT"
                  ((org-agenda-overriding-header "Waiting for something"))))
    ;; On hold: deliberately paused tasks.
    (on-hold
     :title "On hold"
     :renderer agenda
     :block (todo "HOLD"
                  ((org-agenda-overriding-header "On hold"))))
    ;; Maybe: deferred ideas that have not been committed to.
    (maybe
     :title "Maybe"
     :renderer agenda
     :block (todo "MAYB"
                  ((org-agenda-overriding-header "Maybe"))))
    ;; Inbox: unprocessed captured tasks.
    (inbox
     :title "Inbox"
     :view t
     :renderer agenda
     :block (tags-todo "inbox"
                       ((org-agenda-overriding-header "Inbox"))))
    ;; Past events: unfinished events whose active timestamps have passed.
    (past-events
     :title "Past events"
     :renderer org-ql
     :query (and (todo)
                 (not (todo "WAIT" "HOLD"))
                 (not (scheduled))
                 (not (deadline))
                 (ts-active :to -1)))
    ;; Events today: today's timestamps and computed calendar events.
    (events-today
     :title "Events today"
     :renderer agenda
     :block (agenda ""
                    ((org-agenda-overriding-header "Events today")
                     (org-agenda-span 'day)
                     (org-agenda-use-time-grid nil)
                     (org-agenda-entry-types '(:timestamp :sexp))
                     (org-agenda-skip-function
                      '(org-agenda-skip-entry-if
                        'deadline
                        'todo '("WAIT" "HOLD" "DONE" "GIVN" "CNCL"))))))
    ;; Upcoming events: a condensed view of the week to come.
    (upcoming-events
     :title "Upcoming events"
     :renderer agenda
     :block (agenda ""
                    ((org-agenda-overriding-header "Upcoming events")
                     (org-agenda-start-day "+1d")
                     (org-agenda-span 7)
                     (org-agenda-start-on-weekday nil)
                     (org-agenda-show-all-dates nil)
                     (org-agenda-use-time-grid nil)
                     (org-agenda-entry-types '(:timestamp :sexp))
                     (org-agenda-files
                      (remove alc-org-calendar-file org-agenda-files))
                     (org-agenda-skip-function
                      '(org-agenda-skip-entry-if
                        'deadline
                        'todo '("WAIT" "HOLD" "DONE" "GIVN" "CNCL"))))))
    ;; Scheduled today: actionable tasks explicitly scheduled for today.
    (scheduled-today
     :title "Scheduled today"
     :renderer agenda
     :block (agenda ""
                    ((org-agenda-overriding-header "Scheduled today")
                     (org-agenda-span 'day)
                     (org-agenda-entry-types '(:scheduled))
                     (org-agenda-skip-function
                      '(or (org-agenda-skip-entry-if
                            'todo '("WAIT" "HOLD" "DONE" "GIVN" "CNCL"))
                           (alc-org-skip-subtree-when
                            #'(lambda ()
                                (equal (org-entry-get nil "TYPE")
                                       "clean"))))))))
    ;; Cleaning: today's scheduled tasks classified as cleaning.
    (cleaning
     :title "Cleaning tasks"
     :view t
     :renderer agenda
     :block (agenda ""
                    ((org-agenda-overriding-header "Cleaning tasks")
                     (org-agenda-span 'day)
                     (org-agenda-time-grid nil)
                     (org-agenda-skip-function
                      '(alc-org-skip-subtree-when
                        #'(lambda ()
                            (not (equal (org-entry-get nil "TYPE")
                                        "clean"))))))))
    ;; Upcoming deadlines: actionable deadlines in the warning window.
    (upcoming-deadlines
     :title "Upcoming deadlines"
     :renderer agenda
     :block (agenda ""
                    ((org-agenda-overriding-header "Upcoming deadlines")
                     (org-agenda-format-date "")
                     (org-agenda-span 'day)
                     (org-agenda-entry-types '(:deadline))
                     (org-deadline-warning-days 28)
                     (org-agenda-time-grid nil)
                     (org-agenda-sorting-strategy '(deadline-up))
                     (org-agenda-skip-function
                      '(org-agenda-skip-entry-if
                        'todo '("DONE" "GIVN" "CNCL"))))))
    ;; Planning this month: a sparse agenda for the current calendar month.
    (planning-this-month
     :title "Planning this month"
     :view t
     :renderer agenda
     :block-function alc-org-agenda-planning-this-month-block)
    ;; Next-four-weeks review: a sparse forward look at planned work.
    (review-next-four-weeks
     :title "Next four weeks"
     :renderer agenda
     :block-function alc-org-agenda-review-next-four-weeks-block))
  "Reusable blocks for Org agenda views in SwanEmacs.
Blocks marked with `:view t' also provide an implicit one-block view.")

;; * Views

(defconst alc-org-agenda-view-definitions
  '(;; Events: overdue, current, and near-future events in one timeline.
    (events
     :title "Events"
     :blocks (past-events events-today upcoming-events))
    (unscheduled
     :title "Unscheduled by context"
     :blocks (unassigned at-computer outside on-hold))
    ;; GTD: the operational view for events and actionable work.
    (gtd
     :title "Get Things Done"
     :blocks (past-events
              events-today
              upcoming-events
              scheduled-today
              in-progress
              upcoming-deadlines
              waiting
              inbox
              next-actions))
    ;; Weekly review: a retrospective and forward-looking system check.
    (weekly-review
     :title "Weekly review"
     :blocks (review-past-week
              inbox
              in-progress
              current-projects
              next-actions
              waiting
              on-hold
              maybe
              upcoming-deadlines
              review-next-four-weeks)))
  "Named arrangements of Org agenda blocks available in SwanEmacs.")

;; * Dispatcher

(setq org-agenda-custom-commands
      `(("g" "Get Things Done" alc-org-agenda-open-view 'gtd)
        ("r" "Weekly review" alc-org-agenda-open-view 'weekly-review)
        ("c" "Cleaning tasks" alc-org-agenda-open-view 'cleaning)
        ("u" "Unscheduled by context" alc-org-agenda-open-view 'unscheduled)
        ("v" "Events this month" alc-org-agenda-open-view 'events-this-month)
        ("p" . "Planning")
        ("pg" "Get Things Done" alc-org-agenda-open-view 'gtd)
        ("pr" "Weekly review" alc-org-agenda-open-view 'weekly-review)
        ("pp" "Purchases" alc-org-agenda-open-view 'purchases)
        ("pc" "Current projects" alc-org-agenda-open-view 'current-projects)
        ("pn" "Next actions" alc-org-agenda-open-view 'next-actions)
        ("pi" "Inbox" alc-org-agenda-open-view 'inbox)
        ("pe" "Events" alc-org-agenda-open-view 'events)
        ("pl" "Cleaning tasks" alc-org-agenda-open-view 'cleaning)
        ("pm" "Planning this month" alc-org-agenda-open-view
         'planning-this-month)))

(provide 'alc-org-agenda)
;;; alc-org-agenda.el ends here
