;;; review.el --- Preview Straight updates -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded only by the Justfile.  Resolve branches from the same recipes as
;; straight-merge-all, including explicit branches such as somafm.el's dev.

;;; Code:

(require 'straight)

(defconst alc-straight-review-file
  (expand-file-name "straight-updates.diff" user-emacs-directory))

(defun alc-review-git (&rest args)
  "Insert Git output for ARGS in the current buffer, failing on errors."
  (unless (equal 0 (apply #'process-file "git" nil '(t nil) nil args))
    (error "Git failed in %s: git %s" default-directory (string-join args " "))))

(defun alc-review-git-line (&rest args)
  "Return trimmed Git output for ARGS."
  (with-temp-buffer
    (apply #'alc-review-git args)
    (string-trim (buffer-string))))

(defun alc-review-candidate (pin)
  "Return the pending fast-forward for PIN, or nil if up to date."
  (let* ((repo (car pin))
         (recipe (or (gethash repo straight--repo-cache)
                     (error "No active Straight recipe for %s" repo)))
         (default-directory (straight--repos-dir repo)))
    (straight-vc-git--destructure recipe (remote branch package)
      (let* ((ref (concat "refs/remotes/" remote "/" (or branch "HEAD")))
             (old (alc-review-git-line "rev-parse" "--verify" "HEAD"))
             (new (alc-review-git-line "rev-parse" "--verify" ref)))
        (unless (equal old (cdr pin))
          (error "%s is not at its locked revision" repo))
        (unless (equal old new)
          (unless (equal old (alc-review-git-line "merge-base" old new))
            (error "%s cannot fast-forward to %s" repo ref))
          (unless (string-empty-p (alc-review-git-line "status" "--porcelain"))
            (error "Local changes in %s" repo))
          (list repo old new ref package))))))

(defun alc-review-report ()
  "Insert a preview in lockfile order and return the pending updates."
  (let* ((pins (or (straight--lockfile-read "default.el")
                   (error "Missing Straight lockfile")))
         (updates (delq nil (mapcar #'alc-review-candidate pins))))
    (insert (format "# %d of %d repositories changed\n"
                    (length updates) (length pins)))
    (pcase-dolist (`(,repo ,old ,new ,ref ,_) updates)
      (insert (format "# %s  %s..%s  %s\n" repo old new ref)))
    (pcase-dolist (`(,repo ,old ,new ,_ ,_) updates)
      (let ((default-directory (straight--repos-dir repo)))
        (insert (format "\n### %s  %s..%s\n\n" repo old new))
        (alc-review-git "log" "--no-show-signature" "--format=%H %as %an %s"
                        (concat old ".." new) "--")
        (insert "\n")
        (alc-review-git "diff" "--no-ext-diff" "--no-textconv" "--no-color"
                        "--submodule=short" "--full-index" old new "--")))
    updates))

(defun alc-review-pending (&optional fetch)
  "Write a review file, optionally running FETCH first."
  (when (file-exists-p alc-straight-review-file)
    (delete-file alc-straight-review-file))
  (when (and fetch (straight-fetch-all))
    (error "Some repositories failed to fetch"))
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file alc-straight-review-file
      (alc-review-report))))

(defun alc-review-fetch ()
  "Fetch updates without merging them and write a review file."
  (alc-review-pending t))

(defun alc-review-merge ()
  "Merge only if the preview still matches the fetched updates."
  (let ((reviewed (with-temp-buffer
                    (let ((coding-system-for-read 'utf-8-unix))
                      (insert-file-contents alc-straight-review-file))
                    (buffer-string))))
    (with-temp-buffer
      (let ((updates (alc-review-report)))
        (unless (equal reviewed (buffer-string))
          (error "Updates changed. Run just fetch and review again"))
        (pcase-dolist (`(,repo ,_ ,new ,ref ,package) updates)
          (let ((default-directory (straight--repos-dir repo)))
            (unless (equal new (alc-review-git-line "rev-parse" ref))
              (error "%s moved during the merge" ref))
            (straight-merge-package package)
            (unless (equal new (alc-review-git-line "rev-parse" "HEAD"))
              (error "%s did not reach the reviewed revision" repo))))))))

(provide 'alc-straight-review)
;;; review.el ends here
