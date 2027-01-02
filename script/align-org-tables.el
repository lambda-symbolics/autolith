;;; Align the tables in tracked Org files.  -*- lexical-binding: t; -*-

(require 'org)
(require 'org-element)
(require 'org-table)

(defun autolith-org-table-start (table)
  "Return the first row of an Org TABLE, after any caption or name."
  (when (eq (org-element-property :type table) 'org)
    (org-element-property :post-affiliated table)))

(defun autolith-align-org-tables (file check)
  "Align tables in FILE.  If CHECK is non-nil, only report changes."
  (with-temp-buffer
    (insert-file-contents file)
    (org-mode)
    (let ((starts (org-element-map (org-element-parse-buffer 'element)
                      'table #'autolith-org-table-start))
          (changed 0))
      ;; Work backwards so that earlier positions are valid after each edit.
      (dolist (start (nreverse starts))
        (goto-char start)
        (let ((cells (org-table-to-lisp))
              (text (buffer-substring-no-properties start (org-table-end))))
          (org-table-align)
          (goto-char start)
          (unless (equal cells (org-table-to-lisp))
            (error "Cell contents changed in %s:%d" file (line-number-at-pos)))
          (unless (equal text (buffer-substring-no-properties start (org-table-end)))
            (setq changed (1+ changed)))))
      (when (> changed 0)
        (message "%s: %d" file changed)
        (unless check
          (write-region (point-min) (point-max) file nil 'silent)))
      changed)))

(unless (or (null argv) (equal argv '("--check")))
  (user-error "Usage: emacs -Q --script script/align-org-tables.el [--check]"))

(let* ((check (member "--check" argv))
       (files (process-lines "git" "-c" "core.quotePath=false" "ls-files" "--" "*.org"))
       (changed 0))
  (dolist (file files)
    (setq changed (+ changed (autolith-align-org-tables file check))))
  (message "Org files checked: %d. Tables %s: %d."
           (length files) (if check "to align" "aligned") changed)
  (kill-emacs (if (and check (> changed 0)) 1 0)))
