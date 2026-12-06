;; lib-transient.el --- Initialize org	-*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(defun journal-options (&optional args)
  "Perform various journal-related actions based on ARGS.

This function allows you to open specific journal files or perform
other journal-related actions. ARGS should be a list of arguments
that can include:

- \"journal.org\": Open the main journal file.
- \"today\": Open today's journal file.
- \"yesterday\": Open yesterday's journal file.
- \"delete\": Delete archived daily log files.

The files are located in the directory specified by `file-path-prefix`."
  (interactive (list (transient-args 'journal-transient)))
  (let ((file-path-prefix (concat ORG-PATH "/denote/daily/")))
    (cond ((member "journal.org" args)
           (find-file (concat file-path-prefix (car args))))
          ((member "delete" args)
           (delete-archived-daily-log-files file-path-prefix)))))

(defun delete-archived-daily-log-files (directory)
  "Delete all archived daily log files in DIRECTORY that match the pattern `__journal.org` if they have no content."
  (let ((deleted-files
         (cl-loop for file in (directory-files directory t "__journal\\.org$")
                  for tree = (with-temp-buffer
                               (insert-file-contents file)
                               (org-element-parse-buffer))
                  for headlines = (org-element-map tree 'headline 'identity)
                  for buffer = (find-buffer-visiting file)
                  when (zerop (length headlines))
                  do (delete-file file)
                  and do (when buffer (kill-buffer buffer))
                  and collect (file-name-nondirectory file))))
    (when deleted-files
      (message "Deleted archived daily log files: %s" (string-join deleted-files ", ")))))

(defun browse-path (&optional args)
  "Browse files from the repositories cloned by `straight', using `fd'.
ARGS should be a list where the first element is the path to the repositories."
  (interactive (list (transient-args 'emacs-access-transient)))
  (let* ((key (car args))
         (repopath (cond
                    ((string-equal key "agenda") (concat ORG-PATH "/agenda/"))
                    ((string-equal key "books") (concat ORG-PATH "/bib/files"))
                     (t (expand-file-name key))))
         (files (process-lines "fd" "--no-ignore-vcs" "." "--base-directory" repopath))
         (file (completing-read "Find file: " files nil t)))
    (find-file (file-name-concat repopath file))))

;;;; provide
(provide 'lib-transient)
;;; lib-transient.el ends here.
