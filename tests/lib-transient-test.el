;;; lib-transient-test.el --- Journal cleanup -*- lexical-binding: t; -*-

(require 'ert)
(require 'ert-x)
(require 'lib-org-archive-hierarchical)
(require 'lib-transient)
(defvar ORG-PATH)

(ert-deftest journal-cleanup-removes-only-empty-journals ()
  (ert-with-temp-directory root
    (let ((ORG-PATH root)
          (create-lockfiles nil)
          (default-directory (expand-file-name "denote/daily/" root))
          (org-archive-location "%s_archive::* Archive")
          (header "#+title: Today\n#+date: [2026-04-01 Wed]\n#+filetags: :journal:\n#+identifier: 20260401T090000\n#+startup: indent\n\n"))
      (make-directory default-directory t)
      (with-temp-file "archived__journal.org" (insert header "* Last entry\nRead three pages.\n"))
      (with-current-buffer (find-file-noselect "archived__journal.org")
        (goto-char (point-min))
        (re-search-forward "^\\* Last entry")
        (org-archive-subtree-hierarchical)
        (save-buffer)
        (kill-buffer))
      (with-temp-file "entry__journal.org" (insert header "A quiet day.\n"))
      (with-temp-file "draft__journal.org" (insert header))
      (let ((draft (find-file-noselect "draft__journal.org")))
        (unwind-protect
            (progn
              (with-current-buffer draft
                (goto-char (point-max))
                (insert "Still writing"))
              (journal-options '("delete"))
              (should-not (file-exists-p "archived__journal.org"))
              (with-temp-buffer
                (insert-file-contents "archived__journal.org_archive")
                (should (search-forward "Read three pages." nil t)))
              (should (file-exists-p "entry__journal.org"))
              (should (file-exists-p "draft__journal.org"))
              (with-current-buffer draft
                (should (string-suffix-p "Still writing" (buffer-string)))))
          (when (buffer-live-p draft)
            (with-current-buffer draft (set-buffer-modified-p nil) (kill-buffer))))))))
