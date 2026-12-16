;;; export-post.el --- Export one top-level Org post to Jekyll Markdown -*- lexical-binding: t; -*-
(require 'org)
(require 'ox-md)
(require 'json)

(defun blog-preserve-numbered-paragraphs (original rendered)
  "Keep the numeric labels of ORIGINAL when Org exports separate lists in RENDERED."
  (let (numbers)
    (with-temp-buffer
      (insert original)
      (goto-char (point-min))
      (while (re-search-forward "^\\([0-9]+\\)\\. " nil t)
        (push (match-string 1) numbers)))
    (setq numbers (nreverse numbers))
    (let ((index 0))
      (setq rendered
            (replace-regexp-in-string
             "^[0-9]+\\. +\\(.*\\)\\(\n\n\\)?"
             (lambda (m)
               ;; ox-md separates the label from its body with a blank line; keep them adjacent.
               (prog1 (concat (or (nth index numbers) "?") "\\.  " (match-string 1 m)
                              (if (match-beginning 2) "<br>\n" ""))
                 (setq index (1+ index))))
             rendered t t))
      (unless (= index (length numbers))
        (error "Numbered paragraphs changed during export (%d -> %d)"
               (length numbers) index))
      rendered)))

(defun blog-export-post (source posts slug)
  "Export SLUG from SOURCE to POSTS, without exporting sibling headings."
  (unless (string-match-p "\\`[a-z0-9]+\\(-[a-z0-9]+\\)*\\'" slug)
    (error "BLOG_SLUG must use lowercase letters, digits and hyphens: %s" slug))
  (unless (file-readable-p source)
    (error "Cannot read writing.org: %s" source))
  (let (matches title date body)
    (with-temp-buffer
      (insert-file-contents source)
      (setq buffer-file-name source)
      (org-mode)
      (org-map-entries
       (lambda ()
         (when (equal (org-entry-get (point) "BLOG_SLUG") slug)
           (push (list (point) (org-current-level)) matches)))
       nil 'file)
      (unless (= (length matches) 1)
        (error "Expected exactly one heading for slug %s, found %d" slug (length matches)))
      (pcase-let ((`(,position ,level) (car matches)))
        (unless (= level 1)
          (error "Blog posts must be top-level headings: %s" slug))
        (goto-char position)
        (setq title (org-get-heading t t t t)
              date (org-entry-get (point) "BLOG_DATE"))
        (unless (and title (not (string-empty-p title)))
          (error "Post title is empty: %s" slug))
        (unless (and date (string-match
                           "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)\\'" date))
          (error "BLOG_DATE must be YYYY-MM-DD: %s" slug))
        (let* ((year (string-to-number (match-string 1 date)))
               (month (string-to-number (match-string 2 date)))
               (day (string-to-number (match-string 3 date)))
               (timestamp (encode-time 0 0 0 day month year 32400)))
          (unless (equal date (format-time-string "%Y-%m-%d" timestamp 32400))
            (error "Invalid BLOG_DATE: %s" date))
          (when (time-less-p (current-time) timestamp)
            (error "Future BLOG_DATE cannot be published: %s" date)))
        (setq body
              (blog-preserve-numbered-paragraphs
               (buffer-substring-no-properties
                (point) (save-excursion (org-end-of-subtree t t)))
               (org-export-as 'md t nil t
                              '(:with-toc nil :with-author nil :with-date nil))))))
    (let* ((name (format "%s-%s.md" date slug))
           (target (expand-file-name name posts))
           (default-directory (file-name-as-directory (file-name-directory posts))))
      (when (and (file-exists-p target)
                 (not (equal 0 (call-process "git" nil nil nil "diff" "--quiet" "--" target))))
        (error "Existing post has uncommitted changes: %s" target))
      (when (and (file-exists-p target)
                 (not (equal 0 (call-process "git" nil nil nil "ls-files" "--error-unmatch" "--" target))))
        (error "Existing untracked post would be overwritten: %s" target))
      (make-directory posts t)
      (with-temp-file target
        (insert "---\ntitle: " (json-encode-string title) "\n---\n\n" body))
      (princ (format "== Exported: _posts/%s\n" name)))))

(condition-case err
    (let ((args command-line-args-left))
      (unless (= (length args) 3)
        (error "Usage: emacs -Q --script export-post.el SOURCE POSTS SLUG"))
      (apply #'blog-export-post args))
  (error (princ (format "Error: %s\n" (error-message-string err)) 'external-debugging-output)
         (kill-emacs 1)))
;;; export-post.el ends here
