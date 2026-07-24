;;; roam-send.el --- move the current subtree to another org-roam note -*- lexical-binding: t; -*-

;;   C-c n m  my/roam-send-subtree   move the subtree at point to another note
;;
;; The whole subtree (heading, body, properties, children) is appended to the
;; end of a note chosen via the org-roam picker as a new top-level heading,
;; then deleted from the current buffer. The target's open buffer is reverted
;; so the change shows up immediately.

;;; Code:

(require 'org-roam)
(require 'org)


;;; --- Helpers ----------------------------------------------------------------

(defun my/roam--promote-stars (text delta)
  "Return a copy of TEXT with every headline promoted by DELTA levels.
A heading already at level 1 stays at level 1; relative structure is kept.
Only real headline lines (per `org-heading-regexp') are changed."
  (if (or (null delta) (<= delta 0))
      text
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward org-heading-regexp nil t)
        (let* ((stars (match-string 1))
               (newlen (max 1 (- (length stars) delta))))
          (replace-match (make-string newlen ?*) nil nil nil 1)))
      (buffer-string))))

(defun my/roam--append-subtree-to-file (file text)
  "Append TEXT to the end of FILE as a new top-level block.
Ensures one blank line of separation before it and a trailing newline."
  (let* ((existing (with-temp-buffer
                     (insert-file-contents file)
                     (buffer-string)))
         (prefix (cond
                  ((string= existing "") "")
                  ((string-match-p "\n[ \t]*\n\\'" existing) "")
                  ((string-match-p "\n\\'" existing) "\n")
                  (t "\n\n")))
         (body (concat text (if (string-match-p "\n\\'" text) "" "\n"))))
    (write-region (concat prefix body) nil file 'append)))


;;; --- Public command ---------------------------------------------------------

;;;###autoload
(defun my/roam-send-subtree (node)
  "Move the current subtree to the end of another org-roam note.
Pick the destination with the org-roam node picker. The whole subtree
\(heading, body, properties drawer and child headings) is appended to the
target note as a new top-level (one-star) heading, then deleted from the
current buffer.

If the target note is already open in some buffer, that buffer is reverted
so the appended heading shows up immediately. The current buffer is left
modified (unsaved), like a normal `org-cut-subtree'; org-roam's database is
refreshed for the target file right away."
  (interactive
   (progn
     (unless (derived-mode-p 'org-mode)
       (user-error "Not in an org buffer"))
     (list (org-roam-node-read))))
  (let* ((src-file    (or (buffer-file-name)
                          (user-error "Current buffer has no file")))
         (target-file (org-roam-node-file node))
         (target-buf  (find-buffer-visiting target-file)))
    (unless target-file
      (user-error "Selected node has no associated file"))
    (when (file-equal-p src-file target-file)
      (user-error "Target note is the current file; pick a different one"))
    (when (and target-buf (buffer-modified-p target-buf))
      (user-error "Target buffer %s has unsaved edits; save or undo it first"
                  (buffer-name target-buf)))
    (save-excursion
      (org-back-to-heading t)
      (let* ((beg (point))
             (end (progn (org-end-of-subtree t t) (point)))
             (level (progn (looking-at org-heading-regexp)
                           (length (match-string 1))))
             (text (buffer-substring-no-properties beg end)))
        (delete-region beg end)
        (let ((promoted (my/roam--promote-stars text (1- level))))
          (my/roam--append-subtree-to-file target-file promoted)
          (when target-buf
            (with-current-buffer target-buf (revert-buffer t t t)))
          (when (fboundp 'org-roam-db-update-file)
            (org-roam-db-update-file target-file))
          (message "Sent subtree to %s"
                   (or (org-roam-node-title node)
                       (file-name-base target-file))))))))


;;; --- Key bindings -----------------------------------------------------------

(with-eval-after-load 'org-roam
  (define-key org-roam-mode-map (kbd "C-c n m") #'my/roam-send-subtree))

(global-set-key (kbd "C-c n m") #'my/roam-send-subtree)

(provide 'roam-send)
;;; roam-send.el ends here
