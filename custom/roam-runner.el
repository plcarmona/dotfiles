;;; roam-runner.el --- dispatch agent-note TODOs to opencode -*- lexical-binding: t; -*-

;;   C-c n a  my/roam-runner-run   run the roam-runner agent on this note's tasks
;;
;; Launches `opencode' (the agent named by `my/roam-runner-agent') against this
;; note's agent TODO tasks. Customization lives under the shared `my-roam'
;; group (defined in `roam-nav.el').

;;; Code:

(require 'org-roam)
(require 'org)


;;; --- Customization ----------------------------------------------------------

(defcustom my/roam-runner-directory (expand-file-name "~/roam")
  "Working directory passed to `opencode --dir' for roam-runner."
  :type 'string
  :group 'my-roam)

(defcustom my/roam-runner-agent "roam-runner"
  "opencode agent name that executes org-roam agent-notes."
  :type 'string
  :group 'my-roam)


;;; --- Helpers ----------------------------------------------------------------

(defun my/roam-runner--todo-at-point ()
  "Heading text if point is on an open TODO whose subtree has an agent:: link.
Returns nil otherwise. If the heading itself contains bracket links, only the
text before the first link is returned (so the runner can locate the heading)."
  (when (derived-mode-p 'org-mode)
    (let* ((elem (org-element-at-point))
           (todo (org-element-property :todo-keyword elem))
           (raw  (org-element-property :raw-value elem)))
      (when (and todo (member todo org-not-done-keywords) raw
                 (save-excursion
                   (save-restriction
                     (org-narrow-to-subtree)
                     (and (re-search-forward "\\[\\[id:" nil t)
                          (re-search-forward "agent::" nil t)))))
        (string-trim (replace-regexp-in-string "\\[\\[.*\\'" "" raw))))))

(defun my/roam-runner--snapshot (&optional task-file)
  "Hash file path -> mtime (float seconds) for every .org file under
`my/roam-runner-directory', plus TASK-FILE itself (even if it lives outside
that directory). Cheap snapshot to detect what the runner wrote."
  (let ((h (make-hash-table :test 'equal))
        (dir (expand-file-name my/roam-runner-directory)))
    (dolist (f (directory-files-recursively dir "\\.org\\'"))
      (unless (string-prefix-p ".#" (file-name-nondirectory f))
        (puthash f (float-time (file-attribute-modification-time
                                (file-attributes f))) h)))
    (when (and task-file (file-exists-p task-file))
      (puthash task-file (float-time (file-attribute-modification-time
                                      (file-attributes task-file))) h))
    h))

(defun my/roam-runner--revert-changed (snapshot)
  "After a run, revert every open buffer visiting a .org whose mtime grew
since SNAPSHOT. Returns the list of changed file paths (for messaging).
Buffers with unsaved user edits are left alone (and warned about)."
  (let (changed)
    (maphash
     (lambda (file old-mtime)
       (let ((new-mtime (float-time (file-attribute-modification-time
                                     (file-attributes file)))))
         (when (> new-mtime old-mtime)
           (push file changed)
           (when-let ((buf (find-buffer-visiting file)))
             (with-current-buffer buf
               (if (buffer-modified-p)
                   (message "roam-runner: %s changed on disk; buffer has unsaved edits — not reverted"
                            (file-name-nondirectory file))
                 (revert-buffer t t t)))))))
     snapshot)
    (nreverse changed)))

(defun my/roam-runner--project-root (file)
  "Best-effort project root for FILE, or nil.
Tries project.el, then a `.git'/`.jj' marker walk-up, so it works for both
git and jj repos without depending on vc-jj support."
  (let* ((dir (file-name-directory (expand-file-name file)))
         (proj (and (fboundp 'project-current)
                    (condition-case nil
                        (let ((default-directory dir)
                              (p (project-current nil)))
                          (and p (fboundp 'project-root)
                               (expand-file-name (project-root p))))
                      (error nil)))))
    (or proj
        (locate-dominating-file dir ".git")
        (locate-dominating-file dir ".jj"))))

(defun my/roam-runner--work-dir (file)
  "Return the opencode `--dir' to use for task-note FILE.
- If FILE is inside `my/roam-runner-directory', use it (so procedural agents
  like dailylog keep their expected cwd).
- Else, if FILE is inside a detectable project (git/jj), use that project's
  root — giving the runner project-wide scope for notes outside roam.
- Else, use FILE's own directory."
  (let ((file (expand-file-name file))
        (roam-dir (expand-file-name my/roam-runner-directory)))
    (if (string-prefix-p (file-name-as-directory roam-dir) file)
        roam-dir
      (or (my/roam-runner--project-root file)
          (file-name-directory file)))))


;;; --- Public command ---------------------------------------------------------

;;;###autoload
(defun my/roam-runner-run (&optional arg)
  "Launch the roam-runner agent on this note's agent TODO tasks.
If point is on an open * TODO whose subtree contains an `agent::' id-link,
run only that task. Otherwise run every agent TODO in the note.
With a prefix ARG (\\[universal-argument]), force \"run all\".
Asynchronous: saves the buffer, runs opencode in the background, and on
completion reverts every org buffer whose file the runner changed (including
cross-file outputs like the daily note), then messages which files were written."
  (interactive "P")
  (let ((file (or (buffer-file-name)
                  (user-error "Buffer has no associated file"))))
    ;; Save the buffer's raw content WITHOUT running save-hooks (org-babel
    ;; tangle, format-on-save, etc.), which can hang/freeze emacs on heavy
    ;; files like a literate init. Normal C-x C-s still runs all hooks.
    (let ((before-save-hook nil)
          (after-save-hook nil)
          (write-contents-functions nil)
          (write-file-functions nil))
      (save-buffer))
    (let* ((heading   (and (not arg) (my/roam-runner--todo-at-point)))
           (msg       (if heading
                          (format "run only the TODO '%s' in file %s" heading file)
                        (format "run all agent tasks in file %s" file)))
           (work-dir  (my/roam-runner--work-dir file))
           (snapshot  (my/roam-runner--snapshot file))
           (proc (make-process
                  :name "roam-runner"
                  :buffer (generate-new-buffer " *roam-runner*")
                  :command (list "opencode" "run"
                                 "--agent" my/roam-runner-agent
                                 "--dir"   work-dir
                                 msg)
                  :noquery t
                  :sentinel
                  (lambda (p _event)
                    (when (memq (process-status p) '(exit signal))
                      (let ((changed (my/roam-runner--revert-changed snapshot)))
                        (message "roam-runner: finished (exit %s)%s"
                                 (process-exit-status p)
                                 (if changed
                                     (format "; wrote %d: %s"
                                             (length changed)
                                             (mapconcat #'file-name-nondirectory changed ", "))
                                   ""))))))))
      (set-process-query-on-exit-flag proc nil)
      (message "roam-runner: launching %s …"
               (if heading "this TODO" "all agent tasks")))))


;;; --- Key bindings -----------------------------------------------------------

(with-eval-after-load 'org-roam
  (define-key org-roam-mode-map (kbd "C-c n a") #'my/roam-runner-run))

(global-set-key (kbd "C-c n a") #'my/roam-runner-run)

(provide 'roam-runner)
;;; roam-runner.el ends here
