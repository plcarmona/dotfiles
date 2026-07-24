(setq org-roam-completion-everywhere t)
(global-set-key (kbd "C-c n c x") 'completion-at-point)


(defun org-duplicate-last-src-header ()
  "Copy the most recent #+begin_src header line (with all its properties)
and insert it at point, ready for a new block."
  (interactive)
  (let ((header-re "^[ \t]*#\\+begin_src[ \t]+.*$")
        header-line)
    (save-excursion
      (when (re-search-backward header-re nil t)
        (setq header-line (thing-at-point 'line t))
        (when header-line
          (goto-char (point-max))  ; safety: don't insert mid-line
          (insert "\n" (string-trim header-line) "\n\n#+end_src\n")))))
    (unless header-line
      (user-error "No #+begin_src header found above point")))

(global-set-key (kbd "C-s-<return>") '(lambda ()
				      (interactive)
				      (start-process "alacritty" nil "alacritty" "--working-directory" (expand-file-name default-directory))))


(setq org-link-color "#ff0000") ; Set the color of links to red

(defun subtree-to-note ()
"Replace the current subtree with a link to a new note containing its content."
(interactive)
(let* ((title (org-get-heading t t t t))
       ;; Get the full subtree *without* the leading stars (cleaner)
       (subtree (org-with-wide-buffer
                 (org-back-to-heading t)
                 (buffer-substring-no-properties
                  (point) (org-end-of-subtree t t))))
       (node (org-roam-node-create :title title)))

  (org-cut-subtree)
  (insert (format "[[roam:%s][%s]]" title title))

  (org-roam-capture-
   :node node
   :templates `(("d" "default" plain
                 ,(concat subtree "\n\n%?")   ; ← content goes here
                 :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                                    "#+title: ${title}\n\n")
                 :immediate-finish t)))))

(global-set-key (kbd "C-c n c s") 'subtree-to-note)

(defun delete-this-file ()
"Delete the current file and kill the buffer."
(interactive)
(delete-file (buffer-file-name))
(kill-buffer))
(global-set-key (kbd "C-c n d f") 'delete-this-file)

;; Install ob-mermaid from MELPA
(use-package ob-mermaid
  :ensure t
  :config
  ;; Set path to mmdc if it is not in your system PATH environment variable
  ;; (setq ob-mermaid-cli-path "/usr/local/bin/mmdc")
  )

;; Enable mermaid evaluation in Org-babel
(org-babel-do-load-languages
 'org-babel-load-languages
 '((mermaid . t)))

(defun my/after-org-open-at-point-fn (&rest _args)
  "Custom code to run after opening a link or element at point."
  (delete-other-windows)  ; Close all other windows
  (message "Successfully followed link or element!"))

(advice-add 'org-open-at-point :after #'my/after-org-open-at-point-fn)
(global-set-key (kbd "C-c C-o") 'org-open-at-point)
;; go to ~/.emacs.d/dotfiles/custom.org
(global-set-key (kbd "<f12> c") 
		  (lambda ()
		    (interactive)
		    (find-file "~/.emacs.d/dotfiles/custom.org")))

