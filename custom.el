(use-package org-transclusion)
(define-key global-map (kbd "<f12> a") #'org-transclusion-add)
(define-key global-map (kbd "<f12> m") #'org-transclusion-transient-menu)
(define-key global-map (kbd "<f12> i") #'org-transclusion-mode)
(define-key global-map (kbd "<f12> r") #'org-transclusion-remove)

(defun org-transclusion-live-sync-start ()
  "Start live-sync edit on the transclusion at point.
While live-sync is on, before- and after-save-hooks to remove/add
transclusions are also temporarily disabled. This prevents
auto-save from getting in the way of live-sync.
For transclusions of Org elements or a buffer, live-sync works
only on the following elements: center-block, drawer,
dynamic-block, latex-environment, paragraph, plain-list,
quote-block, special-block table, and verse-block.
It is known that live-sync does not work for the other Org
elements: comment-block, export-block, example-block,
fixed-width, keyword, src-block, and property-drawer.
`org-transclusion-live-sync-map' inherits `org-mode-map' and adds
a couple of org-transclusion specific keybindings; namely:
- `org-transclusion-live-sync-paste'
- `org-transclusion-live-sync-exit'
\\{org-transclusion-live-sync-map}
TODO: Support asynchronous transclusions."
  (interactive)
  (if (not (org-transclusion-within-transclusion-p))
      (progn (message (format "Nothing done. Not a translusion at %d" (point)))
             nil)
    ;; Delete the other live-sync and refresh its transclusion
    (when-let* ((deleted-live-sync-ovs (text-clone-delete-overlays))
                (deleted-tc-ov (cadr deleted-live-sync-ovs)))
      (org-transclusion-live-sync-refresh-after-exit deleted-tc-ov))
    (org-transclusion-refresh)
    (let* ((remember-pos (point))
           (ovs (org-transclusion-live-sync-buffers))
           (src-ov (car ovs))
           (tc-ov (cdr ovs))
           (tc-beg (overlay-start tc-ov))
           (tc-end (overlay-end tc-ov)))
      ;; === IMPROVED LENGTH CHECK ===
      (if (not (org-transclusion-live-sync-same-content-p tc-ov src-ov))
          (progn
            (user-error
             (concat
              "No live-sync can be started. "
              "Contents of transclusion and source are not identical"
              (format " - tc: [%s] src: [%s]"
                      (- tc-end tc-beg)
                      (- (overlay-end src-ov) (overlay-start src-ov)))))
            nil)
        (org-transclusion-live-sync-modify-overlays
         (text-clone-set-overlays src-ov tc-ov))
        (org-transclusion-live-sync-display-buffer (overlay-buffer src-ov))
        (goto-char remember-pos)
        (remove-hook 'before-save-hook #'org-transclusion-before-save-buffer t)
        (remove-hook 'after-save-hook #'org-transclusion-after-save-buffer t)
        (with-silent-modifications
          (remove-text-properties (1- tc-beg) tc-end '(read-only)))
        t))))

(defun org-transclusion-live-sync-same-content-p (tc-ov src-ov)
  "Compare ignoring all whitespace differences."
  (let ((tc-content (buffer-substring-no-properties
                     (overlay-start tc-ov) (overlay-end tc-ov)))
        (src-content (with-current-buffer (overlay-buffer src-ov)
                       (buffer-substring-no-properties
                        (overlay-start src-ov) (overlay-end src-ov)))))
    (string= (replace-regexp-in-string "[ \t\n\r]+" "" (string-trim tc-content))
             (replace-regexp-in-string "[ \t\n\r]+" "" (string-trim src-content)))))
	     

(defun toggle-window-split ()
  (interactive)
  (if (= (count-windows) 2)
      (let* ((this-win-buffer (window-buffer))
             (next-win-buffer (window-buffer (next-window)))
             (this-win-edges (window-edges (selected-window)))
             (next-win-edges (window-edges (next-window)))
             (this-win-top (nth 1 this-win-edges))
             (next-win-top (nth 1 next-win-edges))
             (horizontal (= this-win-top next-win-top)))
        (delete-other-windows)
        (let ((first-win (selected-window)))
          (if horizontal
              (split-window-below)
            (split-window-right))
          (set-window-buffer (next-window) next-win-buffer)))
    (message "Works only with exactly two windows.")))

;; Bind it to a convenient shortcut, like C-c t
(global-set-key (kbd "C-c t") 'toggle-window-split)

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

