(use-package nov
    :mode ("\\.epub\\'" . nov-mode))
(add-to-list 'auto-mode-alist '("\\.epub\\'" . nov-mode))
(setq nov-text-width 180)

(setq nov-text-width t)
(setq visual-fill-column-center-text t)
(add-hook 'nov-mode-hook 'visual-line-mode)
(add-hook 'nov-mode-hook 'visual-fill-column-mode)

(use-package prisma
  :straight (:host github :repo "agzam/prisma.el"))
;;(global-set-key (kbd "<f12> <f12>") 'prisma-convert)



(add-to-list 'load-path "~/Pymacs")
(require 'pymacs)
(setq pymacs-python-command "pymacs")
(pymacs-start)

(pymacs-load "pymacs_modules.flow" "flow-" t)
(load-file "~/pymacsModules/flow.el")
(require 'flow)

(define-prefix-command 'flow-map)
(global-set-key (kbd "<f12> f") 'flow-map)  
(define-key flow-map (kbd "r") #'flow-run-flow)
(define-key flow-map (kbd "a") #'flow-insert-agent)
(define-key flow-map (kbd "e") #'flow-run-expression)
(define-key flow-map (kbd "s") #'flow-insert-schema)
(define-key flow-map (kbd "f") #'flow-find-flow)

(global-set-key (kbd "<f12> e") 'eat)

(use-package org-transclusion)
(define-prefix-command 'org-transclusion-map)
(global-set-key (kbd "<f12> t") 'org-transclusion-map)
(define-key org-transclusion-map (kbd "a") #'org-transclusion-add)
(define-key org-transclusion-map (kbd "m") #'org-transclusion-transient-menu)
(define-key org-transclusion-map (kbd "i") #'org-transclusion-mode)
(define-key org-transclusion-map (kbd "r") #'org-transclusion-remove)

;; (define-key global-map (kbd "<f12> a") #'org-transclusion-add)
;; (define-key global-map (kbd "<f12> m") #'org-transclusion-transient-menu)
;; (define-key global-map (kbd "<f12> i") #'org-transclusion-mode)
;; (define-key global-map (kbd "<f12> r") #'org-transclusion-remove)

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

(defun consult-transclude ()
  "Insert a #+transclude: link to an Org-roam node selected with consult.
Optionally activate the transclusion immediately."
  (interactive)
  (let* ((candidates
	  (mapcar (lambda (node)
		    (cons (org-roam-node-title node) node))
		  (org-roam-node-list)))
	 (selection
	  (consult--read candidates
			 :prompt "Select a node to transclude: "
			 :sort t
			 :require-match t
			 :category 'org-roam-node
			 :lookup #'consult--lookup-cdr))
	 (node selection))          ; consult--lookup-cdr already returned the node
    (if (not node)
	(message "No node selected.")
      (let ((link (format "[[id:%s][%s]]"
			  (org-roam-node-id node)
			  (org-roam-node-title node))))
	;; Insert the keyword on its own line
	(unless (bolp) (insert "\n"))
	(insert (format "#+transclude: %s\n" link))
	(forward-line -1)           ; point on the keyword line
	;; Activate the transclusion
	(org-transclusion-add)))))









(use-package yasnippet)
(setq yas-snippet-dirs '("~/roam/snippets"))
(define-prefix-command 'yas-minor-mode-map)
(global-set-key (kbd "<f12> s") 'yas-minor-mode-map)
(define-key yas-minor-mode-map (kbd "i") 'yas-insert-snippet)
(define-key yas-minor-mode-map (kbd "n") 'yas-new-snippet)
(yas-global-mode 1)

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
(global-set-key (kbd "<f12> o r") 'org-duplicate-last-src-header)

;;(global-set-key (kbd "<f12> <return>") 'eat)
;;launch alacritty in current directory instead of eat
;;(global-set-key (kbd "<f12> <f12>") (lambda () (interactive) (start-process "alacritty" nil "alacritty" "--working-directory" (expand-file-name default-directory))))
(defun pit/opencode-here ()
"Abrir alacritty en el directorio del buffer actual."
(interactive)
(let* ((file (buffer-file-name))
       (dir (cond
             ;; Buffer visita un archivo local → directorio del archivo
             ((and file (not (file-remote-p file)))
              (file-name-directory file))
             ;; Dired u otros buffers con default-directory local → expandir ~/ 
             ((not (file-remote-p default-directory))
              (expand-file-name default-directory))
             ;; Archivo remoto (TRAMP) → no existe localmente, abrir en casa
             (t (expand-file-name "~/")))))
  (start-process "alacritty" nil "alacritty" "--working-directory" dir "-e" "opencode" "-c")))
(global-set-key (kbd "<f12> <f12>") 'pit/opencode-here)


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


  (require 'cl-lib)

  ;; Alist (tag . color) — editar aquí para más tags/colores
  (defvar pit/tag-headline-colors
    '(("explorar" . "#56b6c2")   ; cyan    (doom-cyan)
      ("foco"    . "#ff6c6b")    ; rojo    (doom-red)
      ("espera"  . "#da8548"))   ; naranja (doom-orange)

    "Alist (tag . color): headlines con ese tag se colorean completos.")

  (defvar pit/--matched-tag nil
    "Tag encontrado por pit/tag-headline-matcher (uso interno).")

  (defun pit/tag-headline-face (tag)
    "Devuelve la face del color de TAG, creándola si no existe."
    (let ((sym (intern (concat "pit/tag-headline-" tag "-face"))))
      (unless (facep sym)
        (make-empty-face sym)
        (set-face-attribute sym nil
                            :foreground (cdr (assoc tag pit/tag-headline-colors))))
      sym))

  (defun pit/tag-face-at-match ()
    "Face para el tag que dejó el matcher en pit/--matched-tag."
    (pit/tag-headline-face pit/--matched-tag))

  (defun pit/tag-headline-matcher (limit)
    "Matcher de font-lock: siguiente headline con tag coloreado.
Group 0 cubre del título (tras TODO/prioridad) al final de la línea."
    (let ((done nil))
      (while (and (not done) (re-search-forward org-heading-regexp limit t))
        (let* ((tags (save-match-data (org-get-tags nil t)))
               (e0 (match-end 0))
               (b2 (match-beginning 2))
               (tag (and tags (cl-find-if
                               (lambda (tg) (assoc tg pit/tag-headline-colors))
                               tags))))
          (when tag
            (let ((start (save-excursion
                           (save-match-data
                             (goto-char (or b2 e0))
                             (when (looking-at org-todo-regexp)
                               (goto-char (match-end 0)))
                             (skip-chars-forward " \t")
                             (when (looking-at "\\[#[A-Za-z0-9]\\]")
                               (goto-char (match-end 0)))
                             (skip-chars-forward " \t")
                             (point)))))
              (setq pit/--matched-tag tag)
              (set-match-data (list start e0))
              (setq done t)))))
      done))

  ;; Prepend: el color pisa org-level-N sin perder peso/tamaño del nivel;
  ;; keyword TODO/DONE y prioridad conservan su face propia.
  (defun pit/tag-headline-fontify ()
    "Registra las keywords de coloreo en el buffer org actual."
    (font-lock-add-keywords
     nil
     '((pit/tag-headline-matcher (0 (pit/tag-face-at-match) prepend)))
     'append))

  (add-hook 'org-mode-hook #'pit/tag-headline-fontify)

(defun pit/esc ()
  "ESC = ESC ESC ESC + C-g: cancelar todo."
  (interactive)
  (ignore-errors (keyboard-escape-quit))  ; región off, recursive/minibuffer abort, ventanas (no te importa)
  (keyboard-quit))                        ; el C-g: quit pendiente + prefix arg

(global-set-key (kbd "<escape>") #'pit/esc)
