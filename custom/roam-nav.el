;;; roam-nav.el --- org-roam heading pickers -*- lexical-binding: t; -*-

;; Jump to ANY heading across the org-roam knowledge base:
;;
;;   C-c n h  my/roam-select-heading          pick ANY heading across all notes
;;   C-c n H  my/roam-select-heading-by-tag   pick a tag, then a heading
;;
;; Tags work on BOTH notes (file-level, from org-roam.db) and HEADERS
;; (parsed from the headline line `* Heading :tag:'). Tag inheritance is ON,
;; so a tag on a note also matches every heading under it (org's default rule).
;;
;; This file also owns the shared `my-roam' customization group.

;;; Code:

(require 'org-roam)
(require 'org)
(require 'consult)
(require 'cl-lib)


;;; --- Customization (shared group) -------------------------------------------

(defgroup my-roam nil
  "Custom org-roam navigation commands."
  :group 'org-roam)


;;; --- DB helpers -------------------------------------------------------------

(defun my/roam--unquote (s)
  "Strip the surrounding double quotes org-roam stores in the DB."
  (if (and (stringp s) (>= (length s) 2)
           (= (aref s 0) ?\") (= (aref s (1- (length s))) ?\"))
      (substring s 1 -1)
    s))

(defun my/roam--real-org-files ()
  "List of real .org files tracked by org-roam (paths unquoted)."
  (cl-remove-if-not
   (lambda (file)
     (let ((f (my/roam--unquote file)))
       (and (string-suffix-p ".org" f)
            (not (string-prefix-p ".#" (file-name-nondirectory f)))
            (file-exists-p f))))
   (mapcar (lambda (row) (elt row 0))
           (org-roam-db-query [:select file :from files]))))

(defun my/roam--file-titles ()
  "Return a hash table: unquoted file path -> title."
  (let ((h (make-hash-table :test 'equal)))
    (dolist (row (org-roam-db-query [:select [file title] :from files]))
      (let ((file (my/roam--unquote (elt row 0)))
            (title (my/roam--unquote (elt row 1))))
        (puthash file (or title (file-name-base file)) h)))
    h))


;;; --- Heading parsing (cached by file mtime) ---------------------------------

(defvar my/roam--heading-cache (make-hash-table :test 'equal)
  "Cache: \"file\\0mtime\" -> list of (LEVEL TEXT LINE TAGS).")

(defun my/roam--split-heading-tags (body)
  "Return (TEXT . TAGS) from a headline BODY (text after the stars)."
  (let ((text body) (tags nil))
    (save-match-data
      ;; trailing tag group:  :tag1:tag2:   possibly preceded by whitespace
      (when (string-match "[ \t]+\\(:[[:alnum:]_@]+\\)+:[ \t]*\\'" body)
        ;; Capture match position FIRST: split-string below would clobber it.
        (let* ((mb  (match-beginning 0))
               (raw (match-string 0 body)))
          (setq text (substring body 0 mb))
          (setq tags (cl-remove-if #'string-empty-p
                                   (mapcar #'string-trim
                                           (split-string raw "[:]" t)))))))
    (cons (string-trim text) tags)))

(defun my/roam--parse-headings (file)
  "Return cached headings of FILE: list of (LEVEL TEXT LINE TAGS)."
  (let* ((attr (file-attributes file))
         (mtime (float-time (file-attribute-modification-time attr)))
         (key (concat file "\0" (number-to-string mtime))))
    (or (gethash key my/roam--heading-cache)
        (let (out)
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min))
            (while (re-search-forward org-heading-regexp nil t)
              (let* ((level (length (match-string 1)))
                     (line (line-number-at-pos (line-beginning-position)))
                    (body (buffer-substring-no-properties
                           (match-end 1) (line-end-position)))
                     (split (my/roam--split-heading-tags body)))
                (push (list level (car split) line (cdr split)) out))))
          (let ((headings (nreverse out)))
            (puthash key headings my/roam--heading-cache)
            headings)))))

(defun my/roam--goto-heading (target)
  "Open the file in TARGET (file . line) and jump to its line."
  (when target
    (pcase-let ((`(,file . ,line) target))
      (when (and file (file-exists-p file))
        (find-file file)
        (widen)
        (goto-char (point-min))
        (forward-line (1- line))
        (org-reveal)
        (recenter 0)))))


;;; --- Heading candidates -----------------------------------------------------

(defun my/roam--heading-candidates (&optional match-set titles)
  "Build consult candidates from headings.
MATCH-SET, if a hash table, holds \"file\\0line\" keys to include
(only those headings are returned).  TITLES is a hash file->title
(computed once, reused)."
  (let* ((titles (or titles (my/roam--file-titles)))
         cands)
    (dolist (file (my/roam--real-org-files))
      (let ((title (gethash file titles (file-name-base file))))
        (dolist (h (my/roam--parse-headings file))
          (let* ((level (nth 0 h))
                 (text  (nth 1 h))
                 (line  (nth 2 h))
                 (tags  (nth 3 h))
                 (key   (format "%s\0%d" file line))
                 (indent (make-string (max 0 (1- level)) ?\s))
                 (tagstr (if tags
                             (propertize
                              (concat "  :" (mapconcat #'identity tags ":") ":")
                              'face 'shadow)
                           ""))
                 (cand (concat indent title "  ❯  " text tagstr)))
            (when (or (null match-set) (gethash key match-set))
              (put-text-property 0 (length cand) 'my-jump (cons file line) cand)
              (push cand cands))))))
    (nreverse cands)))


;;; --- Tag index (note tags + header tags, with inheritance) ------------------

(defun my/roam--tag-index ()
  "Return (TAG-COUNTS . TAG->MATCHES).
TAG-COUNTS: alist (tag . count), most-used first.
TAG->MATCHES: hash tag -> list of (file . line) headings matching that tag
              (a heading matches its OWN tags OR its file's tags — inheritance)."
  (let* ((file->tags (make-hash-table :test 'equal))   ; file -> (tag ...)
         (tag->matches (make-hash-table :test 'equal)) ; tag -> ((file . line) ...)
         (counts (make-hash-table :test 'equal))
         (id->file (make-hash-table :test 'equal)))
    ;; 1. file-level tags from the org-roam DB
    (dolist (row (org-roam-db-query [:select [id file] :from nodes]))
      (let ((file (my/roam--unquote (elt row 1))))
        (when (and file (string-suffix-p ".org" file)
                   (not (string-prefix-p ".#" (file-name-nondirectory file))))
          (puthash (my/roam--unquote (elt row 0)) file id->file))))
    (dolist (row (org-roam-db-query [:select [node_id tag] :from tags]))
      (let* ((tag (my/roam--unquote (elt row 1)))
             (file (gethash (my/roam--unquote (elt row 0)) id->file)))
        (when (and tag file)
          (cl-pushnew tag (gethash file file->tags nil) :test #'equal))))
    ;; 2. walk every note: inherit file tags + collect header tags
    (dolist (file (hash-table-values id->file))
      (let ((ftags (gethash file file->tags)))
        (dolist (h (my/roam--parse-headings file))
          (let* ((line (nth 2 h))
                 (htags (nth 3 h))
                 (all (cl-union htags ftags :test #'equal)))
            (dolist (tag all)
              (cl-pushnew (cons file line)
                          (gethash tag tag->matches nil) :test #'equal)
              (puthash tag (1+ (gethash tag counts 0)) counts))))))
    (let (counts-alist)
      (maphash (lambda (k v) (push (cons k v) counts-alist)) counts)
      (cons (sort counts-alist (lambda (a b) (> (cdr a) (cdr b))))
            tag->matches))))


;;; --- Public commands --------------------------------------------------------

;;;###autoload
(defun my/roam-select-heading ()
  "Select any heading across all org-roam notes and jump to it."
  (interactive)
  (message "Collecting headings...")
  (let ((cands (my/roam--heading-candidates)))
    (if (null cands)
        (message "No headings found in org-roam notes.")
      (message nil)
      (my/roam--goto-heading
       (consult--read cands
         :prompt "Heading: "
         :sort nil
         :require-match t
         :category 'my-roam-heading
         :lookup (apply-partially #'consult--lookup-prop 'my-jump))))))

;;;###autoload
(defun my/roam-select-heading-by-tag ()
  "Pick a tag, then pick a heading among notes/headers carrying that tag.
Tags on notes are inherited by their headers; tags on headers match directly."
  (interactive)
  (message "Indexing tags...")
  (pcase-let ((`(,counts . ,tag->matches) (my/roam--tag-index)))
    (if (null counts)
        (message "No tags found (add :tag: to notes or headers).")
      (message nil)
      (let* ((tag-cands (mapcar (lambda (c) (format "%-24s %d" (car c) (cdr c))) counts))
             (chosen (consult--read tag-cands
                       :prompt "Tag: "
                       :sort nil
                       :require-match t)))
        (when chosen
          (let* ((tag (car (split-string (string-trim chosen) "[ \t]" t)))
                 (matches (gethash tag tag->matches))
                 ;; restrict the heading list to matching (file . line) pairs
                  (match-set (let ((h (make-hash-table :test 'equal)))
                               (dolist (m matches)
                                 (puthash (format "%s\0%d" (car m) (cdr m)) t h))
                               h))
                 (cands (my/roam--heading-candidates match-set)))
            (if (null cands)
                (message "No headings under tag %s" tag)
              (my/roam--goto-heading
                  (consult--read cands
                   :prompt (format "Heading [%s]: " tag)
                   :sort nil
                   :require-match t
                   :category 'my-roam-heading
                   :lookup (apply-partially #'consult--lookup-prop 'my-jump))))))))))


;;; --- Key bindings -----------------------------------------------------------

(with-eval-after-load 'org-roam
  (define-key org-roam-mode-map (kbd "C-c n h") #'my/roam-select-heading)
  (define-key org-roam-mode-map (kbd "C-c n H") #'my/roam-select-heading-by-tag))

(global-set-key (kbd "C-c n h") #'my/roam-select-heading)
(global-set-key (kbd "C-c n H") #'my/roam-select-heading-by-tag)

(provide 'roam-nav)
;;; roam-nav.el ends here
