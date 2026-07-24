;;; roam-semantic.el --- dynamic semantic search over org-roam notes -*- lexical-binding: t; -*-

;;   C-c n s  my/roam-semantic-search   dynamic meaning-search (needs server)
;;
;; Results update as you type via a localhost HTTP server (mcp-roam); the
;; server is started automatically if it isn't running. Customization lives
;; under the shared `my-roam' group (defined in `roam-nav.el').

;;; Code:

(require 'org-roam)
(require 'org)
(require 'consult)
(require 'url)
(require 'json)
(require 'cl-lib)


;;; --- Customization ----------------------------------------------------------

(defcustom my/roam-search-url "http://127.0.0.1:8765"
  "Base URL of the mcp-roam semantic search HTTP endpoint."
  :type 'string
  :group 'my-roam)

(defcustom my/roam-search-start-command
  '("uv" "run" "--directory" "/home/pit/utils/mcp-roam"
    "python" "-m" "mcp_roam.search_http")
  "argv list that starts the semantic search server."
  :type '(repeat string)
  :group 'my-roam)

(defcustom my/roam-search-min-chars 3
  "Minimum input length before a semantic query is fired."
  :type 'integer
  :group 'my-roam)

(defcustom my/roam-search-result-count 12
  "How many results the semantic search returns."
  :type 'integer
  :group 'my-roam)

(defcustom my/roam-search-start-timeout 30
  "Seconds to wait for the search server to become ready.
A cold `uv run' may sync dependencies first, which can take a while;
warm starts answer in well under a second."
  :type 'integer
  :group 'my-roam)


;;; --- Server lifecycle -------------------------------------------------------

(defun my/roam--server-alive-p ()
  "Return non-nil if the search server accepts connections.
Uses a blocking TCP probe with a hard timeout instead of
`url-retrieve-synchronously', which can hang the daemon for a long
time when the server is down (its timeout argument is unreliable on
connection failures)."
  (condition-case nil
      (let* ((parsed (url-generic-parse-url my/roam-search-url))
             (host (url-host parsed))
             (port (or (url-port parsed) 80))
             (proc (open-network-stream
                    "roam-health" nil host port
                    :timeout 1.5)))
        (when (process-live-p proc)
          (delete-process proc)
          t))
    (error nil)))

(defun my/roam--ensure-server ()
  "Start the semantic search server if it isn't running. Return non-nil on success."
  (or (my/roam--server-alive-p)
      (let (proc)
        (condition-case err
            (setq proc (apply #'start-process
                              "roam-search" "*roam-search-log*"
                              my/roam-search-start-command))
          (error
           (message "roam search: cannot start server (%s)"
                    (error-message-string err))
           nil))
        (when proc
          (set-process-query-on-exit-flag proc nil)
          (message "roam search: starting server...")
          (let ((deadline (+ (float-time) my/roam-search-start-timeout))
                alive)
            (while (and (not (setq alive (my/roam--server-alive-p)))
                        (process-live-p proc)
                        (< (float-time) deadline))
              (sit-for 0.1))
            (cond
             (alive t)
             ((not (process-live-p proc))
              (message "roam search server died on startup (see *roam-search-log*)")
              nil)
             (t
              (message "roam search server didn't answer in %ss (see *roam-search-log*)"
                       my/roam-search-start-timeout)
              nil)))))))


;;; --- Fetch / format / jump --------------------------------------------------

(defun my/roam--semantic-fetch (query &optional k rerank)
  "POST QUERY to the server; return a list of plists, or nil."
  (let* ((url-request-method "POST")
         (url-request-extra-headers '(("Content-Type" . "application/json")))
         (url-request-data
          (json-encode `((query . ,query)
                         (k . ,(or k 12))
                         (rerank . ,(if rerank t :json-false)))))
         (url-show-status nil)
         (buf (url-retrieve-synchronously
               (concat my/roam-search-url "/search") t nil 6)))
    (if (not buf)
        (progn (message "roam semantic server unreachable") nil)
      (unwind-protect
          (with-current-buffer buf
            (goto-char (point-min))
            (if (not (re-search-forward "\r?\n\r?\n" nil t))
                (progn (message "bad HTTP response from search server") nil)
              (let* ((json-object-type 'alist)
                     (json-array-type 'list)
                     (data (json-read))
                     (results (cdr (assq 'results data))))
                (mapcar
                 (lambda (r)
                   `(:node_id ,(cdr (assq 'node_id r))
                     :title ,(cdr (assq 'title r))
                     :file ,(cdr (assq 'file r))
                     :heading_path ,(cdr (assq 'heading_path r))
                     :text ,(cdr (assq 'text r))
                     :distance ,(cdr (assq 'distance r))
                     :rerank_score ,(cdr (assq 'rerank_score r))))
                 results))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(defvar my/roam--semantic-cache (make-hash-table :test 'equal)
  "Cand-string -> (file . heading_path), refreshed per search.")

(defun my/roam--semantic-format (r)
  "Turn a result plist R into a displayable candidate; cache its jump target."
  (let* ((title (or (plist-get r :title) "?"))
         (path  (or (plist-get r :heading_path) ""))
         (text  (or (plist-get r :text) ""))
         (file  (plist-get r :file))
         (text1 (replace-regexp-in-string "[\r\n]+" " ⏎ " text))
         (cand (format "%s ❯ %s"
                       (truncate-string-to-width title 30 nil nil t)
                       (truncate-string-to-width text1 70 nil nil t))))
    (puthash cand (cons file path) my/roam--semantic-cache)
    cand))

(defun my/roam--goto-semantic (cand)
  "Open the note for CAND; jump to the matched heading if possible."
  (when cand
    (pcase-let ((`(,file . ,path) (gethash cand my/roam--semantic-cache)))
      (when (and file (file-exists-p file))
        (find-file file)
        (widen)
        (goto-char (point-min))
        (when (and path (derived-mode-p 'org-mode)
                   (string-match "\\([^>]+\\)\\'" path))
          (let ((head (string-trim (match-string 1 path))))
            (ignore-errors (org-link-search head))))))))


;;; --- Public command ---------------------------------------------------------

;;;###autoload
(defun my/roam-semantic-search ()
  "Dynamic semantic search across org-roam notes (needs the search server).
Starts the server automatically if it isn't running. Results update as you
type (after the first few characters); the listing is also narrowed by your
input, so add/remove words to refine."
  (interactive)
  (unless (my/roam--ensure-server)
    (user-error "Couldn't start the roam search server (see *roam-search-log*)"))
  (clrhash my/roam--semantic-cache)
  (let ((sel (consult--read
              (consult--dynamic-collection
                (lambda (input)
                  (if (< (length input) my/roam-search-min-chars)
                      nil
                    (mapcar #'my/roam--semantic-format
                            (my/roam--semantic-fetch
                             input my/roam-search-result-count nil))))
                :min-input my/roam-search-min-chars
                :debounce 0.25
                :throttle 0.4)
              :prompt "Semantic: "
              :sort nil
              :category 'my-roam-semantic)))
    (when sel (my/roam--goto-semantic sel))))


;;; --- Reindex ---------------------------------------------------------------

(defun my/roam--reindex (payload)
  "POST PAYLOAD (alist) to the search server's /reindex endpoint.
Asynchronous: Emacs stays responsive and messages the result counts when
the server responds."
  (let ((url-request-method "POST")
        (url-request-extra-headers '(("Content-Type" . "application/json")))
        (url-request-data (json-encode payload))
        (url-show-status nil))
    (url-retrieve
     (concat my/roam-search-url "/reindex")
     (lambda (status)
       (unwind-protect
           (if (plist-get status :error)
               (message "roam reindex failed: %S" (plist-get status :error))
             (goto-char (point-min))
             (if (not (re-search-forward "\r?\n\r?\n" nil t))
                 (message "roam reindex: bad response from server")
               (let* ((json-object-type 'alist)
                      (json-array-type 'list)
                      (data (json-read)))
                 (message "roam reindex: indexed %s, skipped %s (up-to-date), errors %s"
                          (cdr (assq 'indexed data))
                          (cdr (assq 'skipped data))
                          (cdr (assq 'errors data))))))
         (kill-buffer))))))

;;;###autoload
(defun my/roam-reindex (&optional arg)
  "Re-index notes for semantic search (on-disk content, hash-skipped).
Without a prefix ARG, re-index only the current note (its file on disk).
With a prefix ARG (\\[universal-argument]), re-index ALL notes.

Runs in the background; messages counts when done. Save the buffer first —
the server reads from disk, so unsaved edits won't be indexed."
  (interactive "P")
  (if arg
      (progn
        (my/roam--reindex '((limit . 10000)))
        (message "roam reindex: ALL notes in background..."))
    (let ((file (buffer-file-name)))
      (unless file
        (user-error "Current buffer has no file"))
      (my/roam--reindex `((file . ,file)))
      (message "roam reindex: %s in background..." (file-name-base file)))))


;;; --- Key bindings -----------------------------------------------------------

(with-eval-after-load 'org-roam
  (define-key org-roam-mode-map (kbd "C-c n s") #'my/roam-semantic-search)
  (define-key org-roam-mode-map (kbd "C-c n I") #'my/roam-reindex))

(global-set-key (kbd "C-c n s") #'my/roam-semantic-search)
(global-set-key (kbd "C-c n I") #'my/roam-reindex)

(provide 'roam-semantic)
;;; roam-semantic.el ends here
