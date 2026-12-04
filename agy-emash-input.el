;;; agy-emash-input.el --- Composer input, history, completion, and approvals -*- lexical-binding: t; -*-

;; Author: agy-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Owns the editable `❯ ' composer region at the bottom of a chat buffer:
;; - Boundary protection and auto-jump when typing from the read-only transcript
;; - Input-scoped undo (transcript writes bind `buffer-undo-list' to t)
;; - Prompt history (`M-p' / `M-n')
;; - Standard CAPF completion for `/` commands and `@` workspace files
;; - Native `completing-read' handler for ACP `session/request_permission'

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'subr-x)
(require 'agy-emash-acp)
(require 'agy-emash-ui)
(require 'agy-emash-render)

(defcustom agy-emash-input-files-cache-ttl 5.0
  "Seconds to cache workspace file candidates for `@' completion (nil disables)."
  :type '(choice (number :tag "TTL in seconds")
                 (const :tag "Disable cache" nil))
  :group 'agy-emash)

(defcustom agy-emash-input-max-files 4000
  "Maximum number of workspace files indexed for `@' completion (nil = all)."
  :type '(choice (integer :tag "Max files")
                 (const :tag "Unlimited" nil))
  :group 'agy-emash)

(defvar-local agy-emash-input--files-cache nil
  "Cached workspace file list as (TIMESTAMP ROOT . FILES).")

(defvar-local agy-emash-input--start nil
  "Marker (insertion-type nil) right after the read-only `❯ ' prompt.")

(defvar-local agy-emash-input--history nil
  "Newest-first list of submitted user prompts in this buffer.")

(defvar-local agy-emash-input--history-index nil
  "Current index into `agy-emash-input--history', or nil when editing draft.")

(defvar-local agy-emash-input--history-draft ""
  "Saved unsent draft before navigating prompt history.")

(defvar agy-emash-input-permission-reader nil
  "Optional override function (PROMPT CHOICES) for permission selection tests.")

(defcustom agy-emash-auto-approve-policy nil
  "Client-side auto-approval policy for ACP `session/request_permission'.
- nil        : Always ask the user (respecting `agy' server mode).
- `rules'    : Auto-approve safe kinds and safe command prefixes unless denied.
- `all-safe' : Auto-approve everything except commands matching deny regexps.
- `all'      : Auto-approve all permission requests without asking.
Can be set buffer-locally per chat via `agy-emash-toggle-auto-approve'."
  :type '(choice (const :tag "Always ask" nil)
                 (const :tag "Allowlist + denylist rules" rules)
                 (const :tag "Auto-approve except dangerous commands" all-safe)
                 (const :tag "Auto-approve all (unsafe)" all))
  :group 'agy-emash)

(defcustom agy-emash-auto-approve-safe-kinds '("read" "search" "edit")
  "Tool `kind' values auto-approved under `rules' policy."
  :type '(repeat string)
  :group 'agy-emash)

(defcustom agy-emash-auto-approve-safe-command-prefixes
  '("git status" "git diff" "git log" "git branch"
    "ls" "pwd" "rg " "grep " "cat " "head " "tail " "wc " "find "
    "make test" "pytest" "python3 -m pytest" "python3 -m unittest"
    "bash scripts/verify.sh")
  "Simple shell command prefixes auto-approved under `rules' policy.
Commands containing shell chaining operators (`;', `&&', `||', `|', backticks,
or `$(') are never auto-approved via prefix matching."
  :type '(repeat string)
  :group 'agy-emash)

(defcustom agy-emash-auto-approve-deny-regexps
  '("\\brm\\s-+.*-[[:alnum:]]*[rf]"
    "\\brm\\s-+--force\\b"
    "\\brm\\s-+--recursive\\b"
    "\\bgit\\s-+push\\b.*\\(--force\\|-f\\b\\)"
    "\\bgit\\s-+reset\\s-+--hard\\b"
    "\\bgit\\s-+clean\\b.*-[[:alnum:]]*f"
    "\\bsudo\\b"
    "\\b\\(mkfs\\|dd\\|shutdown\\|reboot\\)\\b"
    "\\(curl\\|wget\\)[^|]*|\\s-*\\(ba\\)?sh\\b"
    "\\bchmod\\s-+.*-R\\s-+777\\b")
  "Regexps for dangerous shell commands that ALWAYS require manual approval
under `rules' and `all-safe' policies."
  :type '(repeat regexp)
  :group 'agy-emash)

(defcustom agy-emash-permission-prompt-policy 'active-chat-only
  "When to automatically open the minibuffer for a permission request.
- `active-chat-only' (recommended): Only prompt immediately when no minibuffer
  is active AND the selected window is showing the owning chat buffer;
  otherwise queue the request silently and alert in mode-line / echo area.
- `always-queue': Never pop up unexpectedly; always queue for `C-c C-a'.
- `always-prompt': Prompt immediately as soon as no minibuffer is active."
  :type '(choice (const :tag "Only when in the chat buffer" active-chat-only)
                 (const :tag "Always queue (manual C-c C-a)" always-queue)
                 (const :tag "Always prompt when minibuffer is idle" always-prompt))
  :group 'agy-emash)

(defvar agy-emash-input--pending-permissions nil
  "FIFO queue of deferred permission plists waiting for manual review.
Each item has keys `:conn', `:req-id', `:params', `:session-id', `:buffer',
and `:title'.")

(defvar agy-emash-input--prompting nil
  "Non-nil while a permission `completing-read' prompt is currently open.")

(defvar agy-emash-input-session-buffer-fn nil
  "Function (SESSION-ID) returning the owning chat buffer, set by `agy-emash'.")

;;; Composer setup & geometry

(defun agy-emash-input-setup ()
  "Initialize the read-only separator and editable `❯ ' prompt at `point-max'."
  (let ((inhibit-read-only t)
        (buffer-undo-list t))
    (goto-char (point-max))
    (let ((sep-start (point))
          (sep (propertize "────────────────────────────────────────\n"
                           'face 'agy-emash-divider-face
                           'read-only t
                           'front-sticky '(read-only)
                           'rear-nonsticky '(read-only face font-lock-face)))
          (prompt (propertize "❯ "
                              'face 'agy-emash-prompt-face
                              'read-only t
                              'front-sticky '(read-only)
                              'rear-nonsticky '(read-only face font-lock-face))))
      (insert sep prompt)
      (setq agy-emash-ui--composer-start (copy-marker sep-start t)
            agy-emash-input--start (copy-marker (point) nil))))
  (setq agy-emash-input--files-cache nil
        buffer-undo-list nil)
  (set-buffer-modified-p nil)
  (add-hook 'pre-command-hook #'agy-emash-input--pre-command-jump nil t))

(defun agy-emash-input-start-pos ()
  "Return the start position of the editable input area."
  (if (and (markerp agy-emash-input--start)
           (marker-buffer agy-emash-input--start))
      (marker-position agy-emash-input--start)
    (point-max)))

(defun agy-emash-input-text ()
  "Return the current plain text in the editable input area."
  (buffer-substring-no-properties (agy-emash-input-start-pos) (point-max)))

(defun agy-emash-input-replace (text)
  "Replace the editable input area with TEXT and move point to the end."
  (let ((start (agy-emash-input-start-pos)))
    (delete-region start (point-max))
    (goto-char start)
    (when (stringp text)
      (insert text))))

(defun agy-emash-input-clear ()
  "Clear the editable input area and return the consumed text."
  (let ((text (agy-emash-input-text)))
    (agy-emash-input-replace "")
    (setq agy-emash-input--history-index nil
          agy-emash-input--history-draft "")
    text))

(defun agy-emash-input-goto-bottom ()
  "Move point to the end of the composer input and recenter."
  (interactive)
  (goto-char (point-max))
  (recenter -1))

(defun agy-emash-input-beginning-of-line ()
  "Move to beginning of line, stopping after `❯ ' on the first input line."
  (interactive)
  (let ((start (agy-emash-input-start-pos))
        (bol (line-beginning-position)))
    (if (and (>= (point) start) (< bol start))
        (goto-char start)
      (beginning-of-line))))

(defun agy-emash-input--pre-command-jump ()
  "When typing in the read-only transcript, jump to the end of the input."
  (when (and (< (point) (agy-emash-input-start-pos))
             (memq this-command '(self-insert-command
                                  quoted-insert
                                  yank
                                  yank-pop
                                  newline
                                  newline-and-indent)))
    (goto-char (point-max))))

;;; Prompt history (`M-p' / `M-n')

(defun agy-emash-input-record-history (text)
  "Record non-empty TEXT in buffer-local prompt history."
  (let ((trimmed (string-trim text)))
    (unless (or (string-empty-p trimmed)
                (equal trimmed (car agy-emash-input--history)))
      (push trimmed agy-emash-input--history))
    (setq agy-emash-input--history-index nil
          agy-emash-input--history-draft "")))

(defun agy-emash-input-history-prev ()
  "Recall the previous submitted prompt."
  (interactive)
  (unless agy-emash-input--history
    (user-error "No previous input"))
  (let* ((len (length agy-emash-input--history))
         (next-idx (if (null agy-emash-input--history-index)
                       (progn
                         (setq agy-emash-input--history-draft
                               (agy-emash-input-text))
                         0)
                     (min (1- len) (1+ agy-emash-input--history-index)))))
    (setq agy-emash-input--history-index next-idx)
    (agy-emash-input-replace (nth next-idx agy-emash-input--history))))

(defun agy-emash-input-history-next ()
  "Move forward in prompt history, returning to the saved draft."
  (interactive)
  (cond
   ((null agy-emash-input--history-index)
    (user-error "End of input history"))
   ((= agy-emash-input--history-index 0)
    (setq agy-emash-input--history-index nil)
    (agy-emash-input-replace agy-emash-input--history-draft))
   (t
    (setq agy-emash-input--history-index (1- agy-emash-input--history-index))
    (agy-emash-input-replace
     (nth agy-emash-input--history-index agy-emash-input--history)))))

;;; CAPF completion (`/` commands & `@` workspace files)

(defun agy-emash-input--workspace-files ()
  "Return relative file paths in the current workspace, cached briefly."
  (let* ((root (file-name-as-directory (expand-file-name default-directory)))
         (now (float-time))
         (ttl agy-emash-input-files-cache-ttl)
         (cached agy-emash-input--files-cache))
    (if (and (numberp ttl) (> ttl 0)
             cached
             (equal (cadr cached) root)
             (< (- now (car cached)) ttl))
        (cddr cached)
      (let* ((proj (ignore-errors (project-current nil root)))
             (files (if proj
                        (ignore-errors (project-files proj))
                      (directory-files-recursively
                       root ".*" nil
                       (lambda (dir)
                         (not (string-match-p "/\\.\\(?:git\\|hg\\|svn\\)\\'" dir))))))
             (root-len (length root))
             (limit agy-emash-input-max-files)
             (res nil)
             (count 0))
        (cl-block nil
          (dolist (f files)
            (when (and (integerp limit) (>= count limit))
              (cl-return))
            (let ((rel (if (string-prefix-p root f)
                           (substring f root-len)
                         (file-relative-name f root))))
              (unless (string-empty-p rel)
                (push rel res)
                (setq count (1+ count))))))
        (setq res (nreverse res))
        (when (and (numberp ttl) (> ttl 0))
          (setq agy-emash-input--files-cache (cons now (cons root res))))
        res))))

(defun agy-emash-input--capf-exit (_cand status)
  "Insert a trailing space after completing a `/` command or `@' file."
  (when (memq status '(finished sole))
    (unless (memq (char-after) '(?\s ?\t))
      (insert " "))))

(defun agy-emash-input--token-bounds (regexp)
  "Match REGEXP group 1 before point inside editable input; return (BEG . PT)."
  (when (>= (point) (agy-emash-input-start-pos))
    (let ((input-start (agy-emash-input-start-pos))
          (pt (point)))
      (save-excursion
        (save-restriction
          (narrow-to-region input-start pt)
          (when (re-search-backward regexp nil t)
            (cons (match-beginning 1) pt)))))))

(defun agy-emash-input-command-capf ()
  "Completion-at-point function for `/` ACP commands."
  (when-let* ((bounds (agy-emash-input--token-bounds
                       "\\(?:^\\|[ \t\n]\\)\\(/[[:alnum:]_.-]*\\)\\="))
              (table (let ((alist nil))
                       (when agy-emash-render--available-commands
                         (seq-doseq (cmd agy-emash-render--available-commands)
                           (let ((name (agy-emash-acp--hash-get cmd "name"))
                                 (desc (agy-emash-acp--hash-get cmd "description")))
                             (when (stringp name)
                               (push (cons (concat "/" name) (or desc ""))
                                     alist)))))
                       (nreverse alist))))
    (list (car bounds) (cdr bounds) (mapcar #'car table)
          :exclusive 'no
          :company-prefix-length t
          :company-kind (lambda (_) 'function)
          :exit-function #'agy-emash-input--capf-exit
          :annotation-function
          (lambda (cand)
            (when-let* ((desc (cdr (assoc cand table))))
              (unless (string-empty-p desc)
                (concat "  " (truncate-string-to-width desc 56 nil nil "…"))))))))

(defun agy-emash-input-file-capf ()
  "Completion-at-point function for `@' workspace files."
  (when-let* ((bounds (agy-emash-input--token-bounds
                       "\\(?:^\\|[ \t\n]\\)\\(@[^ \t\n]*\\)\\="))
              (files (agy-emash-input--workspace-files)))
    (list (1+ (car bounds)) (cdr bounds) files
          :exclusive 'no
          :category 'agy-emash-file
          :company-prefix-length t
          :company-kind (lambda (_) 'file)
          :exit-function #'agy-emash-input--capf-exit)))

(defun agy-emash-input-capf ()
  "Combined CAPF for `/` ACP commands and `@` workspace files."
  (or (agy-emash-input-command-capf)
      (agy-emash-input-file-capf)))

;;; Permission approval (`session/request_permission')

(defun agy-emash-input--extract-command (params)
  "Extract shell CommandLine string from permission PARAMS, or nil."
  (let* ((tc (agy-emash-acp--hash-get params "toolCall"))
         (raw (or (agy-emash-acp--hash-get tc "rawInput")
                  (agy-emash-acp--hash-get tc "args"))))
    (and (hash-table-p raw)
         (or (agy-emash-acp--hash-get raw "CommandLine")
             (agy-emash-acp--hash-get raw "command")))))

(defun agy-emash-input--dangerous-command-p (cmd)
  "Return non-nil if shell command CMD matches any deny regexp."
  (and (stringp cmd)
       (cl-some (lambda (re) (string-match-p re cmd))
                agy-emash-auto-approve-deny-regexps)))

(defun agy-emash-input--simple-safe-command-p (cmd)
  "Return non-nil if CMD is a single command matching a safe prefix."
  (and (stringp cmd)
       (let ((trimmed (string-trim cmd)))
         (and (not (string-match-p "[;&|`\n]\\|\\$(" trimmed))
              (cl-some (lambda (prefix)
                         (or (string= trimmed (string-trim-right prefix))
                             (string-prefix-p prefix trimmed)))
                       agy-emash-auto-approve-safe-command-prefixes)))))

(defun agy-emash-input--pick-allow-option (params)
  "Return the best allow `optionId' from permission PARAMS, or nil."
  (let ((options (agy-emash-acp--hash-get params "options"))
        (allow-once nil)
        (allow-any nil))
    (when (sequencep options)
      (seq-doseq (opt options)
        (let ((kind (agy-emash-acp--hash-get opt "kind"))
              (oid (agy-emash-acp--hash-get opt "optionId")))
          (when oid
            (cond
             ((equal kind "allow_once") (unless allow-once (setq allow-once oid)))
             ((and (stringp kind) (string-prefix-p "allow" kind))
              (unless allow-any (setq allow-any oid))))))))
    (or allow-once allow-any)))

(defun agy-emash-input--should-auto-approve-p (params policy)
  "Return non-nil if permission PARAMS should be auto-approved under POLICY."
  (let* ((tc (agy-emash-acp--hash-get params "toolCall"))
         (kind (agy-emash-acp--hash-get tc "kind"))
         (cmd (agy-emash-input--extract-command params)))
    (pcase policy
      ('all t)
      ('all-safe
       (not (agy-emash-input--dangerous-command-p cmd)))
      ('rules
       (and (not (agy-emash-input--dangerous-command-p cmd))
            (or (and (stringp kind)
                     (member kind agy-emash-auto-approve-safe-kinds))
                (agy-emash-input--simple-safe-command-p cmd))))
      (_ nil))))

(defun agy-emash-input-pending-count (&optional buffer)
  "Return number of pending permission requests (for BUFFER, or globally)."
  (if buffer
      (cl-count-if (lambda (item) (eq (plist-get item :buffer) buffer))
                   agy-emash-input--pending-permissions)
    (length agy-emash-input--pending-permissions)))

(defun agy-emash-input--can-prompt-now-p (chat-buf)
  "Return non-nil when it is safe to open a permission prompt for CHAT-BUF."
  (and (not agy-emash-input--prompting)
       (zerop (minibuffer-depth))
       (pcase agy-emash-permission-prompt-policy
         ('always-queue nil)
         ('always-prompt t)
         (_ (or (null chat-buf)
                (not (buffer-live-p chat-buf))
                (eq (current-buffer) chat-buf))))))

(defun agy-emash-input--prompt-item (item)
  "Interactively resolve one queued permission ITEM via `completing-read'."
  (let* ((conn (plist-get item :conn))
         (req-id (plist-get item :req-id))
         (params (plist-get item :params))
         (chat-buf (plist-get item :buffer))
         (title (plist-get item :title))
         (cmd (agy-emash-input--extract-command params))
         (options (agy-emash-acp--hash-get params "options"))
         (choices nil))
    (when (sequencep options)
      (seq-doseq (opt options)
        (let ((name (or (agy-emash-acp--hash-get opt "name")
                        (agy-emash-acp--hash-get opt "optionId")))
              (oid (agy-emash-acp--hash-get opt "optionId")))
          (when oid
            (push (cons name oid) choices)))))
    (setq choices (nreverse choices))
    (when (buffer-live-p chat-buf)
      (with-current-buffer chat-buf (force-mode-line-update)))
    (if (or (null choices) (not (agy-emash-acp-live-p conn)))
        (when (agy-emash-acp-live-p conn)
          (agy-emash-acp-reply-permission-cancelled conn req-id))
      (let ((agy-emash-input--prompting t)
            (detail (if (and cmd (not (equal cmd title)))
                        (format "%s — %s" title cmd)
                      title)))
        (condition-case nil
            (let* ((prompt (format "agy permission [%s]: " detail))
                   (picked (if (functionp agy-emash-input-permission-reader)
                               (funcall agy-emash-input-permission-reader
                                        prompt (mapcar #'car choices))
                             (completing-read prompt (mapcar #'car choices) nil t)))
                   (oid (cdr (assoc picked choices))))
              (if oid
                  (agy-emash-acp-reply-permission conn req-id oid)
                (agy-emash-acp-reply-permission-cancelled conn req-id)))
          (quit
           (agy-emash-acp-reply-permission-cancelled conn req-id)))))))

(defun agy-emash-input-answer-pending (&optional buffer)
  "Answer the next pending permission request (preferring BUFFER if given)."
  (interactive)
  (let ((item (or (and buffer
                       (cl-find-if (lambda (it) (eq (plist-get it :buffer) buffer))
                                   agy-emash-input--pending-permissions))
                  (car agy-emash-input--pending-permissions))))
    (unless item
      (user-error "No pending permission requests"))
    (setq agy-emash-input--pending-permissions
          (delq item agy-emash-input--pending-permissions))
    (agy-emash-input--prompt-item item)))

(defun agy-emash-input-cancel-pending-for-buffer (buffer)
  "Cancel and drop any pending permission requests owned by BUFFER."
  (let ((kept nil))
    (dolist (item agy-emash-input--pending-permissions)
      (if (eq (plist-get item :buffer) buffer)
          (let ((conn (plist-get item :conn))
                (req-id (plist-get item :req-id)))
            (when (agy-emash-acp-live-p conn)
              (agy-emash-acp-reply-permission-cancelled conn req-id)))
        (push item kept)))
    (setq agy-emash-input--pending-permissions (nreverse kept))))

(defun agy-emash-input-handle-permission (conn req-id params)
  "Handle ACP `session/request_permission' with auto-approve and safe queueing.
Never steals focus from another buffer or an active minibuffer."
  (let* ((sid (agy-emash-acp--hash-get params "sessionId"))
         (chat-buf (and sid (functionp agy-emash-input-session-buffer-fn)
                        (funcall agy-emash-input-session-buffer-fn sid)))
         (tc (agy-emash-acp--hash-get params "toolCall"))
         (title (or (agy-emash-acp--hash-get tc "title")
                    (agy-emash-acp--hash-get tc "name")
                    "tool call"))
         (policy (if (buffer-live-p chat-buf)
                     (buffer-local-value 'agy-emash-auto-approve-policy chat-buf)
                   agy-emash-auto-approve-policy))
         (allow-oid (and policy
                         (agy-emash-input--should-auto-approve-p params policy)
                         (agy-emash-input--pick-allow-option params))))
    (if allow-oid
        (agy-emash-acp-reply-permission conn req-id allow-oid)
      (let ((item (list :conn conn
                        :req-id req-id
                        :params params
                        :session-id sid
                        :buffer chat-buf
                        :title title)))
        (if (agy-emash-input--can-prompt-now-p chat-buf)
            (if (functionp agy-emash-input-permission-reader)
                (agy-emash-input--prompt-item item)
              (run-at-time 0 nil
                           (lambda (it)
                             (if (agy-emash-input--can-prompt-now-p
                                  (plist-get it :buffer))
                                 (agy-emash-input--prompt-item it)
                               (setq agy-emash-input--pending-permissions
                                     (append agy-emash-input--pending-permissions
                                             (list it)))
                               (when (buffer-live-p (plist-get it :buffer))
                                 (with-current-buffer (plist-get it :buffer)
                                   (force-mode-line-update)))
                               (message "agy-emash: permission pending [%s] (C-c C-a to review)"
                                        (plist-get it :title))))
                           item))
          ;; Defer silently instead of stealing focus or clobbering minibuffer
          (setq agy-emash-input--pending-permissions
                (append agy-emash-input--pending-permissions (list item)))
          (when (buffer-live-p chat-buf)
            (with-current-buffer chat-buf (force-mode-line-update)))
          (when (zerop (minibuffer-depth))
            (message "agy-emash: permission pending in %s [%s] — run `agy-emash-answer-permission' (C-c C-a in chat)"
                     (if (buffer-live-p chat-buf) (buffer-name chat-buf) "agy")
                     title)))))))

(provide 'agy-emash-input)
;;; agy-emash-input.el ends here
