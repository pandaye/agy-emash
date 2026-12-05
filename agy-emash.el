;;; agy-emash.el --- TUI-friendly Emacs client for Antigravity CLI (agy) via ACP -*- lexical-binding: t; -*-

;; Author: agy-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, ai, acp
;; URL: https://github.com/pandaye/agy-emash

;;; Commentary:
;; `agy-emash' is a thin, TUI-first Emacs frontend for Google Antigravity CLI
;; (`agy') communicating over the official Agent Client Protocol (`agy acp --stdio').
;;
;; Entry commands:
;;   `M-x agy-emash'              — open the session list
;;   `M-x agy-emash-new-session'  — start a fresh chat session in a directory
;;   `M-x agy-emash-disconnect'   — stop the background `agy acp' process
;;
;; Chat buffer keys:
;;   `C-c C-c'  Send prompt (or cancel when busy with empty input)
;;   `C-c C-b'  Cancel the running turn (`session/cancel')
;;   `C-c C-m'  Switch model
;;   `C-c C-e'  Switch thinking level (effort)
;;   `C-c C-p'  Switch permission mode (default / accept-edits / auto / plan)
;;   `C-c C-l'  Open session list
;;   `C-c C-r'  Reload current session (`session/load')
;;   `C-c >'    Jump to composer input bottom
;;   `M-p/M-n'  Recall previous / next input
;;   `TAB'      Complete `/` commands or `@` workspace files (or fold header)
;;   `RET'      Toggle folded card or open file link (`M-,' returns)

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'subr-x)
(require 'agy-emash-acp)
(require 'agy-emash-ui)
(require 'agy-emash-markdown)
(require 'agy-emash-render)
(require 'agy-emash-input)
(require 'agy-emash-session)

(defcustom agy-emash-default-model "gemini-4-hydrogen"
  "Default model ID (`configId: \"model\"') applied when opening a session.
Set to nil to keep the ACP server default."
  :type '(choice (string :tag "Model ID (e.g. gemini-4-hydrogen)")
                 (const :tag "Server default" nil))
  :group 'agy-emash)

(defcustom agy-emash-default-effort "high"
  "Default thinking level (`configId: \"thought_level\"') when opening a session.
Set to nil to keep the ACP server default."
  :type '(choice (string :tag "Thinking level (low/medium/high/xhigh)")
                 (const :tag "Server default" nil))
  :group 'agy-emash)

(defvar-local agy-emash--conn nil
  "ACP connection bound to this chat buffer.")

(defvar-local agy-emash--session-id nil
  "ACP session ID bound to this chat buffer.")

(defvar agy-emash--chat-buffers (make-hash-table :test 'equal)
  "Map from ACP session ID to live chat buffer.")

(setq agy-emash-input-session-buffer-fn
      (lambda (sid) (gethash sid agy-emash--chat-buffers)))

(defvar agy-emash-mode-map (make-sparse-keymap)
  "Keymap for `agy-emash-mode'.")

(define-key agy-emash-mode-map (kbd "C-c C-c") #'agy-emash-send-or-cancel)
(define-key agy-emash-mode-map (kbd "C-c C-b") #'agy-emash-cancel)
(define-key agy-emash-mode-map (kbd "C-c C-a") #'agy-emash-answer-permission)
(define-key agy-emash-mode-map (kbd "C-c C-t") #'agy-emash-toggle-auto-approve)
(define-key agy-emash-mode-map (kbd "C-c C-m") #'agy-emash-select-model)
(define-key agy-emash-mode-map (kbd "C-c C-e") #'agy-emash-select-effort)
(define-key agy-emash-mode-map (kbd "C-c C-p") #'agy-emash-select-mode)
(define-key agy-emash-mode-map (kbd "C-c C-l") #'agy-emash)
(define-key agy-emash-mode-map (kbd "C-c C-r") #'agy-emash-reload-session)
(define-key agy-emash-mode-map (kbd "C-c C-u") #'agy-emash-usage)
(define-key agy-emash-mode-map (kbd "C-c >") #'agy-emash-input-goto-bottom)
(define-key agy-emash-mode-map (kbd "C-a") #'agy-emash-input-beginning-of-line)
(define-key agy-emash-mode-map (kbd "M-p") #'agy-emash-input-history-prev)
(define-key agy-emash-mode-map (kbd "M-n") #'agy-emash-input-history-next)
(define-key agy-emash-mode-map (kbd "TAB") #'completion-at-point)

(defun agy-emash--on-kill-buffer ()
  "Unregister ACP routing and cancel pending approvals on buffer kill."
  (agy-emash-input-cancel-pending-for-buffer (current-buffer))
  (when (and agy-emash--conn agy-emash--session-id)
    (agy-emash-acp-register-session agy-emash--conn agy-emash--session-id nil))
  (when agy-emash--session-id
    (remhash agy-emash--session-id agy-emash--chat-buffers)))

(define-derived-mode agy-emash-mode text-mode "AGY"
  "Major mode for interacting with Antigravity CLI (`agy') over ACP."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (setq-local mode-line-misc-info
              (append (copy-sequence (default-value 'mode-line-misc-info))
                      '((:eval (agy-emash-render-mode-line)))))
  (add-hook 'completion-at-point-functions #'agy-emash-input-file-capf nil t)
  (add-hook 'completion-at-point-functions #'agy-emash-input-command-capf nil t)
  (add-hook 'kill-buffer-hook #'agy-emash--on-kill-buffer nil t)
  (agy-emash-render-reset-state)
  (agy-emash-input-setup))

(defun agy-emash--default-cwd ()
  "Return the current project root or `default-directory'."
  (let ((proj (ignore-errors (project-current nil default-directory))))
    (expand-file-name (if proj (project-root proj) default-directory))))

(defun agy-emash--buffer-name (session-id &optional title)
  "Compute a readable buffer name for SESSION-ID and optional TITLE."
  (let* ((raw (and (stringp title) (string-trim title)))
         (short (if (and raw (not (string-empty-p raw)))
                    (truncate-string-to-width raw 28 nil nil "…")
                  (substring session-id 0 (min 8 (length session-id))))))
    (format "agy: %s" short)))

(defun agy-emash--update-buffer-title (title)
  "Rename the current chat buffer to reflect updated session TITLE."
  (let ((trimmed (and (stringp title) (string-trim title))))
    (when (and trimmed (not (string-empty-p trimmed)))
      (let ((target (agy-emash--buffer-name
                     (or agy-emash--session-id "session") trimmed)))
        (unless (equal (buffer-name) target)
          (rename-buffer target t))))))

(setq agy-emash-render-title-fn #'agy-emash--update-buffer-title)

(defun agy-emash--config-option-available-p (config-options config-id value)
  "Return non-nil when CONFIG-ID in CONFIG-OPTIONS admits VALUE."
  (let ((ok nil))
    (when (and (stringp value) (sequencep config-options))
      (seq-doseq (opt config-options)
        (when (equal (agy-emash-acp--hash-get opt "id") config-id)
          (let ((items (agy-emash-acp--hash-get opt "options")))
            (when (sequencep items)
              (seq-doseq (item items)
                (when (equal (agy-emash-acp--hash-get item "value") value)
                  (setq ok t))))))))
    ok))

(defun agy-emash--apply-default-config (buf conn session-id)
  "Apply `agy-emash-default-model' and `agy-emash-default-effort' to BUF.
Runs sequentially so `thought_level' is evaluated after any model switch."
  (when (and (buffer-live-p buf) (agy-emash-acp-live-p conn))
    (with-current-buffer buf
      (let* ((opts agy-emash-render--config-options)
             (cur-model (agy-emash-render--config-current "model"))
             (want-model agy-emash-default-model)
             (need-model
              (and want-model
                   (not (equal cur-model want-model))
                   (agy-emash--config-option-available-p
                    opts "model" want-model)))
             (apply-effort
              (lambda ()
                (when (and (buffer-live-p buf) (agy-emash-acp-live-p conn))
                  (with-current-buffer buf
                    (let* ((cur-opts agy-emash-render--config-options)
                           (cur-effort (agy-emash-render--config-current "thought_level"))
                           (want-effort agy-emash-default-effort))
                      (when (and want-effort
                                 (not (equal cur-effort want-effort))
                                 (agy-emash--config-option-available-p
                                  cur-opts "thought_level" want-effort))
                        (agy-emash-acp-set-config-option
                         conn session-id "thought_level" want-effort
                         (lambda (ok res)
                           (when (and ok (buffer-live-p buf))
                             (with-current-buffer buf
                               (agy-emash--apply-session-meta res))))))))))))
        (if need-model
            (agy-emash-acp-set-config-option
             conn session-id "model" want-model
             (lambda (ok res)
               (when (and ok (buffer-live-p buf))
                 (with-current-buffer buf
                   (agy-emash--apply-session-meta res)))
               (funcall apply-effort)))
          (funcall apply-effort))))))

(defun agy-emash--apply-session-meta (res)
  "Store `configOptions' and fallback model info from response RES."
  (when-let* ((opts (agy-emash-acp--hash-get res "configOptions")))
    (setq agy-emash-render--config-options opts))
  (when-let* ((models (agy-emash-acp--hash-get res "models"))
              (cur-id (agy-emash-acp--hash-get models "currentModelId")))
    (let ((label cur-id)
          (avail (agy-emash-acp--hash-get models "availableModels")))
      (when (sequencep avail)
        (seq-doseq (m avail)
          (when (equal (agy-emash-acp--hash-get m "modelId") cur-id)
            (when-let* ((name (agy-emash-acp--hash-get m "name")))
              (setq label name)))))
      (setq agy-emash-render--model-fallback label)))
  (force-mode-line-update))

(defun agy-emash--bind-session (buf conn session-id cwd &optional title)
  "Bind chat buffer BUF to CONN and SESSION-ID in CWD."
  (with-current-buffer buf
    (setq default-directory (file-name-as-directory (expand-file-name cwd))
          agy-emash--conn conn
          agy-emash--session-id session-id
          agy-emash-render--title title)
    (puthash session-id buf agy-emash--chat-buffers)
    (agy-emash-acp-register-session
     conn session-id
     (lambda (upd _params)
       (when (buffer-live-p buf)
         (with-current-buffer buf
           (agy-emash-render-handle-update upd)))))))

(defun agy-emash--prepare-chat-buffer (session-id cwd &optional title)
  "Return a fresh initialized chat buffer for SESSION-ID in CWD."
  (let ((buf (generate-new-buffer (agy-emash--buffer-name session-id title))))
    (with-current-buffer buf
      (setq default-directory (file-name-as-directory (expand-file-name cwd)))
      (agy-emash-mode))
    buf))

;;; Interactive commands

;;;###autoload
(defun agy-emash ()
  "Open the agy-emash session list."
  (interactive)
  (let ((cwd (agy-emash--default-cwd)))
    (with-current-buffer (get-buffer-create agy-emash-session-buffer-name)
      (setq agy-emash-session--cwd cwd))
    (agy-emash-session-refresh)))

;;;###autoload
(defun agy-emash-new-session (&optional cwd)
  "Start a new Antigravity ACP session in CWD (defaults to project root)."
  (interactive)
  (let ((dir (expand-file-name (or cwd (agy-emash--default-cwd)))))
    (message "Starting new agy session in %s…" (abbreviate-file-name dir))
    (agy-emash-acp-ensure
     (lambda (ok conn-or-err)
       (if (not ok)
           (message "agy-emash connect failed: %s"
                    (agy-emash-acp-error-message conn-or-err))
         (agy-emash-acp-session-new
          conn-or-err dir
          (lambda (new-ok res)
            (if (not new-ok)
                (message "session/new failed: %s"
                         (agy-emash-acp-error-message res))
              (let* ((sid (agy-emash-acp--hash-get res "sessionId"))
                     (buf (agy-emash--prepare-chat-buffer sid dir "New Session")))
                (agy-emash--bind-session buf conn-or-err sid dir "New Session")
                (with-current-buffer buf
                  (agy-emash--apply-session-meta res)
                  (agy-emash--apply-default-config buf conn-or-err sid)
                  (goto-char (point-max)))
                (pop-to-buffer buf)))))))
     #'agy-emash-input-handle-permission)))

;;;###autoload
(defun agy-emash-open-session (session-id &optional cwd title)
  "Open existing SESSION-ID in a chat buffer and replay its history."
  (interactive "sSession ID: ")
  (let ((existing (gethash session-id agy-emash--chat-buffers)))
    (if (and (buffer-live-p existing)
             (with-current-buffer existing
               (agy-emash-acp-live-p agy-emash--conn)))
        (pop-to-buffer existing)
      (let* ((dir (expand-file-name (or cwd (agy-emash--default-cwd))))
             (buf (agy-emash--prepare-chat-buffer session-id dir title)))
        (pop-to-buffer buf)
        (agy-emash-acp-ensure
         (lambda (ok conn-or-err)
           (if (not ok)
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (agy-emash-render-error
                    (agy-emash-acp-error-message conn-or-err))))
             (agy-emash--bind-session buf conn-or-err session-id dir title)
             (with-current-buffer buf
               (agy-emash-render-begin-replay))
             (agy-emash-acp-session-load
              conn-or-err session-id dir
              (lambda (load-ok res)
                (when (buffer-live-p buf)
                  (with-current-buffer buf
                    (agy-emash-render-finish-replay)
                    (if load-ok
                        (progn
                          (agy-emash--apply-session-meta res)
                          (agy-emash--apply-default-config
                           buf conn-or-err session-id)
                          (goto-char (point-max)))
                      (agy-emash-render-error
                       (agy-emash-acp-error-message res)))))))))
         #'agy-emash-input-handle-permission)))))

(defun agy-emash-reload-session (&optional load-all)
  "Clear the current transcript and reload it from ACP via `session/load'.
With prefix argument LOAD-ALL (`C-u C-c C-r'), render every turn instead of
trimming to `agy-emash-max-replay-turns'."
  (interactive "P")
  (unless (and agy-emash--session-id (agy-emash-acp-live-p agy-emash--conn))
    (user-error "No active ACP session in this buffer"))
  (let ((buf (current-buffer))
        (conn agy-emash--conn)
        (sid agy-emash--session-id)
        (dir default-directory))
    (let ((inhibit-read-only t)
          (buffer-undo-list t))
      (erase-buffer))
    (agy-emash-render-reset-state)
    (agy-emash-input-setup)
    (agy-emash-render-begin-replay load-all)
    (agy-emash-acp-session-load
     conn sid dir
     (lambda (ok res)
       (when (buffer-live-p buf)
         (with-current-buffer buf
           (agy-emash-render-finish-replay)
           (if ok
               (progn
                 (agy-emash--apply-session-meta res)
                 (goto-char (point-max)))
             (agy-emash-render-error (agy-emash-acp-error-message res)))))))))

(defun agy-emash-send-or-cancel ()
  "Submit the composer input, or cancel if busy with empty input."
  (interactive)
  (unless (and agy-emash--session-id (agy-emash-acp-live-p agy-emash--conn))
    (user-error "No active ACP session in this buffer"))
  (let* ((raw (agy-emash-input-text))
         (text (string-trim raw)))
    (cond
     ((and agy-emash-render--busy (string-empty-p text))
      (agy-emash-cancel))
     ((string-empty-p text)
      (message "Please enter a message"))
     (agy-emash-render--busy
      (user-error "A turn is currently running; press C-c C-b to cancel"))
     (t
      (let ((buf (current-buffer)))
        (agy-emash-input-record-history text)
        (agy-emash-input-clear)
        (setq agy-emash-render--busy t
              agy-emash-render--last-user-text text)
        (agy-emash-render-user-message text)
        (force-mode-line-update)
        (agy-emash-acp-session-prompt
         agy-emash--conn agy-emash--session-id text
         (lambda (ok res)
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (if ok
                   (agy-emash-render-finish-turn
                    (agy-emash-acp--hash-get res "usage")
                    (agy-emash-acp--hash-get res "stopReason"))
                 (agy-emash-render-error
                  (agy-emash-acp-error-message res))
                 (when (string-empty-p (string-trim (agy-emash-input-text)))
                   (agy-emash-input-replace raw))))))))))))

(defun agy-emash-cancel ()
  "Cancel the running turn in the current session."
  (interactive)
  (unless (and agy-emash--session-id (agy-emash-acp-live-p agy-emash--conn))
    (user-error "No active ACP session in this buffer"))
  (agy-emash-acp-session-cancel agy-emash--conn agy-emash--session-id)
  (message "Cancellation requested"))

(defun agy-emash--select-config (config-id prompt-label)
  "Prompt the user to pick a value for CONFIG-ID via `completing-read'."
  (unless (and agy-emash--session-id (agy-emash-acp-live-p agy-emash--conn))
    (user-error "No active ACP session in this buffer"))
  (let ((target nil))
    (when agy-emash-render--config-options
      (seq-doseq (opt agy-emash-render--config-options)
        (when (equal (agy-emash-acp--hash-get opt "id") config-id)
          (setq target opt))))
    (unless target
      (user-error "Config option `%s' not available yet" config-id))
    (let* ((current (agy-emash-acp--hash-get target "currentValue"))
           (options (agy-emash-acp--hash-get target "options"))
           (choices nil)
           (buf (current-buffer)))
      (seq-doseq (item options)
        (let* ((val (agy-emash-acp--hash-get item "value"))
               (name (or (agy-emash-acp--hash-get item "name") val))
               (desc (agy-emash-acp--hash-get item "description"))
               (label (if (and (stringp desc) (not (string-empty-p desc)))
                          (format "%s — %s" name desc)
                        name)))
          (push (cons label val) choices)))
      (setq choices (nreverse choices))
      (let* ((picked (completing-read
                      (format "%s (current: %s): " prompt-label (or current "-"))
                      (mapcar #'car choices) nil t))
             (val (cdr (assoc picked choices))))
        (when val
          (agy-emash-acp-set-config-option
           agy-emash--conn agy-emash--session-id config-id val
           (lambda (ok res)
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (if ok
                     (progn
                       (agy-emash--apply-session-meta res)
                       (message "%s set to %s" prompt-label val))
                   (message "Failed to update %s: %s"
                            prompt-label
                            (agy-emash-acp-error-message res))))))))))))

(defun agy-emash-select-model ()
  "Switch the active model for this session."
  (interactive)
  (agy-emash--select-config "model" "Model"))

(defun agy-emash-select-effort ()
  "Switch the thinking level (effort) for this session."
  (interactive)
  (agy-emash--select-config "thought_level" "Thinking Level"))

(defun agy-emash-select-mode ()
  "Switch the permission mode for this session."
  (interactive)
  (agy-emash--select-config "mode" "Mode"))

;;;###autoload
(defun agy-emash-answer-permission ()
  "Answer the next pending permission request (preferring the current chat)."
  (interactive)
  (agy-emash-input-answer-pending
   (when (derived-mode-p 'agy-emash-mode) (current-buffer))))

(defun agy-emash-toggle-auto-approve (&optional choose)
  "Toggle buffer-local client auto-approval between off and `all-safe'.
With prefix argument CHOOSE (`C-u C-c C-t'), pick a specific policy
(`off', `rules', `all-safe', or `all').  If enabling auto-approval while
requests are already queued for this chat, auto-approves eligible ones."
  (interactive "P")
  (let* ((choices '(("off (always ask)" . nil)
                    ("rules (safe kinds/commands + denylist)" . rules)
                    ("all-safe (auto-approve except dangerous commands)" . all-safe)
                    ("all (auto-approve everything, unsafe)" . all)))
         (next (if choose
                   (cdr (assoc (completing-read "Auto-approve policy: "
                                                (mapcar #'car choices) nil t)
                               choices))
                 (if agy-emash-auto-approve-policy nil 'all-safe))))
    (setq-local agy-emash-auto-approve-policy next)
    ;; Drain any already-queued requests in this buffer that now qualify.
    (when next
      (let ((buf (current-buffer))
            (remaining nil))
        (dolist (item agy-emash-input--pending-permissions)
          (let* ((params (plist-get item :params))
                 (oid (and (eq (plist-get item :buffer) buf)
                           (agy-emash-input--should-auto-approve-p params next)
                           (agy-emash-input--pick-allow-option params))))
            (if oid
                (agy-emash-acp-reply-permission
                 (plist-get item :conn) (plist-get item :req-id) oid)
              (push item remaining))))
        (setq agy-emash-input--pending-permissions (nreverse remaining))))
    (force-mode-line-update)
    (message "agy-emash auto-approve (this chat): %s" (or next "off"))))

;;; Account quota usage (`agy usage --json')

(defconst agy-emash-usage-buffer-name "*agy-emash-usage*"
  "Buffer name used by `agy-emash-usage'.")

(defvar agy-emash-usage-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "g") #'agy-emash-usage)
    map)
  "Keymap for `agy-emash-usage-mode'.")

(define-derived-mode agy-emash-usage-mode special-mode "AGY-Usage"
  "Major mode for viewing Antigravity account quota usage."
  (setq truncate-lines nil
        word-wrap t))

(defun agy-emash--usage-bar (fraction)
  "Render a 20-cell terminal progress bar for remaining FRACTION (0..1)."
  (let* ((clamped (max 0.0 (min 1.0 (float (or fraction 0.0)))))
         (filled (round (* clamped 20)))
         (pct (round (* clamped 100)))
         (face (cond
                ((>= clamped 0.5) 'agy-emash-tool-success-face)
                ((>= clamped 0.2) 'agy-emash-tool-pending-face)
                (t 'agy-emash-tool-error-face))))
    (concat (propertize (make-string filled ?█) 'face face 'font-lock-face face)
            (propertize (make-string (- 20 filled) ?░)
                        'face 'agy-emash-meta-face
                        'font-lock-face 'agy-emash-meta-face)
            (propertize (format " %3d%%" pct) 'face face 'font-lock-face face))))

(defun agy-emash--render-usage-json (json-str)
  "Format `agy usage --json' output JSON-STR into the current buffer."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (propertize "agy Account Quota" 'face 'bold 'font-lock-face 'bold)
            (propertize "   [g: refresh  q: quit]\n"
                        'face 'agy-emash-meta-face
                        'font-lock-face 'agy-emash-meta-face)
            (propertize "────────────────────────────────────────────────────────\n\n"
                        'face 'agy-emash-divider-face
                        'font-lock-face 'agy-emash-divider-face))
    (condition-case err
        (let* ((parsed (json-parse-string (string-trim json-str)
                                          :object-type 'hash-table))
               (cmd (agy-emash-acp--hash-get parsed "command"))
               (data (agy-emash-acp--hash-get cmd "data"))
               (groups (agy-emash-acp--hash-get data "groups"))
               (fallback (agy-emash-acp--hash-get parsed "response")))
          (if (and (sequencep groups) (> (length groups) 0))
              (seq-doseq (grp groups)
                (let ((gname (or (agy-emash-acp--hash-get grp "name") "Group"))
                      (gdesc (agy-emash-acp--hash-get grp "description"))
                      (buckets (agy-emash-acp--hash-get grp "buckets")))
                  (insert (propertize (concat gname "\n")
                                      'face 'agy-emash-prompt-face
                                      'font-lock-face 'agy-emash-prompt-face))
                  (when (and (stringp gdesc) (not (string-empty-p gdesc)))
                    (insert (propertize (concat "  " gdesc "\n")
                                        'face 'agy-emash-meta-face
                                        'font-lock-face 'agy-emash-meta-face)))
                  (when (sequencep buckets)
                    (seq-doseq (b buckets)
                      (let* ((bname (or (agy-emash-acp--hash-get b "name")
                                        (agy-emash-acp--hash-get b "window")
                                        "Quota"))
                             (frac (agy-emash-acp--hash-get b "remaining_fraction"))
                             (bdesc (agy-emash-acp--hash-get b "description"))
                             (rtime (agy-emash-acp--hash-get b "reset_time")))
                        (insert (format "  %-26s %s\n"
                                        bname
                                        (agy-emash--usage-bar frac)))
                        (cond
                         ((and (stringp bdesc) (not (string-empty-p bdesc)))
                          (insert (propertize (concat "    " bdesc "\n")
                                              'face 'agy-emash-meta-face
                                              'font-lock-face 'agy-emash-meta-face)))
                         ((and (stringp rtime)
                               (not (string-prefix-p "1970-01-01" rtime)))
                          (insert (propertize (format "    Resets: %s\n" rtime)
                                              'face 'agy-emash-meta-face
                                              'font-lock-face 'agy-emash-meta-face)))))))
                  (insert "\n")))
            (insert (or fallback "No quota data returned.\n"))))
      (error
       (insert (propertize (format "Failed to parse `agy usage --json': %s\n\n"
                                   (error-message-string err))
                           'face 'agy-emash-tool-error-face)
               json-str)))
    (goto-char (point-min))))

;;;###autoload
(defun agy-emash-usage ()
  "Display Antigravity account quota usage via `agy usage --json'."
  (interactive)
  (unless (executable-find agy-emash-executable)
    (user-error "Cannot find `%s' in PATH" agy-emash-executable))
  (let ((buf (get-buffer-create agy-emash-usage-buffer-name))
        (chunks nil))
    (with-current-buffer buf
      (unless (derived-mode-p 'agy-emash-usage-mode)
        (agy-emash-usage-mode))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Fetching account quota via `agy usage --json'…\n"
                            'face 'agy-emash-meta-face))))
    (pop-to-buffer buf)
    (make-process
     :name "agy-emash-usage"
     :command (list agy-emash-executable "usage" "--json")
     :connection-type 'pipe
     :coding 'utf-8-unix
     :noquery t
     :filter (lambda (_p chunk) (push chunk chunks))
     :sentinel
     (lambda (proc _ev)
       (when (memq (process-status proc) '(exit signal))
         (let ((out (apply #'concat (nreverse chunks)))
               (code (process-exit-status proc)))
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (if (zerop code)
                   (agy-emash--render-usage-json out)
                 (let ((inhibit-read-only t))
                   (erase-buffer)
                   (insert (propertize
                            (format "`agy usage --json' exited with code %d:\n%s\n"
                                    code out)
                            'face 'agy-emash-tool-error-face))))))))))))

;;;###autoload
(defun agy-emash-disconnect ()
  "Stop the shared background `agy acp' process."
  (interactive)
  (if (agy-emash-acp-live-p agy-emash-acp--default-conn)
      (progn
        (agy-emash-acp-stop agy-emash-acp--default-conn)
        (message "agy-emash disconnected"))
    (message "agy-emash is not connected")))

(defun agy-emash--sync-live-buffers ()
  "Migrate all live `agy-emash-mode' buffers to current modeline and naming."
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (derived-mode-p 'agy-emash-mode)
          (setq-local mode-line-process nil)
          (unless (member '(:eval (agy-emash-render-mode-line))
                          mode-line-misc-info)
            (setq-local mode-line-misc-info
                        (append (copy-sequence (default-value 'mode-line-misc-info))
                                '((:eval (agy-emash-render-mode-line))))))
          (when agy-emash--session-id
            (let ((target (agy-emash--buffer-name
                           agy-emash--session-id agy-emash-render--title)))
              (unless (equal (buffer-name) target)
                (rename-buffer target t))))
          (force-mode-line-update))))))

;;;###autoload
(defun agy-emash-reload ()
  "Reload all local `agy-emash' source modules and refresh face defaults.
Preserves live ACP connections and chat buffers; if called inside a chat
buffer, reloads its transcript so updated styling takes effect immediately."
  (interactive)
  (let* ((dir (file-name-directory (or (locate-library "agy-emash.el")
                                       (locate-library "agy-emash")
                                       (user-error "Cannot locate agy-emash source"))))
         (files '("agy-emash-acp.el"
                  "agy-emash-ui.el"
                  "agy-emash-markdown.el"
                  "agy-emash-render.el"
                  "agy-emash-input.el"
                  "agy-emash-session.el"
                  "agy-emash.el")))
    ;; Clear cached default face specs before reloading so `defface' installs
    ;; updated defaults while keeping user/theme overrides intact.
    (dolist (face (face-list))
      (when (string-prefix-p "agy-emash-" (symbol-name face))
        (put face 'face-defface-spec nil)))
    (dolist (f files)
      (load (expand-file-name f dir) nil t))
    (dolist (face (face-list))
      (when (string-prefix-p "agy-emash-" (symbol-name face))
        (face-spec-recalc face nil)))
    (agy-emash--sync-live-buffers)
    (when (and (derived-mode-p 'agy-emash-mode)
               agy-emash--session-id
               (agy-emash-acp-live-p agy-emash--conn))
      (agy-emash-reload-session))
    (message "Reloaded agy-emash from %s" dir)))

(provide 'agy-emash)
;;; agy-emash.el ends here
