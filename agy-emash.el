;;; agy-emash.el --- TUI-first Antigravity CLI (agy) ACP client on emash-core -*- lexical-binding: t; -*-

;; Author: agy-emash contributors
;; Version: 0.2.0
;; Package-Requires: ((emacs "28.1") (emash-core "0.1.0"))
;; Keywords: tools, ai, acp
;; URL: https://github.com/pandaye/agy-emash

;;; Commentary:
;; Thin ACP client for Antigravity CLI (`agy acp --stdio') built on `emash-core'.
;; Shared UI, Markdown, streaming transcript, composer, and session-list views
;; come from `emash-core'; this package owns only the ACP transport, event/tool
;; mapping, permission prompts, and `agy usage --json' quota panel.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emash-core)
(require 'agy-emash-acp)

(defcustom agy-emash-default-model "gemini-4-hydrogen"
  "Default model ID (`configId: \"model\"') applied when opening a session."
  :type '(choice (string :tag "Model ID (e.g. gemini-4-hydrogen)")
                 (const :tag "Server default" nil))
  :group 'emash)

(defcustom agy-emash-default-effort "high"
  "Default thinking level (`configId: \"thought_level\"') when opening a session."
  :type '(choice (string :tag "Thinking level (low/medium/high/xhigh)")
                 (const :tag "Server default" nil))
  :group 'emash)

(defconst agy-emash-session-buffer-name "*agy-emash-sessions*"
  "Name of the agy-emash session list buffer.")

(defconst agy-emash-usage-buffer-name "*agy-emash-usage*"
  "Buffer name used by `agy-emash-usage'.")

(defvar agy-emash--chat-buffers (make-hash-table :test 'equal)
  "Map from ACP session ID to live chat buffer.")

;;; Buffer-local ACP state

(defvar-local agy-emash--conn nil
  "ACP connection bound to this chat buffer.")

(defvar-local agy-emash--session-id nil
  "ACP session ID bound to this chat buffer.")

(defvar-local agy-emash--replay-events nil
  "Reversed list of buffered transcript updates during `session/load'.")

(defvar-local agy-emash--replay-limit nil
  "Effective turn limit for current `session/load' replay (nil = all).")

(defvar-local agy-emash--config-options nil
  "Vector/list of latest ACP `configOptions' hash-tables.")

(defvar-local agy-emash--model-fallback nil
  "Fallback model label from `models.currentModelId'.")

(defvar-local agy-emash--available-commands nil
  "Vector/list of latest ACP `availableCommands' hash-tables.")

;;; Major mode

(defvar agy-emash-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-u") #'agy-emash-usage)
    map)
  "Keymap for `agy-emash-mode' (inherits from `emash-mode-map').")

(defun agy-emash--reset-state ()
  "Reset ACP-local replay state during transcript reset."
  (setq agy-emash--replay-events nil
        agy-emash--replay-limit nil))

(defun agy-emash--on-kill-buffer ()
  "Unregister ACP routing when chat buffer is killed."
  (when (and agy-emash--conn agy-emash--session-id)
    (agy-emash-acp-register-session agy-emash--conn agy-emash--session-id nil))
  (when agy-emash--session-id
    (remhash agy-emash--session-id agy-emash--chat-buffers)))

(defun agy-emash--buffer-name (session-id &optional title)
  "Compute a readable buffer name for SESSION-ID and optional TITLE."
  (format "agy: %s" (emash-chat-short-title session-id title)))

(defun agy-emash--update-buffer-title (title)
  "Rename the current chat buffer to reflect updated session TITLE."
  (let ((trimmed (and (stringp title) (string-trim title))))
    (when (and trimmed (not (string-empty-p trimmed)))
      (let ((target (agy-emash--buffer-name
                     (or agy-emash--session-id "session") trimmed)))
        (unless (equal (buffer-name) target)
          (rename-buffer target t))))))

(defun agy-emash--config-current (config-id &optional prefer-name)
  "Return the current value string for CONFIG-ID from `configOptions'."
  (let ((found nil))
    (when agy-emash--config-options
      (seq-doseq (opt agy-emash--config-options)
        (when (equal (emash-hash-get opt "id") config-id)
          (let ((cur (emash-hash-get opt "currentValue"))
                (options (emash-hash-get opt "options")))
            (setq found cur)
            (when (and prefer-name cur (sequencep options))
              (seq-doseq (item options)
                (when (equal (emash-hash-get item "value") cur)
                  (when-let* ((name (emash-hash-get item "name")))
                    (setq found name)))))))))
    found))

(defun agy-emash--mode-line-items ()
  "Return mode-line item list for `agy-emash-mode'."
  (let* ((model-raw (or (agy-emash--config-current "model" t)
                        agy-emash--model-fallback
                        "agy"))
         (model (propertize model-raw 'face 'emash-prompt-face))
         (effort (agy-emash--config-current "thought_level"))
         (mode (agy-emash--config-current "mode")))
    (list model effort mode)))

(defun agy-emash--command-alist ()
  "Return `/` command completion alist from ACP `availableCommands'."
  (let ((alist nil))
    (when agy-emash--available-commands
      (seq-doseq (cmd agy-emash--available-commands)
        (let ((name (emash-hash-get cmd "name"))
              (desc (emash-hash-get cmd "description")))
          (when (stringp name)
            (push (cons (concat "/" name) (or desc "")) alist)))))
    (nreverse alist)))

(define-derived-mode agy-emash-mode emash-mode "AGY"
  "Major mode for interacting with Antigravity CLI (`agy') over ACP."
  (setq-local emash-transcript-title-fn #'agy-emash--update-buffer-title
              emash-transcript-mode-line-fn #'agy-emash--mode-line-items
              emash-composer-command-alist-fn #'agy-emash--command-alist
              emash-chat--send-fn #'agy-emash-send-or-cancel
              emash-chat--cancel-fn #'agy-emash-cancel
              emash-chat--select-model-fn #'agy-emash-select-model
              emash-chat--select-effort-fn #'agy-emash-select-effort
              emash-chat--select-mode-fn #'agy-emash-select-mode
              emash-chat--sessions-fn #'agy-emash
              emash-chat--reload-fn #'agy-emash-reload-session
              emash-chat--kill-fn #'agy-emash--on-kill-buffer)
  (add-hook 'emash-transcript-reset-hook #'agy-emash--reset-state nil t))

;;; Tool rendering (`tool_call' / `tool_call_update')

(defun agy-emash--tool-output-text (upd)
  "Extract human-readable output text from ACP tool update UPD."
  (let ((content (emash-hash-get upd "content"))
        (raw-out (emash-hash-get upd "rawOutput"))
        (chunks nil))
    (when (sequencep content)
      (seq-doseq (item content)
        (let* ((inner (emash-hash-get item "content"))
               (txt (or (emash-hash-get inner "text")
                        (emash-hash-get item "text"))))
          (when (stringp txt)
            (push txt chunks)))))
    (cond
     (chunks (string-join (nreverse chunks) "\n"))
     ((stringp raw-out) raw-out)
     ((hash-table-p raw-out)
      (unless (zerop (hash-table-count raw-out))
        (or (emash-hash-get raw-out "output")
            (json-serialize raw-out))))
     (t nil))))

(defun agy-emash--tool-location (upd)
  "Return the first file path from ACP UPD's `locations', or nil."
  (let ((locs (emash-hash-get upd "locations")))
    (when (and (sequencep locs) (> (length locs) 0))
      (emash-hash-get (elt locs 0) "path"))))

(defun agy-emash--extract-diff-hunks (upd)
  "Extract ((PATH OLD NEW) . SEP-BETWEEN-P) from ACP tool update UPD."
  (let* ((content (emash-hash-get upd "content"))
         (raw-in (or (emash-hash-get upd "rawInput")
                     (emash-hash-get upd "args")))
         (hunks nil))
    (when (sequencep content)
      (seq-doseq (item content)
        (when (equal (emash-hash-get item "type") "diff")
          (push (list (emash-hash-get item "path")
                      (emash-hash-get item "oldText")
                      (emash-hash-get item "newText"))
                hunks))))
    (cond
     (hunks (cons (nreverse hunks) nil))
     ((hash-table-p raw-in)
      (let ((path (or (emash-hash-get raw-in "Path")
                      (emash-hash-get raw-in "path")
                      (emash-hash-get raw-in "TargetFile")))
            (target (emash-hash-get raw-in "Target"))
            (repl (emash-hash-get raw-in "Replacement"))
            (edits (emash-hash-get raw-in "Edits"))
            (written (or (emash-hash-get raw-in "Content")
                         (emash-hash-get raw-in "CodeContent"))))
        (cond
         ((or target repl)
          (cons (list (list path (or target "") (or repl ""))) nil))
         ((sequencep edits)
          (let ((list-h nil)
                (first t))
            (seq-doseq (ed edits)
              (push (list (when first path)
                          (or (emash-hash-get ed "Target") "")
                          (or (emash-hash-get ed "Replacement") ""))
                    list-h)
              (setq first nil))
            (when list-h
              (cons (nreverse list-h) t))))
         (written
          (cons (list (list path nil written)) nil))))))))

(defun agy-emash-render-tool-update (upd)
  "Render or update a tool card from ACP `tool_call' / `tool_call_update' UPD."
  (let* ((call-id (or (emash-hash-get upd "toolCallId") "tool"))
         (name (or (emash-hash-get upd "name") "tool"))
         (title (or (emash-hash-get upd "title") name))
         (kind (emash-hash-get upd "kind"))
         (status (or (emash-hash-get upd "status") "in_progress"))
         (raw-in (or (emash-hash-get upd "rawInput")
                     (emash-hash-get upd "args")))
         (raw-out (emash-hash-get upd "rawOutput"))
         (out-text (agy-emash--tool-output-text upd))
         (loc (agy-emash--tool-location upd))
         (cmd (and (hash-table-p raw-in)
                   (or (emash-hash-get raw-in "CommandLine")
                       (emash-hash-get raw-in "command"))))
         (exit-code (and (hash-table-p raw-out)
                         (emash-hash-get raw-out "exit_code")))
         (diff-spec (when (equal kind "edit")
                      (agy-emash--extract-diff-hunks upd)))
         (diff-body (when diff-spec
                      (emash-transcript-format-diff-hunks
                       (car diff-spec) (cdr diff-spec))))
         (status-note (pcase status
                        ("pending" (propertize "  [awaiting approval]"
                                               'face 'emash-tool-pending-face))
                        ("in_progress" (propertize "  …" 'face 'emash-meta-face))
                        ((or "failed" "error")
                         (propertize "  [failed]" 'face 'emash-tool-error-face))
                        ("cancelled"
                         (propertize "  [cancelled]" 'face 'emash-meta-face))
                        (_ "")))
         (subtitle (unless (equal title name)
                     (propertize (format " (%s)" name) 'face 'emash-meta-face)))
         (body (emash-transcript-format-tool-body
                :kind kind :cmd cmd :raw-in raw-in :out-text out-text
                :diff-body diff-body :exit-code exit-code
                :pending-note (when (equal status "pending")
                                "  ⏸ waiting for approval…"))))
    (when (hash-table-p emash-transcript--tools)
      (puthash call-id upd emash-transcript--tools))
    (emash-transcript-upsert-tool-card
     call-id :title title :subtitle subtitle :status status
     :status-note status-note :body body :location loc)))

;;; ACP `session/update' dispatcher & replay

(defun agy-emash-render-begin-replay (&optional load-all)
  "Enter buffered replay mode for `session/load'."
  (setq emash-transcript--replaying t
        agy-emash--replay-events nil
        agy-emash--replay-limit (if load-all nil emash-max-replay-turns)))

(defun agy-emash-render-finish-replay ()
  "Render buffered `session/load' updates in one non-flickering pass."
  (let* ((events (nreverse agy-emash--replay-events))
         (limit agy-emash--replay-limit)
         (sliced (emash-transcript-slice-recent-turns
                  events limit
                  (lambda (ev)
                    (equal (emash-hash-get ev "sessionUpdate")
                           "user_message_chunk"))))
         (hidden (car sliced))
         (kept (cdr sliced)))
    (setq emash-transcript--replaying nil
          agy-emash--replay-events nil
          agy-emash--replay-limit nil)
    (let ((inhibit-redisplay t))
      (when (> hidden 0)
        (emash-transcript-insert-hidden-notice
         (format "… %d earlier turn%s hidden (showing latest %d; press C-u C-c C-r to load all) …\n\n"
                 hidden (if (= hidden 1) "" "s") limit)))
      (let ((emash-transcript--replaying t))
        (dolist (upd kept)
          (agy-emash--dispatch-update upd)))
      (emash-transcript-flush-stream t))))

(defun agy-emash--dispatch-update (upd)
  "Immediately render one ACP `session/update' hash-table UPD."
  (when (hash-table-p upd)
    (let ((kind (emash-hash-get upd "sessionUpdate")))
      (pcase kind
        ("user_message_chunk"
         (let* ((content (emash-hash-get upd "content"))
                (text (emash-hash-get content "text")))
           (when (and (stringp text) (not (string-empty-p text)))
             (if (and (not emash-transcript--replaying)
                      (equal (string-trim text) emash-transcript--last-user-text))
                 (setq emash-transcript--last-user-text nil)
               (emash-transcript-user-message text)))))
        ("agent_thought_chunk"
         (let* ((content (emash-hash-get upd "content"))
                (text (emash-hash-get content "text")))
           (emash-transcript-thought-chunk text)))
        ("agent_message_chunk"
         (let* ((content (emash-hash-get upd "content"))
                (text (emash-hash-get content "text")))
           (emash-transcript-assistant-chunk text)))
        ((or "tool_call" "tool_call_update")
         (agy-emash-render-tool-update upd))
        ("usage_update"
         (setq emash-transcript--ctx-used (emash-hash-get upd "used")
               emash-transcript--ctx-size (emash-hash-get upd "size"))
         (force-mode-line-update))
        ("config_option_update"
         (setq agy-emash--config-options (emash-hash-get upd "configOptions"))
         (force-mode-line-update))
        ("available_commands_update"
         (setq agy-emash--available-commands
               (emash-hash-get upd "availableCommands")))
        ("session_info_update"
         (emash-transcript-set-title (emash-hash-get upd "title")))))))

(defun agy-emash-render-handle-update (upd)
  "Handle one ACP `session/update' hash-table UPD in current chat buffer."
  (when (hash-table-p upd)
    (let ((kind (emash-hash-get upd "sessionUpdate")))
      (if (and emash-transcript--replaying
               (member kind '("user_message_chunk"
                              "agent_thought_chunk"
                              "agent_message_chunk"
                              "tool_call"
                              "tool_call_update")))
          (push upd agy-emash--replay-events)
        (agy-emash--dispatch-update upd)))))

;;; Permissions (`session/request_permission')

(defun agy-emash--extract-command (params)
  "Extract shell CommandLine string from permission PARAMS, or nil."
  (let* ((tc (emash-hash-get params "toolCall"))
         (raw (or (emash-hash-get tc "rawInput")
                  (emash-hash-get tc "args"))))
    (and (hash-table-p raw)
         (or (emash-hash-get raw "CommandLine")
             (emash-hash-get raw "command")))))

(defun agy-emash--pick-allow-option (params)
  "Return the best allow `optionId' from permission PARAMS, or nil."
  (let ((options (emash-hash-get params "options"))
        (allow-once nil)
        (allow-any nil))
    (when (sequencep options)
      (seq-doseq (opt options)
        (let ((kind (emash-hash-get opt "kind"))
              (oid (emash-hash-get opt "optionId")))
          (when oid
            (cond
             ((equal kind "allow_once") (unless allow-once (setq allow-once oid)))
             ((and (stringp kind) (string-prefix-p "allow" kind))
              (unless allow-any (setq allow-any oid))))))))
    (or allow-once allow-any)))

(defun agy-emash--should-auto-approve-p (params policy)
  "Return non-nil if ACP permission PARAMS auto-approves under POLICY."
  (let* ((tc (emash-hash-get params "toolCall"))
         (kind (emash-hash-get tc "kind"))
         (cmd (agy-emash--extract-command params)))
    (emash-composer-should-auto-approve-p kind cmd policy)))

(defun agy-emash--prompt-permission-item (item)
  "Interactively resolve ACP queued permission ITEM."
  (let* ((conn (plist-get item :conn))
         (req-id (plist-get item :id))
         (params (plist-get item :params))
         (title (plist-get item :title))
         (cmd (agy-emash--extract-command params))
         (options (emash-hash-get params "options"))
         (choices nil))
    (when (sequencep options)
      (seq-doseq (opt options)
        (let ((name (or (emash-hash-get opt "name")
                        (emash-hash-get opt "optionId")))
              (oid (emash-hash-get opt "optionId")))
          (when oid
            (push (cons name oid) choices)))))
    (setq choices (nreverse choices))
    (if (or (null choices) (not (agy-emash-acp-live-p conn)))
        (when (agy-emash-acp-live-p conn)
          (agy-emash-acp-reply-permission-cancelled conn req-id))
      (let ((detail (if (and cmd (not (equal cmd title)))
                        (format "%s — %s" title cmd)
                      title)))
        (condition-case nil
            (let* ((prompt (format "agy permission [%s]: " detail))
                   (picked (if (functionp emash-composer-permission-reader)
                               (funcall emash-composer-permission-reader
                                        prompt (mapcar #'car choices))
                             (completing-read prompt (mapcar #'car choices) nil t)))
                   (oid (cdr (assoc picked choices))))
              (if oid
                  (agy-emash-acp-reply-permission conn req-id oid)
                (agy-emash-acp-reply-permission-cancelled conn req-id)))
          (quit
           (agy-emash-acp-reply-permission-cancelled conn req-id)))))))

(defun agy-emash-input-handle-permission (conn req-id params)
  "Handle ACP `session/request_permission' via shared composer queue."
  (let* ((sid (emash-hash-get params "sessionId"))
         (chat-buf (and sid (gethash sid agy-emash--chat-buffers)))
         (tc (emash-hash-get params "toolCall"))
         (title (or (emash-hash-get tc "title")
                    (emash-hash-get tc "name")
                    "tool call"))
         (policy (if (buffer-live-p chat-buf)
                     (buffer-local-value 'emash-auto-approve-policy chat-buf)
                   emash-auto-approve-policy))
         (allow-oid (and policy
                         (agy-emash--should-auto-approve-p params policy)
                         (agy-emash--pick-allow-option params))))
    (if allow-oid
        (agy-emash-acp-reply-permission conn req-id allow-oid)
      (emash-composer-enqueue-or-prompt
       (list :id req-id
             :tag 'agy
             :conn conn
             :params params
             :session-id sid
             :buffer chat-buf
             :title title
             :prompt-fn #'agy-emash--prompt-permission-item
             :cancel-fn (lambda (it)
                          (when (agy-emash-acp-live-p (plist-get it :conn))
                            (agy-emash-acp-reply-permission-cancelled
                             (plist-get it :conn) (plist-get it :id))))
             :auto-approve-fn (lambda (it pol)
                                (when-let* ((p (plist-get it :params))
                                            ((agy-emash--should-auto-approve-p p pol))
                                            (oid (agy-emash--pick-allow-option p)))
                                  (agy-emash-acp-reply-permission
                                   (plist-get it :conn) (plist-get it :id) oid)
                                  t)))
       (functionp emash-composer-permission-reader)))))

;;; Session lifecycle & buffer binding

(defun agy-emash--config-option-available-p (config-options config-id value)
  "Return non-nil when CONFIG-ID in CONFIG-OPTIONS admits VALUE."
  (let ((ok nil))
    (when (and (stringp value) (sequencep config-options))
      (seq-doseq (opt config-options)
        (when (equal (emash-hash-get opt "id") config-id)
          (let ((items (emash-hash-get opt "options")))
            (when (sequencep items)
              (seq-doseq (item items)
                (when (equal (emash-hash-get item "value") value)
                  (setq ok t))))))))
    ok))

(defun agy-emash--apply-session-meta (res)
  "Store `configOptions' and fallback model info from ACP response RES."
  (when-let* ((opts (emash-hash-get res "configOptions")))
    (setq agy-emash--config-options opts))
  (when-let* ((models (emash-hash-get res "models"))
              (cur-id (emash-hash-get models "currentModelId")))
    (let ((label cur-id)
          (avail (emash-hash-get models "availableModels")))
      (when (sequencep avail)
        (seq-doseq (m avail)
          (when (equal (emash-hash-get m "modelId") cur-id)
            (when-let* ((name (emash-hash-get m "name")))
              (setq label name)))))
      (setq agy-emash--model-fallback label)))
  (force-mode-line-update))

(defun agy-emash--apply-default-config (buf conn session-id)
  "Apply `agy-emash-default-model' and `agy-emash-default-effort' to BUF."
  (when (and (buffer-live-p buf) (agy-emash-acp-live-p conn))
    (with-current-buffer buf
      (let* ((opts agy-emash--config-options)
             (cur-model (agy-emash--config-current "model"))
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
                    (let* ((cur-opts agy-emash--config-options)
                           (cur-effort (agy-emash--config-current "thought_level"))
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

(defun agy-emash--bind-session (buf conn session-id cwd &optional title)
  "Bind chat buffer BUF to CONN and SESSION-ID in CWD."
  (with-current-buffer buf
    (setq default-directory (file-name-as-directory (expand-file-name cwd))
          agy-emash--conn conn
          agy-emash--session-id session-id
          emash-chat--backend "agy"
          emash-chat--session-id session-id
          emash-transcript--title title)
    (puthash session-id buf agy-emash--chat-buffers)
    (agy-emash-acp-register-session
     conn session-id
     (lambda (upd _params)
       (when (buffer-live-p buf)
         (with-current-buffer buf
           (agy-emash-render-handle-update upd)))))))

(defun agy-emash--prepare-chat-buffer (session-id cwd &optional title)
  "Return a fresh initialized `agy-emash-mode' chat buffer."
  (let ((buf (generate-new-buffer (agy-emash--buffer-name session-id title))))
    (with-current-buffer buf
      (setq default-directory (file-name-as-directory (expand-file-name cwd)))
      (agy-emash-mode))
    buf))

;;; Chat actions

(defun agy-emash-reload-session (&optional load-all)
  "Clear transcript and reload it from ACP via `session/load'."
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
    (emash-transcript-reset-state)
    (emash-composer-setup)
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
             (emash-transcript-error (agy-emash-acp-error-message res)))))))))

(defun agy-emash-send-or-cancel (&optional _arg)
  "Submit composer input, or cancel if busy with empty input."
  (interactive)
  (unless (and agy-emash--session-id (agy-emash-acp-live-p agy-emash--conn))
    (user-error "No active ACP session in this buffer"))
  (let* ((raw (emash-composer-text))
         (text (string-trim raw)))
    (cond
     ((and emash-transcript--busy (string-empty-p text))
      (agy-emash-cancel))
     ((string-empty-p text)
      (message "Please enter a message"))
     (emash-transcript--busy
      (user-error "A turn is currently running; press C-c C-b to cancel"))
     (t
      (let ((buf (current-buffer)))
        (emash-composer-record-history text)
        (emash-composer-clear)
        (setq emash-transcript--busy t
              emash-transcript--last-user-text text)
        (emash-transcript-user-message text)
        (force-mode-line-update)
        (agy-emash-acp-session-prompt
         agy-emash--conn agy-emash--session-id text
         (lambda (ok res)
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (if ok
                   (let* ((u (emash-hash-get res "usage"))
                          (tot (and (hash-table-p u)
                                    (emash-hash-get u "totalTokens")))
                          (out (and (hash-table-p u)
                                    (emash-hash-get u "outputTokens"))))
                     (emash-transcript-finish-turn
                      tot out (emash-hash-get res "stopReason") '("end_turn")))
                 (emash-transcript-error (agy-emash-acp-error-message res))
                 (when (string-empty-p (string-trim (emash-composer-text)))
                   (emash-composer-replace raw))))))))))))

(defun agy-emash-cancel ()
  "Cancel the running turn in the current ACP session."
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
    (when agy-emash--config-options
      (seq-doseq (opt agy-emash--config-options)
        (when (equal (emash-hash-get opt "id") config-id)
          (setq target opt))))
    (unless target
      (user-error "Config option `%s' not available yet" config-id))
    (let* ((current (emash-hash-get target "currentValue"))
           (options (emash-hash-get target "options"))
           (choices nil)
           (buf (current-buffer)))
      (seq-doseq (item options)
        (let* ((val (emash-hash-get item "value"))
               (name (or (emash-hash-get item "name") val))
               (desc (emash-hash-get item "description"))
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
  "Switch the active model for this ACP session."
  (interactive)
  (agy-emash--select-config "model" "Model"))

(defun agy-emash-select-effort ()
  "Switch the thinking level for this ACP session."
  (interactive)
  (agy-emash--select-config "thought_level" "Thinking Level"))

(defun agy-emash-select-mode ()
  "Switch the permission mode for this ACP session."
  (interactive)
  (agy-emash--select-config "mode" "Mode"))

;;;###autoload
(defun agy-emash-answer-permission ()
  "Answer the next pending permission request (preferring current chat)."
  (interactive)
  (emash-composer-answer-pending
   (when (derived-mode-p 'agy-emash-mode) (current-buffer))))

;;; Session list (`*agy-emash-sessions*')

(defun agy-emash--normalize-sessions (sessions)
  "Convert ACP SESSIONS sequence into normalized `emash-session' plists."
  (let ((items nil))
    (when (sequencep sessions)
      (seq-doseq (s sessions)
        (push (list :id (or (emash-hash-get s "sessionId") "")
                    :cwd (or (emash-hash-get s "cwd") "")
                    :title (or (emash-hash-get s "title") "Untitled")
                    :updated (emash-hash-get s "updatedAt")
                    :running nil)
              items)))
    (nreverse items)))

(defun agy-emash-session-render (sessions)
  "Render ACP SESSIONS sequence into the current session list buffer."
  (emash-session-render
   (agy-emash--normalize-sessions sessions)
   :heading "agy-emash Sessions"
   :help "   [RET: open  c: new  u: usage  g: refresh  q: quit]\n"))

(defun agy-emash-session-refresh ()
  "Fetch the latest session list from ACP and repaint `*agy-emash-sessions*'."
  (interactive)
  (let ((buf (get-buffer-create agy-emash-session-buffer-name))
        (cwd (or (and (get-buffer agy-emash-session-buffer-name)
                      (buffer-local-value 'emash-session--cwd
                                          (get-buffer agy-emash-session-buffer-name)))
                 default-directory)))
    (with-current-buffer buf
      (unless (derived-mode-p 'emash-session-list-mode)
        (emash-session-list-mode))
      (let ((map (copy-keymap emash-session-list-mode-map)))
        (define-key map (kbd "u") #'agy-emash-usage)
        (use-local-map map))
      (setq-local emash-session--cwd cwd
                  emash-session--open-fn #'agy-emash-open-session
                  emash-session--new-fn #'agy-emash-new-session
                  emash-session--refresh-fn #'agy-emash-session-refresh)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Loading sessions from agy acp…\n"
                            'face 'emash-meta-face))))
    (agy-emash-acp-ensure
     (lambda (ok conn-or-err)
       (if (not ok)
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (let ((inhibit-read-only t))
                 (erase-buffer)
                 (insert (propertize
                          (format "Failed to connect to agy acp: %s\n"
                                  (agy-emash-acp-error-message conn-or-err))
                          'face 'emash-tool-error-face)))))
         (agy-emash-acp-session-list
          conn-or-err cwd
          (lambda (list-ok res)
            (when (buffer-live-p buf)
              (with-current-buffer buf
                (if list-ok
                    (agy-emash-session-render
                     (emash-hash-get res "sessions"))
                  (let ((inhibit-read-only t))
                    (erase-buffer)
                    (insert (propertize
                             (format "session/list failed: %s\n"
                                     (agy-emash-acp-error-message res))
                             'face 'emash-tool-error-face))))))))))
     #'agy-emash-input-handle-permission)
    (pop-to-buffer buf)))

;;; Account quota usage (`agy usage --json')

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
                ((>= clamped 0.5) 'emash-tool-success-face)
                ((>= clamped 0.2) 'emash-tool-pending-face)
                (t 'emash-tool-error-face))))
    (concat (propertize (make-string filled ?█) 'face face 'font-lock-face face)
            (propertize (make-string (- 20 filled) ?░)
                        'face 'emash-meta-face
                        'font-lock-face 'emash-meta-face)
            (propertize (format " %3d%%" pct) 'face face 'font-lock-face face))))

(defun agy-emash--render-usage-json (json-str)
  "Format `agy usage --json' output JSON-STR into the current buffer."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (propertize "agy Account Quota" 'face 'bold 'font-lock-face 'bold)
            (propertize "   [g: refresh  q: quit]\n"
                        'face 'emash-meta-face
                        'font-lock-face 'emash-meta-face)
            (propertize "────────────────────────────────────────────────────────\n\n"
                        'face 'emash-divider-face
                        'font-lock-face 'emash-divider-face))
    (condition-case err
        (let* ((parsed (json-parse-string (string-trim json-str)
                                          :object-type 'hash-table))
               (cmd (emash-hash-get parsed "command"))
               (data (emash-hash-get cmd "data"))
               (groups (emash-hash-get data "groups"))
               (fallback (emash-hash-get parsed "response")))
          (if (and (sequencep groups) (> (length groups) 0))
              (seq-doseq (grp groups)
                (let ((gname (or (emash-hash-get grp "name") "Group"))
                      (gdesc (emash-hash-get grp "description"))
                      (buckets (emash-hash-get grp "buckets")))
                  (insert (propertize (concat gname "\n")
                                      'face 'emash-prompt-face
                                      'font-lock-face 'emash-prompt-face))
                  (when (and (stringp gdesc) (not (string-empty-p gdesc)))
                    (insert (propertize (concat "  " gdesc "\n")
                                        'face 'emash-meta-face
                                        'font-lock-face 'emash-meta-face)))
                  (when (sequencep buckets)
                    (seq-doseq (b buckets)
                      (let* ((bname (or (emash-hash-get b "name")
                                        (emash-hash-get b "window")
                                        "Quota"))
                             (frac (emash-hash-get b "remaining_fraction"))
                             (bdesc (emash-hash-get b "description"))
                             (rtime (emash-hash-get b "reset_time")))
                        (insert (format "  %-26s %s\n"
                                        bname
                                        (agy-emash--usage-bar frac)))
                        (cond
                         ((and (stringp bdesc) (not (string-empty-p bdesc)))
                          (insert (propertize (concat "    " bdesc "\n")
                                              'face 'emash-meta-face
                                              'font-lock-face 'emash-meta-face)))
                         ((and (stringp rtime)
                               (not (string-prefix-p "1970-01-01" rtime)))
                          (insert (propertize (format "    Resets: %s\n" rtime)
                                              'face 'emash-meta-face
                                              'font-lock-face 'emash-meta-face)))))))
                  (insert "\n")))
            (insert (or fallback "No quota data returned.\n"))))
      (error
       (insert (propertize (format "Failed to parse `agy usage --json': %s\n\n"
                                   (error-message-string err))
                           'face 'emash-tool-error-face)
               json-str)))
    (goto-char (point-min))))

;;;###autoload
(defun agy-emash ()
  "Open the agy-emash session list."
  (interactive)
  (let ((cwd (emash-chat-default-cwd)))
    (with-current-buffer (get-buffer-create agy-emash-session-buffer-name)
      (setq-local emash-session--cwd cwd))
    (agy-emash-session-refresh)))

;;;###autoload
(defun agy-emash-new-session (&optional cwd)
  "Start a new Antigravity ACP session in CWD (defaults to project root)."
  (interactive)
  (let ((dir (expand-file-name (or cwd (emash-chat-default-cwd)))))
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
              (let* ((sid (emash-hash-get res "sessionId"))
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
      (let* ((dir (expand-file-name (or cwd (emash-chat-default-cwd))))
             (buf (agy-emash--prepare-chat-buffer session-id dir title)))
        (pop-to-buffer buf)
        (agy-emash-acp-ensure
         (lambda (ok conn-or-err)
           (if (not ok)
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (emash-transcript-error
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
                      (emash-transcript-error
                       (agy-emash-acp-error-message res)))))))))
         #'agy-emash-input-handle-permission)))))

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
                            'face 'emash-meta-face))))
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
                            'face 'emash-tool-error-face))))))))))))

;;;###autoload
(defun agy-emash-disconnect ()
  "Stop the shared background `agy acp' process."
  (interactive)
  (if (agy-emash-acp-live-p agy-emash-acp--default-conn)
      (progn
        (agy-emash-acp-stop agy-emash-acp--default-conn)
        (message "agy-emash disconnected"))
    (message "agy-emash is not connected")))

;;;###autoload
(defun agy-emash-reload ()
  "Reload `emash-core' and `agy-emash' modules."
  (interactive)
  (emash-core-reload)
  (let* ((dir (file-name-directory (or (locate-library "agy-emash.el")
                                       (locate-library "agy-emash")
                                       (user-error "Cannot locate agy-emash source")))))
    (dolist (f '("agy-emash-acp.el" "agy-emash.el"))
      (load (expand-file-name f dir) nil t))
    (when (and (derived-mode-p 'agy-emash-mode)
               agy-emash--session-id
               (agy-emash-acp-live-p agy-emash--conn))
      (agy-emash-reload-session))
    (message "Reloaded agy-emash from %s" dir)))

;;; `emash-ibuffer' backend registration

(defun agy-emash--ibuffer-list (cwd callback)
  "Fetch normalized ACP sessions around CWD and pass to CALLBACK."
  (agy-emash-acp-ensure
   (lambda (ok conn-or-err)
     (if (not ok)
         (funcall callback nil (agy-emash-acp-error-message conn-or-err))
       (agy-emash-acp-session-list
        conn-or-err cwd
        (lambda (list-ok res)
          (if list-ok
              (funcall callback t
                       (agy-emash--normalize-sessions
                        (emash-hash-get res "sessions")))
            (funcall callback nil (agy-emash-acp-error-message res)))))))
   #'agy-emash-input-handle-permission))

(emash-ibuffer-register-backend
 "agy"
 :label "agy"
 :mode 'agy-emash-mode
 :list-fn #'agy-emash--ibuffer-list
 :open-fn #'agy-emash-open-session
 :new-fn #'agy-emash-new-session
 :model-fn (lambda (buf)
             (with-current-buffer buf
               (or (agy-emash--config-current "model" t)
                   agy-emash--model-fallback))))

(provide 'agy-emash)
;;; agy-emash.el ends here
