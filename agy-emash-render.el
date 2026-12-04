;;; agy-emash-render.el --- ACP event renderer and mode-line status -*- lexical-binding: t; -*-

;; Author: agy-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Renders ACP `session/update' notifications (both live streaming and
;; `session/load' history replay) into the chat buffer using `agy-emash-ui'
;; and `agy-emash-markdown'.  Coalesces assistant text chunks on a 50ms timer
;; to keep terminal Emacs smooth.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'agy-emash-acp)
(require 'agy-emash-ui)
(require 'agy-emash-markdown)

(declare-function agy-emash-input-pending-count "agy-emash-input" (&optional buffer))
(defvar agy-emash-auto-approve-policy)

;;; Customization

(defcustom agy-emash-max-tool-output-chars 16000
  "Maximum characters kept in a single tool/thinking card body (nil disables).
When exceeded, head and tail are preserved with a truncation marker."
  :type '(choice (integer :tag "Max characters")
                 (const :tag "Unlimited" nil))
  :group 'agy-emash)

(defcustom agy-emash-max-replay-turns 20
  "Maximum recent user turns rendered when loading a session (nil loads all).
Press `C-u C-c C-r' in a chat buffer to temporarily load the full history."
  :type '(choice (integer :tag "Recent turns")
                 (const :tag "Load all turns" nil))
  :group 'agy-emash)

;;; Buffer-local render & session projection state

(defvar-local agy-emash-render--busy nil
  "Non-nil while a prompt turn is in flight.")

(defvar-local agy-emash-render--replaying nil
  "Non-nil while `session/load' is buffering historical updates.")

(defvar-local agy-emash-render--replay-events nil
  "Reversed list of buffered transcript updates collected during `session/load'.")

(defvar-local agy-emash-render--replay-limit nil
  "Effective turn limit for the current `session/load' replay (nil = all).")

(defvar-local agy-emash-render--stream-start nil
  "Marker at the beginning of the current streaming assistant reply.")

(defvar-local agy-emash-render--stream-raw ""
  "Raw Markdown accumulated for the current assistant reply (used for Copy).")

(defvar-local agy-emash-render--stream-pending ""
  "Unflushed assistant text chunks waiting for the 50ms coalesce timer.")

(defvar-local agy-emash-render--stream-timer nil
  "Active coalesce timer for assistant text chunks.")

(defvar-local agy-emash-render--thought-id nil
  "Block ID of the active thinking fragment in the current turn.")

(defvar-local agy-emash-render--thought-text ""
  "Accumulated reasoning text for the active thinking fragment.")

(defvar-local agy-emash-render--thought-counter 0
  "Monotonic counter for thinking block IDs in this buffer.")

(defvar-local agy-emash-render--tools nil
  "Hash-table mapping toolCallId to latest tool snapshot hash-table.")

(defvar-local agy-emash-render--ctx-used nil
  "Latest reported context tokens used.")

(defvar-local agy-emash-render--ctx-size nil
  "Latest reported context window size.")

(defvar-local agy-emash-render--config-options nil
  "Vector/list of latest ACP `configOptions' hash-tables.")

(defvar-local agy-emash-render--model-fallback nil
  "Fallback model label from `models.currentModelId'.")

(defvar-local agy-emash-render--available-commands nil
  "Vector/list of latest ACP `availableCommands' hash-tables.")

(defvar-local agy-emash-render--title nil
  "Current session title.")

(defvar agy-emash-render-title-fn nil
  "Optional callback (TITLE) invoked in a chat buffer when its title updates.")

(defvar-local agy-emash-render--last-user-text nil
  "Last optimistically rendered user message text (for dedup if echoed).")

(defvar-local agy-emash-render--last-block-kind nil
  "Kind of the last rendered transcript block: `user', `process', or `assistant'.")

(defun agy-emash-render--ensure-blank-line ()
  "Ensure a single blank line separates the previous block from the next one."
  (agy-emash-ui-with-transcript-write
    (save-excursion
      (goto-char (agy-emash-ui-insert-point))
      (unless (bobp)
        (cond
         ((not (eq (char-before) ?\n))
          (insert (propertize "\n\n" 'read-only t 'rear-nonsticky '(read-only))))
         ((not (and (> (point) (1+ (point-min)))
                    (eq (char-before (1- (point))) ?\n)))
          (insert (propertize "\n" 'read-only t 'rear-nonsticky '(read-only)))))))))

(defun agy-emash-render-reset-state ()
  "Reset all buffer-local render state for a fresh or reloaded transcript."
  (when (timerp agy-emash-render--stream-timer)
    (cancel-timer agy-emash-render--stream-timer))
  (agy-emash-ui-reset-index)
  (setq agy-emash-render--busy nil
        agy-emash-render--replaying nil
        agy-emash-render--replay-events nil
        agy-emash-render--replay-limit nil
        agy-emash-render--stream-start nil
        agy-emash-render--stream-raw ""
        agy-emash-render--stream-pending ""
        agy-emash-render--stream-timer nil
        agy-emash-render--thought-id nil
        agy-emash-render--thought-text ""
        agy-emash-render--thought-counter 0
        agy-emash-render--tools (make-hash-table :test 'equal)
        agy-emash-render--last-user-text nil
        agy-emash-render--last-block-kind nil))

(defun agy-emash-render--truncate-output (text)
  "Truncate TEXT to `agy-emash-max-tool-output-chars' keeping head and tail."
  (if (and (stringp text)
           (integerp agy-emash-max-tool-output-chars)
           (> agy-emash-max-tool-output-chars 200)
           (> (length text) agy-emash-max-tool-output-chars))
      (let* ((limit agy-emash-max-tool-output-chars)
             (head-len (floor (* limit 0.6)))
             (tail-len (- limit head-len))
             (omitted (- (length text) head-len tail-len)))
        (concat (substring text 0 head-len)
                (format "\n… [truncated %d chars; customize `agy-emash-max-tool-output-chars'] …\n"
                        omitted)
                (substring text (- (length text) tail-len))))
    text))

;;; Mode-line projection (pure text, TUI-friendly)

(defun agy-emash-render--config-current (config-id &optional prefer-name)
  "Return the current value string for CONFIG-ID from `configOptions'.
When PREFER-NAME is non-nil, resolve the human-readable option `name' when
available."
  (let ((found nil))
    (when agy-emash-render--config-options
      (seq-doseq (opt agy-emash-render--config-options)
        (when (equal (agy-emash-acp--hash-get opt "id") config-id)
          (let ((cur (agy-emash-acp--hash-get opt "currentValue"))
                (options (agy-emash-acp--hash-get opt "options")))
            (setq found cur)
            (when (and prefer-name cur (sequencep options))
              (seq-doseq (item options)
                (when (equal (agy-emash-acp--hash-get item "value") cur)
                  (when-let* ((name (agy-emash-acp--hash-get item "name")))
                    (setq found name)))))))))
    found))

(defun agy-emash-render-mode-line ()
  "Return a compact, terminal-safe mode-line segment for the chat buffer."
  (let* ((model-raw (or (agy-emash-render--config-current "model" t)
                        agy-emash-render--model-fallback
                        "agy"))
         (model (propertize model-raw 'face 'agy-emash-prompt-face))
         (effort (agy-emash-render--config-current "thought_level"))
         (mode (agy-emash-render--config-current "mode"))
         (auto-badge (pcase (and (boundp 'agy-emash-auto-approve-policy)
                                 agy-emash-auto-approve-policy)
                       ('rules (propertize "AUTO:rules" 'face 'agy-emash-tool-pending-face))
                       ('all-safe (propertize "AUTO:safe" 'face 'agy-emash-tool-pending-face))
                       ('all (propertize "AUTO:ALL!" 'face 'agy-emash-tool-error-face))
                       (_ nil)))
         (pending-n (if (fboundp 'agy-emash-input-pending-count)
                        (agy-emash-input-pending-count (current-buffer))
                      0))
         (pending-badge (when (> pending-n 0)
                          (propertize (format "APPROVAL(%d) C-c C-a" pending-n)
                                      'face 'agy-emash-tool-pending-face)))
         (ctx (when (and (numberp agy-emash-render--ctx-used)
                         (numberp agy-emash-render--ctx-size)
                         (> agy-emash-render--ctx-size 0))
                ;; Escape `%' as `%%' for Emacs `mode-line-format' parsing.
                (format "%d%%%%"
                        (round (* 100.0 (/ (float agy-emash-render--ctx-used)
                                           agy-emash-render--ctx-size))))))
         (parts (delq nil (list (if agy-emash-render--busy
                                    (propertize "●" 'face 'agy-emash-tool-pending-face)
                                  nil)
                                pending-badge
                                auto-badge
                                model effort mode ctx))))
    (concat "<" (string-join parts " · ") ">")))

;;; User messages (left rail via `line-prefix', never copied with text)

(defun agy-emash-render-user-message (text)
  "Insert user-authored TEXT with a terminal-safe `│ ' left rail."
  (agy-emash-render-flush-stream t)
  (setq agy-emash-render--thought-id nil
        agy-emash-render--thought-text "")
  (let* ((trimmed (string-trim text))
         (rail (propertize "┃ "
                           'face 'agy-emash-user-rail-face
                           'font-lock-face 'agy-emash-user-rail-face))
         (body (propertize (concat trimmed "\n")
                           'face 'agy-emash-user-body-face
                           'font-lock-face 'agy-emash-user-body-face
                           'line-prefix rail
                           'wrap-prefix rail
                           'read-only t
                           'front-sticky '(read-only)
                           'rear-nonsticky '(read-only face font-lock-face
                                             line-prefix wrap-prefix))))
    (agy-emash-ui-with-transcript-write
      (save-excursion
        (goto-char (agy-emash-ui-insert-point))
        (unless (or (bobp) (eq (char-before) ?\n))
          (insert (propertize "\n" 'read-only t 'rear-nonsticky '(read-only))))
        (unless (bobp)
          (insert (propertize "\n" 'read-only t 'rear-nonsticky '(read-only))))
        (insert body)
        (insert (propertize "\n" 'read-only t 'rear-nonsticky '(read-only)))))
    (setq agy-emash-render--last-block-kind 'user)))

;;; Thinking blocks

(defun agy-emash-render--thought-preview (text)
  "Return a single-line truncated preview of thinking TEXT."
  (let* ((flat (replace-regexp-in-string "[ \t\n\r]+" " " (string-trim text)))
         (max-len 64))
    (if (> (length flat) max-len)
        (concat (substring flat 0 (- max-len 1)) "…")
      flat)))

(defun agy-emash-render-thought-chunk (text)
  "Append thinking delta TEXT to the active thinking fragment."
  (when (and (stringp text) (not (string-empty-p text)))
    (when (eq agy-emash-render--last-block-kind 'assistant)
      (agy-emash-render-flush-stream t)
      (agy-emash-render--ensure-blank-line))
    (unless agy-emash-render--thought-id
      (setq agy-emash-render--thought-counter
            (1+ agy-emash-render--thought-counter)
            agy-emash-render--thought-id
            (format "thought-%d" agy-emash-render--thought-counter)
            agy-emash-render--thought-text ""))
    (setq agy-emash-render--thought-text
          (concat agy-emash-render--thought-text text))
    (let* ((preview (agy-emash-render--thought-preview
                     agy-emash-render--thought-text))
           (header (concat (propertize "✶" 'face 'agy-emash-thinking-face)
                           " "
                           (propertize "Think" 'face 'agy-emash-tool-title-face)
                           (unless (string-empty-p preview)
                             (propertize (concat "  " preview)
                                         'face 'agy-emash-meta-face))))
           (body (propertize (concat "  "
                                     (replace-regexp-in-string
                                      "\n" "\n  "
                                      (agy-emash-render--truncate-output
                                       (string-trim agy-emash-render--thought-text))))
                             'face 'agy-emash-meta-face)))
      (agy-emash-ui-upsert-fragment
       agy-emash-render--thought-id
       :header header :body body :folded t)
      (setq agy-emash-render--last-block-kind 'process))))

;;; Tool call cards

(defun agy-emash-render--tool-dot (status)
  "Return a status-colored leading dot for tool STATUS."
  (pcase status
    ("completed" (propertize "●" 'face 'agy-emash-tool-success-face))
    ("pending"   (propertize "●" 'face 'agy-emash-tool-pending-face))
    ((or "failed" "error" "cancelled")
     (propertize "●" 'face 'agy-emash-tool-error-face))
    (_ (propertize "●" 'face 'agy-emash-tool-running-face))))

(defun agy-emash-render--tool-output-text (upd)
  "Extract human-readable output text from tool update hash-table UPD."
  (let ((content (agy-emash-acp--hash-get upd "content"))
        (raw-out (agy-emash-acp--hash-get upd "rawOutput"))
        (chunks nil))
    (when (sequencep content)
      (seq-doseq (item content)
        (let* ((inner (agy-emash-acp--hash-get item "content"))
               (txt (or (agy-emash-acp--hash-get inner "text")
                        (agy-emash-acp--hash-get item "text"))))
          (when (stringp txt)
            (push txt chunks)))))
    (agy-emash-render--truncate-output
     (cond
      (chunks (string-join (nreverse chunks) "\n"))
      ((stringp raw-out) raw-out)
      ((hash-table-p raw-out)
       (or (agy-emash-acp--hash-get raw-out "output")
           (json-serialize raw-out)))
      (t nil)))))

(defun agy-emash-render--tool-location (upd)
  "Return the first file path from UPD's `locations', or nil."
  (let ((locs (agy-emash-acp--hash-get upd "locations")))
    (when (and (sequencep locs) (> (length locs) 0))
      (agy-emash-acp--hash-get (elt locs 0) "path"))))

(defun agy-emash-render--format-tool-body (upd)
  "Build indented card body for tool update UPD."
  (let* ((kind (agy-emash-acp--hash-get upd "kind"))
         (status (agy-emash-acp--hash-get upd "status"))
         (raw-in (or (agy-emash-acp--hash-get upd "rawInput")
                     (agy-emash-acp--hash-get upd "args")))
         (raw-out (agy-emash-acp--hash-get upd "rawOutput"))
         (out-text (agy-emash-render--tool-output-text upd))
         (lines nil))
    (cond
     ;; Execute / shell card: `$ cmd` + divider + output + exit code
     ((equal kind "execute")
      (let ((cmd (and (hash-table-p raw-in)
                      (or (agy-emash-acp--hash-get raw-in "CommandLine")
                          (agy-emash-acp--hash-get raw-in "command")))))
        (when cmd
          (push (concat "  "
                        (propertize "$ " 'face 'agy-emash-tool-prompt-face)
                        cmd)
                lines))
        (when (and out-text (not (string-empty-p (string-trim out-text))))
          (push (propertize "  ────────────────────────────"
                            'face 'agy-emash-divider-face)
                lines)
          (dolist (l (split-string (string-trim-right out-text) "\n"))
            (push (concat "  " (string-trim-right l "\r")) lines)))
        (when (hash-table-p raw-out)
          (let ((code (agy-emash-acp--hash-get raw-out "exit_code")))
            (when (and (integerp code) (/= code 0))
              (push (propertize (format "  ✗ exit %d" code)
                                'face 'agy-emash-tool-error-face)
                    lines))))))
     ;; Generic / read / edit card
     (t
      (when (and (hash-table-p raw-in) (> (hash-table-count raw-in) 0))
        (push (concat (propertize "  IN  " 'face 'agy-emash-meta-face)
                      (json-serialize raw-in))
              lines))
      (when (and out-text (not (string-empty-p (string-trim out-text))))
        (push (propertize "  OUT" 'face 'agy-emash-meta-face) lines)
        (dolist (l (split-string (string-trim-right out-text) "\n"))
          (push (concat "  " (string-trim-right l "\r")) lines)))))
    (when (equal status "pending")
      (push (propertize "  ⏸ waiting for approval…"
                        'face 'agy-emash-tool-pending-face)
            lines))
    (when lines
      (string-join (nreverse lines) "\n"))))

(defun agy-emash-render-tool-update (upd)
  "Render or update a tool card from ACP `tool_call' / `tool_call_update' UPD."
  (let ((was-assistant (eq agy-emash-render--last-block-kind 'assistant)))
    (agy-emash-render-flush-stream t)
    (when was-assistant
      (agy-emash-render--ensure-blank-line)))
  (setq agy-emash-render--thought-id nil
        agy-emash-render--thought-text "")
  (let* ((call-id (or (agy-emash-acp--hash-get upd "toolCallId") "tool"))
         (name (or (agy-emash-acp--hash-get upd "name") "tool"))
         (title (or (agy-emash-acp--hash-get upd "title") name))
         (status (or (agy-emash-acp--hash-get upd "status") "in_progress"))
         (loc (agy-emash-render--tool-location upd))
         (status-note (pcase status
                        ("pending" (propertize "  [awaiting approval]"
                                               'face 'agy-emash-tool-pending-face))
                        ("in_progress" (propertize "  …"
                                                   'face 'agy-emash-meta-face))
                        ((or "failed" "error")
                         (propertize "  [failed]"
                                     'face 'agy-emash-tool-error-face))
                        ("cancelled"
                         (propertize "  [cancelled]"
                                     'face 'agy-emash-meta-face))
                        (_ "")))
         (header (concat (agy-emash-render--tool-dot status)
                         " "
                         (propertize title 'face 'agy-emash-tool-title-face)
                         (unless (equal title name)
                           (propertize (format " (%s)" name)
                                       'face 'agy-emash-meta-face))
                         status-note))
         (body (agy-emash-render--format-tool-body upd)))
    (when (hash-table-p agy-emash-render--tools)
      (puthash call-id upd agy-emash-render--tools))
    (agy-emash-ui-upsert-fragment
     (format "tool-%s" call-id)
     :header header
     :body body
     :folded t
     :location loc)
    (setq agy-emash-render--last-block-kind 'process)))

;;; Assistant streaming text (50ms coalesced)

(defun agy-emash-render--flush-pending-buffer (buf)
  "Flush pending assistant chunks into live buffer BUF."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (setq agy-emash-render--stream-timer nil)
      (unless (string-empty-p agy-emash-render--stream-pending)
        (let ((chunk agy-emash-render--stream-pending))
          (setq agy-emash-render--stream-pending ""
                agy-emash-render--stream-raw
                (concat agy-emash-render--stream-raw chunk))
          (when (and (null agy-emash-render--stream-start)
                     (eq agy-emash-render--last-block-kind 'process))
            (agy-emash-render--ensure-blank-line))
          (agy-emash-ui-with-transcript-write
            (save-excursion
              (goto-char (agy-emash-ui-insert-point))
              (unless agy-emash-render--stream-start
                (unless (or (bobp) (eq (char-before) ?\n))
                  (insert (propertize "\n" 'read-only t
                                      'rear-nonsticky '(read-only))))
                (setq agy-emash-render--stream-start (copy-marker (point))))
              (insert (propertize chunk
                                  'read-only t
                                  'front-sticky '(read-only)
                                  'rear-nonsticky '(read-only)))))
          (setq agy-emash-render--last-block-kind 'assistant))))))

(defun agy-emash-render-assistant-chunk (text)
  "Queue assistant text delta TEXT for coalesced insertion."
  (when (and (stringp text) (not (string-empty-p text)))
    (setq agy-emash-render--thought-id nil
          agy-emash-render--thought-text "")
    (setq agy-emash-render--stream-pending
          (concat agy-emash-render--stream-pending text))
    (if (or agy-emash-render--replaying
            (null agy-emash-render--stream-start))
        ;; First chunk or history replay: paint immediately
        (agy-emash-render--flush-pending-buffer (current-buffer))
      (unless (timerp agy-emash-render--stream-timer)
        (setq agy-emash-render--stream-timer
              (run-at-time 0.05 nil
                           #'agy-emash-render--flush-pending-buffer
                           (current-buffer)))))))

(defun agy-emash-render-flush-stream (&optional format-markdown)
  "Flush pending assistant text; optionally render Markdown and close block."
  (when (timerp agy-emash-render--stream-timer)
    (cancel-timer agy-emash-render--stream-timer)
    (setq agy-emash-render--stream-timer nil))
  (agy-emash-render--flush-pending-buffer (current-buffer))
  (when (and format-markdown
             (markerp agy-emash-render--stream-start)
             (marker-buffer agy-emash-render--stream-start))
    (let ((start (marker-position agy-emash-render--stream-start))
          (end (agy-emash-ui-insert-point)))
      (agy-emash-ui-with-transcript-write
        (save-excursion
          (goto-char end)
          (unless (eq (char-before) ?\n)
            (insert (propertize "\n" 'read-only t 'rear-nonsticky '(read-only))))
          (agy-emash-markdown-render-region
           start (point) (get-buffer-window (current-buffer) t))))
      (set-marker agy-emash-render--stream-start nil)
      (setq agy-emash-render--stream-start nil))))

;;; Reply footer

(defun agy-emash-render-finish-turn (&optional usage stop-reason)
  "Finalize the active turn, render Markdown, and paint reply footer."
  (let ((raw-copy agy-emash-render--stream-raw))
    (agy-emash-render-flush-stream t)
    (setq agy-emash-render--busy nil
          agy-emash-render--stream-raw ""
          agy-emash-render--thought-id nil
          agy-emash-render--thought-text "")
    (let* ((items nil)
           (total (and (hash-table-p usage)
                       (agy-emash-acp--hash-get usage "totalTokens")))
           (out (and (hash-table-p usage)
                     (agy-emash-acp--hash-get usage "outputTokens"))))
      (when (and (stringp raw-copy) (not (string-empty-p (string-trim raw-copy))))
        (let ((map (make-sparse-keymap))
              (copy-fn (lambda ()
                         (interactive)
                         (kill-new raw-copy)
                         (message "Copied reply to kill ring"))))
          (define-key map (kbd "RET") copy-fn)
          (define-key map (kbd "<mouse-1>") copy-fn)
          (push (propertize "Copy"
                            'face 'agy-emash-button-face
                            'mouse-face 'highlight
                            'keymap map
                            'help-echo "Copy raw Markdown reply")
                items)))
      (when (and (integerp total) (> total 0))
        (push (propertize (if (integerp out)
                              (format "%d tok (%d out)" total out)
                            (format "%d tok" total))
                          'face 'agy-emash-meta-face)
              items))
      (when (and (stringp stop-reason)
                 (not (equal stop-reason "end_turn")))
        (push (propertize (format "[%s]" stop-reason)
                          'face 'agy-emash-meta-face)
              items))
      (when items
        (agy-emash-ui-with-transcript-write
          (save-excursion
            (goto-char (agy-emash-ui-insert-point))
            (insert (propertize
                     (concat (string-join (nreverse items)
                                          (propertize " · " 'face 'agy-emash-meta-face))
                             "\n\n")
                     'read-only t
                     'front-sticky '(read-only)
                     'rear-nonsticky '(read-only keymap mouse-face)))))))
    (force-mode-line-update)))

(defun agy-emash-render-error (text)
  "Render a standalone error notice TEXT in the transcript."
  (agy-emash-render-flush-stream t)
  (setq agy-emash-render--busy nil)
  (agy-emash-ui-with-transcript-write
    (save-excursion
      (goto-char (agy-emash-ui-insert-point))
      (insert (propertize (format "● Error: %s\n\n" text)
                          'face 'agy-emash-tool-error-face
                          'read-only t
                          'front-sticky '(read-only)
                          'rear-nonsticky '(read-only)))))
  (force-mode-line-update))

;;; Replay batching & recent-turn trimming (`session/load')

(defun agy-emash-render-begin-replay (&optional load-all)
  "Enter buffered replay mode for `session/load'.
When LOAD-ALL is non-nil, render every replayed turn regardless of
`agy-emash-max-replay-turns'."
  (setq agy-emash-render--replaying t
        agy-emash-render--replay-events nil
        agy-emash-render--replay-limit
        (if load-all nil agy-emash-max-replay-turns)))

(defun agy-emash-render--slice-recent-turns (events max-turns)
  "Keep only updates belonging to the latest MAX-TURNS user turns in EVENTS.
Returns (HIDDEN-TURNS . KEPT-EVENTS)."
  (if (not (and (integerp max-turns) (> max-turns 0)))
      (cons 0 events)
    (let ((turn-starts nil)
          (idx 0))
      (dolist (ev events)
        (when (equal (agy-emash-acp--hash-get ev "sessionUpdate")
                     "user_message_chunk")
          (push idx turn-starts))
        (setq idx (1+ idx)))
      (setq turn-starts (nreverse turn-starts))
      (let ((total (length turn-starts)))
        (if (<= total max-turns)
            (cons 0 events)
          (let* ((hidden (- total max-turns))
                 (cut-idx (nth hidden turn-starts)))
            (cons hidden (nthcdr cut-idx events))))))))

(defun agy-emash-render-finish-replay ()
  "Render buffered `session/load' updates in one non-flickering pass."
  (let* ((events (nreverse agy-emash-render--replay-events))
         (limit agy-emash-render--replay-limit)
         (sliced (agy-emash-render--slice-recent-turns events limit))
         (hidden (car sliced))
         (kept (cdr sliced)))
    (setq agy-emash-render--replaying nil
          agy-emash-render--replay-events nil
          agy-emash-render--replay-limit nil)
    (let ((inhibit-redisplay t))
      (when (> hidden 0)
        (agy-emash-ui-with-transcript-write
          (save-excursion
            (goto-char (agy-emash-ui-insert-point))
            (insert (propertize
                     (format "… %d earlier turn%s hidden (showing latest %d; press C-u C-c C-r to load all) …\n\n"
                             hidden (if (= hidden 1) "" "s") limit)
                     'face 'agy-emash-meta-face
                     'font-lock-face 'agy-emash-meta-face
                     'read-only t
                     'front-sticky '(read-only)
                     'rear-nonsticky '(read-only))))))
      (let ((agy-emash-render--replaying t))
        (dolist (upd kept)
          (agy-emash-render--dispatch-update upd)))
      (agy-emash-render-flush-stream t))))

;;; Unified `session/update' dispatcher

(defun agy-emash-render--dispatch-update (upd)
  "Immediately render one ACP `session/update' hash-table UPD."
  (when (hash-table-p upd)
    (let ((kind (agy-emash-acp--hash-get upd "sessionUpdate")))
      (pcase kind
        ("user_message_chunk"
         (let* ((content (agy-emash-acp--hash-get upd "content"))
                (text (agy-emash-acp--hash-get content "text")))
           (when (and (stringp text) (not (string-empty-p text)))
             (if (and (not agy-emash-render--replaying)
                      (equal (string-trim text) agy-emash-render--last-user-text))
                 (setq agy-emash-render--last-user-text nil)
               (agy-emash-render-user-message text)))))
        ("agent_thought_chunk"
         (let* ((content (agy-emash-acp--hash-get upd "content"))
                (text (agy-emash-acp--hash-get content "text")))
           (agy-emash-render-thought-chunk text)))
        ("agent_message_chunk"
         (let* ((content (agy-emash-acp--hash-get upd "content"))
                (text (agy-emash-acp--hash-get content "text")))
           (agy-emash-render-assistant-chunk text)))
        ((or "tool_call" "tool_call_update")
         (agy-emash-render-tool-update upd))
        ("usage_update"
         (setq agy-emash-render--ctx-used (agy-emash-acp--hash-get upd "used")
               agy-emash-render--ctx-size (agy-emash-acp--hash-get upd "size"))
         (force-mode-line-update))
        ("config_option_update"
         (setq agy-emash-render--config-options
               (agy-emash-acp--hash-get upd "configOptions"))
         (force-mode-line-update))
        ("available_commands_update"
         (setq agy-emash-render--available-commands
               (agy-emash-acp--hash-get upd "availableCommands")))
        ("session_info_update"
         (when-let* ((title (agy-emash-acp--hash-get upd "title")))
           (setq agy-emash-render--title title)
           (when (functionp agy-emash-render-title-fn)
             (funcall agy-emash-render-title-fn title))
           (force-mode-line-update)))))))

(defun agy-emash-render-handle-update (upd)
  "Handle one ACP `session/update' hash-table UPD in the current chat buffer.
Buffers transcript events during `session/load' replay while applying session
metadata immediately."
  (when (hash-table-p upd)
    (let ((kind (agy-emash-acp--hash-get upd "sessionUpdate")))
      (if (and agy-emash-render--replaying
               (member kind '("user_message_chunk"
                              "agent_thought_chunk"
                              "agent_message_chunk"
                              "tool_call"
                              "tool_call_update")))
          (push upd agy-emash-render--replay-events)
        (agy-emash-render--dispatch-update upd)))))

(provide 'agy-emash-render)
;;; agy-emash-render.el ends here
