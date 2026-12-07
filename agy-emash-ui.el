;;; agy-emash-ui.el --- TUI-first faces, fragments, folding, and navigation -*- lexical-binding: t; -*-

;; Author: agy-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Pure-text, terminal-safe UI primitives inspired by dsh-emacs:
;; - Faces tuned for both graphical and `emacs -nw' frames without SVG/PUA icons
;; - Atomic fragment upsert preserving user fold state and window scroll anchor
;; - Collapsible headers (`RET' / `TAB') and `M-,' xref return navigation

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'subr-x)
(require 'xref)

;;; Faces (light/dark, terminal-safe)

(defface agy-emash-prompt-face
  '((((background light)) :foreground "#0f766e" :weight bold)
    (((background dark))  :foreground "#2dd4bf" :weight bold))
  "Face for the editable `❯ ' composer prompt."
  :group 'agy-emash)

(defface agy-emash-user-rail-face
  '((((background light)) :foreground "#1967d2" :background "#e6eef2" :weight bold)
    (t                    :foreground "#669df6" :background "#3c3836" :weight bold))
  "Face for the user message heavy left rail (`┃ ')."
  :group 'agy-emash)

(defface agy-emash-user-body-face
  '((((background light)) :foreground "#1a73e8" :background "#e6eef2" :extend t)
    (t                    :foreground "#8ab4f8" :background "#3c3836" :extend t))
  "Face for user message blocks (Antigravity blue text, full-width background)."
  :group 'agy-emash)

(defface agy-emash-meta-face
  '((t :inherit shadow))
  "Face for timestamps, footers, and muted metadata."
  :group 'agy-emash)

(defface agy-emash-thinking-face
  '((((background light)) :foreground "#b45309")
    (((background dark))  :foreground "#f59e0b"))
  "Face for thinking disclosure indicator."
  :group 'agy-emash)

(defface agy-emash-tool-running-face
  '((((background light)) :foreground "#7c3aed" :weight bold)
    (((background dark))  :foreground "#a78bfa" :weight bold))
  "Face for running tool indicator."
  :group 'agy-emash)

(defface agy-emash-tool-pending-face
  '((((background light)) :foreground "#b45309" :weight bold)
    (((background dark))  :foreground "#fbbf24" :weight bold))
  "Face for permission-pending tool indicator."
  :group 'agy-emash)

(defface agy-emash-tool-success-face
  '((((background light)) :foreground "#15803d")
    (((background dark))  :foreground "#4ade80"))
  "Face for completed tool indicator."
  :group 'agy-emash)

(defface agy-emash-tool-error-face
  '((((background light)) :foreground "#b91c1c" :weight bold)
    (((background dark))  :foreground "#f87171" :weight bold))
  "Face for failed/cancelled tool indicator."
  :group 'agy-emash)

(defface agy-emash-tool-title-face
  '((((background light)) :foreground "#57534e")
    (t                    :foreground "#a89984"))
  "Muted face for tool and thinking headers so process rows recede behind prose."
  :group 'agy-emash)

(defface agy-emash-process-rail-face
  '((t :inherit shadow))
  "Face for the faint left rail (`┆ ') marking thinking and tool process rows."
  :group 'agy-emash)

(defface agy-emash-tool-prompt-face
  '((((background light)) :foreground "#7c3aed")
    (((background dark))  :foreground "#a78bfa"))
  "Face for the `$ ' command prompt inside execute tool cards."
  :group 'agy-emash)

(defface agy-emash-divider-face
  '((t :inherit shadow))
  "Face for subtle horizontal dividers."
  :group 'agy-emash)

(defface agy-emash-link-face
  '((t :inherit link))
  "Face for clickable file and web links."
  :group 'agy-emash)

(defface agy-emash-button-face
  '((t :inherit shadow :underline t))
  "Face for subtle text buttons (e.g. Copy)."
  :group 'agy-emash)

(defface agy-emash-diff-path-face
  '((t :weight bold))
  "Face for file path headers inside diff tool cards."
  :group 'agy-emash)

(defface agy-emash-diff-add-face
  '((((background light)) :foreground "#15803d")
    (t                    :foreground "#b8bb26"))
  "Face for added (`+ ') lines inside diff tool cards."
  :group 'agy-emash)

(defface agy-emash-diff-del-face
  '((((background light)) :foreground "#b91c1c")
    (t                    :foreground "#fb4934"))
  "Face for removed (`- ') lines inside diff tool cards."
  :group 'agy-emash)

(defface agy-emash-diff-context-face
  '((t :inherit shadow))
  "Face for unchanged context lines inside diff tool cards."
  :group 'agy-emash)

;;; Buffer-local transcript boundary

(defvar-local agy-emash-ui--composer-start nil
  "Marker (insertion-type t) at the boundary between transcript and composer.
Transcript writes insert at this marker so new output always lands above
the editable input area.")

(defvar-local agy-emash-ui--fragment-index nil
  "Hash-table mapping fragment block-id to its start marker for O(1) lookup.")

(defun agy-emash-ui-reset-index ()
  "Clear and release all cached fragment start markers in this buffer."
  (when (hash-table-p agy-emash-ui--fragment-index)
    (maphash (lambda (_k m)
               (when (markerp m) (set-marker m nil)))
             agy-emash-ui--fragment-index)
    (clrhash agy-emash-ui--fragment-index))
  (setq agy-emash-ui--fragment-index (make-hash-table :test 'equal)))

(defun agy-emash-ui--index-put (block-id pos)
  "Record POS as the start position of BLOCK-ID in the fragment index."
  (unless (hash-table-p agy-emash-ui--fragment-index)
    (setq agy-emash-ui--fragment-index (make-hash-table :test 'equal)))
  (let ((m (gethash block-id agy-emash-ui--fragment-index)))
    (if (markerp m)
        (set-marker m pos (current-buffer))
      (puthash block-id (copy-marker pos nil) agy-emash-ui--fragment-index))))

(defun agy-emash-ui-insert-point ()
  "Return the buffer position where new transcript content should be inserted."
  (if (and (markerp agy-emash-ui--composer-start)
           (marker-buffer agy-emash-ui--composer-start))
      (marker-position agy-emash-ui--composer-start)
    (point-max)))

;;; Viewport following (never yank a user reading older history)

(defun agy-emash-ui--following-windows ()
  "Return live windows showing the current buffer that are following bottom."
  (let ((wins nil)
        (limit (agy-emash-ui-insert-point)))
    (dolist (win (get-buffer-window-list (current-buffer) nil t))
      (when (or (>= (window-point win) limit)
                (>= (window-end win t) (point-max)))
        (push win wins)))
    wins))

(defun agy-emash-ui--recenter-following (windows)
  "Keep each window in WINDOWS scrolled so the bottom stays visible."
  (dolist (win windows)
    (when (window-live-p win)
      (with-selected-window win
        (when (not (pos-visible-in-window-p (point-max) win))
          (save-excursion
            (goto-char (point-max))
            (recenter -1)))))))

(defmacro agy-emash-ui-with-transcript-write (&rest body)
  "Execute BODY writing to the read-only transcript without polluting undo.
Preserves viewport position for windows scrolled up reading history and keeps
the chat buffer unmodified."
  (declare (indent 0) (debug t))
  `(let ((inhibit-read-only t)
         (buffer-undo-list t)
         (agy-emash-ui--follow (agy-emash-ui--following-windows)))
     (prog1 (progn ,@body)
       (set-buffer-modified-p nil)
       (agy-emash-ui--recenter-following agy-emash-ui--follow))))

;;; Xref navigation (`M-,' returns to transcript)

(defun agy-emash-ui-open-file (path &optional line other-window)
  "Open PATH (optionally jumping to LINE) and push return marker for `M-,'.
When OTHER-WINDOW is non-nil, open in another window."
  (when (and (stringp path) (not (string-empty-p path)))
    (let ((expanded (expand-file-name path)))
      (if (not (file-exists-p expanded))
          (message "File not found: %s" expanded)
        (xref-push-marker-stack (point-marker))
        (if other-window
            (find-file-other-window expanded)
          (find-file expanded))
        (when (and (integerp line) (> line 0))
          (goto-char (point-min))
          (forward-line (1- line)))))))

(defun agy-emash-ui-open-link (url &optional other-window)
  "Open URL: `file://' opens in Emacs with `M-,' return; others browse."
  (cond
   ((string-prefix-p "file://" url)
    (let* ((raw (substring url (length "file://")))
           (parts (split-string raw "#L"))
           (path (url-unhex-string (car parts)))
           (line (and (cadr parts) (string-to-number (cadr parts)))))
      (agy-emash-ui-open-file path (and line (> line 0) line) other-window)))
   (t
    (browse-url url))))

;;; Optional Hyperbole integration (zero hard dependency)

(defun agy-emash-ui--resolve-existing-file (raw)
  "Resolve RAW path string to an existing file or directory, or nil."
  (when (and (stringp raw) (not (string-empty-p raw)))
    (let ((direct (expand-file-name raw default-directory)))
      (cond
       ((file-exists-p direct) direct)
       ;; Bare or sub-path filename: look up in current project files
       ((and (not (file-name-absolute-p raw))
             (string-match-p "\\.[[:alnum:]]+\\'" raw))
        (when-let* ((proj (ignore-errors (project-current nil default-directory)))
                    (files (ignore-errors (project-files proj)))
                    (suffix (concat "/" raw)))
          (cl-find-if (lambda (f)
                        (or (equal (file-name-nondirectory f) raw)
                            (string-suffix-p suffix f)))
                      files)))
       (t nil)))))

(defun agy-emash-ui--file-token-at-point ()
  "Extract an existing file path and optional line near point, or nil.
Handles CJK text adjacency, surrounding punctuation, `:LINE', `:LINE:COL',
and `#L<line>' suffixes."
  (save-excursion
    (let* ((bol (line-beginning-position))
           (eol (line-end-position))
           ;; Restrict to ASCII path characters so adjacent CJK text splits cleanly.
           (path-chars "a-zA-Z0-9_./:~#+@%=-")
           (beg (progn (skip-chars-backward path-chars bol) (point)))
           (end (progn (skip-chars-forward path-chars eol) (point)))
           (raw (buffer-substring-no-properties beg end)))
      ;; Trim trailing sentence punctuation (`.' or `:' left at end)
      (setq raw (replace-regexp-in-string "[.:]+\\'" "" raw))
      (when (and (not (string-empty-p raw))
                 ;; Ignore pure numbers/words without path or extension cues
                 (or (string-match-p "[/.~]" raw)
                     (string-match-p ":\\(?:[0-9]+\\)" raw)))
        (let ((path raw)
              (line nil))
          (cond
           ((string-match "\\`\\(.+?\\)#L\\([0-9]+\\)\\(?:-[0-9L]+\\)?\\'" raw)
            (setq path (match-string 1 raw)
                  line (string-to-number (match-string 2 raw))))
           ((string-match "\\`\\(.+?\\):\\([0-9]+\\)\\(?::[0-9]+\\)?\\'" raw)
            (setq path (match-string 1 raw)
                  line (string-to-number (match-string 2 raw)))))
          (when-let* ((resolved (agy-emash-ui--resolve-existing-file path)))
            (list :kind 'file :path resolved :line line)))))))

(defun agy-emash-ui--hyperbole-at-point ()
  "Return Hyperbole action target at point in `agy-emash-mode', or nil."
  (or
   ;; 1. Rendered Markdown link (`[label](file://...)')
   (when-let* ((url (get-text-property (point) 'agy-emash-link-url)))
     (list :kind 'link :url url))
   ;; 2. File path token in thinking block, tool body, prose, or header
   (agy-emash-ui--file-token-at-point)
   ;; 3. Tool card header carrying `:location'
   (when (get-text-property (point) 'agy-emash-fragment-header)
     (when-let* ((state (get-text-property (point) 'agy-emash-fragment-state))
                 (loc (plist-get state :location))
                 (resolved (or (agy-emash-ui--resolve-existing-file loc) loc)))
       (list :kind 'file :path resolved :line nil)))))

(defun agy-emash-ui--hyperbole-act (target &optional other-window)
  "Open Hyperbole TARGET (file or link) resolved in `agy-emash-mode'."
  (pcase (plist-get target :kind)
    ('link (agy-emash-ui-open-link (plist-get target :url) other-window))
    ('file (agy-emash-ui-open-file
            (plist-get target :path) (plist-get target :line) other-window))))

(defun agy-emash-ui--hyperbole-assist (target)
  "Open Hyperbole TARGET in another window (Assist Key)."
  (agy-emash-ui--hyperbole-act target t))

(with-eval-after-load 'hyperbole
  (let ((entry '((and (derived-mode-p 'agy-emash-mode)
                      (setq hkey-value (agy-emash-ui--hyperbole-at-point)))
                 . ((agy-emash-ui--hyperbole-act hkey-value)
                    . (agy-emash-ui--hyperbole-assist hkey-value)))))
    (when (boundp 'hkey-alist)
      (unless (member entry hkey-alist)
        (push entry hkey-alist)))
    (when (boundp 'hmouse-alist)
      (unless (member entry hmouse-alist)
        (push entry hmouse-alist)))))

;;; Collapsible fragments

(defvar agy-emash-ui-header-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'agy-emash-ui-toggle-fold-at-point)
    (define-key map (kbd "TAB") #'agy-emash-ui-toggle-fold-at-point)
    (define-key map (kbd "<mouse-1>") #'agy-emash-ui-toggle-fold-at-point)
    (define-key map (kbd "o") #'agy-emash-ui-open-location-at-point)
    map)
  "Keymap active on collapsible fragment header lines.")

(defun agy-emash-ui-find-fragment (block-id)
  "Return (START . END) of fragment BLOCK-ID in the current buffer, or nil.
Uses `agy-emash-ui--fragment-index' for O(1) lookup, falling back to scan."
  (let* ((cached (and (hash-table-p agy-emash-ui--fragment-index)
                      (gethash block-id agy-emash-ui--fragment-index)))
         (cpos (and (markerp cached)
                    (eq (marker-buffer cached) (current-buffer))
                    (marker-position cached))))
    (if (and cpos
             (< cpos (point-max))
             (equal (get-text-property cpos 'agy-emash-block-id) block-id))
        (cons cpos (or (next-single-property-change cpos 'agy-emash-block-id)
                       (point-max)))
      (let ((pos (point-min))
            (found nil))
        (while (and (< pos (point-max)) (null found))
          (let ((val (get-text-property pos 'agy-emash-block-id))
                (next (or (next-single-property-change pos 'agy-emash-block-id)
                          (point-max))))
            (if (equal val block-id)
                (setq found (cons pos next))
              (setq pos next))))
        (when found
          (agy-emash-ui--index-put block-id (car found)))
        found))))

(defun agy-emash-ui--mirror-font-lock-face (str)
  "Mirror `face' properties onto `font-lock-face' across STR."
  (let ((pos 0)
        (len (length str)))
    (while (< pos len)
      (let ((next (or (next-single-property-change pos 'face str) len))
            (val (get-text-property pos 'face str)))
        (when val
          (put-text-property pos next 'font-lock-face val str))
        (setq pos next))))
  str)

(defun agy-emash-ui--render-fragment-text (state)
  "Build propertized fragment string from snapshot plist STATE."
  (let* ((block-id (plist-get state :id))
         (header (or (plist-get state :header) ""))
         (body (plist-get state :body))
         (folded (plist-get state :folded))
         (location (plist-get state :location))
         (has-body (and (stringp body) (not (string-empty-p body))))
         (rail (propertize "┆ "
                           'face 'agy-emash-process-rail-face
                           'font-lock-face 'agy-emash-process-rail-face))
         (chevron (cond
                   ((not has-body) "  ")
                   (folded "▸ ")
                   (t "▾ ")))
         (header-line
          (concat
           (propertize (concat (propertize chevron 'face 'agy-emash-meta-face)
                               header)
                       'keymap agy-emash-ui-header-map
                       'mouse-face 'highlight
                       'help-echo (if location
                                      (format "RET/TAB: toggle | o: open %s" location)
                                    "RET/TAB: toggle details")
                       'agy-emash-fragment-header t)
           ;; Keep the trailing newline outside `mouse-face' so adjacent folded
           ;; headers do not merge into one contiguous hover-highlight block.
           (propertize "\n"
                       'keymap agy-emash-ui-header-map
                       'agy-emash-fragment-header t)))
         (body-text
          (if (and has-body (not folded))
              (concat body (if (string-suffix-p "\n" body) "" "\n"))
            ""))
         (full (agy-emash-ui--mirror-font-lock-face
                (concat header-line body-text))))
    (add-text-properties
     0 (length full)
     (list 'agy-emash-block-id block-id
           'agy-emash-fragment-state state
           'line-prefix rail
           'wrap-prefix rail
           'read-only t
           'front-sticky '(read-only)
           'rear-nonsticky '(read-only keymap mouse-face line-prefix wrap-prefix
                             font-lock-face agy-emash-fragment-header
                             agy-emash-block-id agy-emash-fragment-state))
     full)
    full))

(cl-defun agy-emash-ui-upsert-fragment (block-id &key header body (folded t) location)
  "Insert or atomically update collapsible fragment BLOCK-ID.
Preserves the user's manual fold toggle when updating an existing block."
  (let* ((bounds (agy-emash-ui-find-fragment block-id))
         (existing (and bounds
                        (get-text-property (car bounds)
                                           'agy-emash-fragment-state)))
         (effective-folded (if existing
                               (plist-get existing :folded)
                             folded))
         (state (list :id block-id
                      :header header
                      :body body
                      :folded effective-folded
                      :location location))
         (rendered (agy-emash-ui--render-fragment-text state)))
    (agy-emash-ui-with-transcript-write
      (save-excursion
        (atomic-change-group
          (if bounds
              (let ((start (car bounds)))
                (delete-region start (cdr bounds))
                (goto-char start)
                (insert rendered)
                (agy-emash-ui--index-put block-id start)
                (cons start (point)))
            (goto-char (agy-emash-ui-insert-point))
            (let ((start (point)))
              (insert rendered)
              (agy-emash-ui--index-put block-id start)
              (cons start (point)))))))))

(defun agy-emash-ui-toggle-fold-at-point (&optional event)
  "Toggle fold state of the fragment at point (or mouse EVENT)."
  (interactive (list last-input-event))
  (when (and event (listp event) (posnp (event-end event)))
    (goto-char (posn-point (event-end event))))
  (let* ((state (get-text-property (point) 'agy-emash-fragment-state))
         (block-id (and state (plist-get state :id))))
    (when block-id
      (let* ((bounds (agy-emash-ui-find-fragment block-id))
             (new-state (copy-sequence state))
             (pos-offset (- (point) (car bounds))))
        (plist-put new-state :folded (not (plist-get state :folded)))
        (agy-emash-ui-with-transcript-write
          (atomic-change-group
            (let ((start (car bounds)))
              (delete-region start (cdr bounds))
              (goto-char start)
              (insert (agy-emash-ui--render-fragment-text new-state))
              (agy-emash-ui--index-put block-id start)
              (goto-char (min (+ start pos-offset) (point-max))))))))))

(defun agy-emash-ui-open-location-at-point ()
  "Open the file location attached to the fragment at point, if any."
  (interactive)
  (let* ((state (get-text-property (point) 'agy-emash-fragment-state))
         (loc (and state (plist-get state :location))))
    (if loc
        (agy-emash-ui-open-file loc)
      (message "No file location on this card"))))

(provide 'agy-emash-ui)
;;; agy-emash-ui.el ends here
