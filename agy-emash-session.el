;;; agy-emash-session.el --- Session list view for agy-emash -*- lexical-binding: t; -*-

;; Author: agy-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Pure-text, TUI-friendly session list buffer (`*agy-emash-sessions*') backed
;; by ACP `session/list'.  Groups sessions by `cwd' with a compact Recents
;; section at the top.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'agy-emash-acp)
(require 'agy-emash-ui)

(declare-function agy-emash-open-session "agy-emash" (session-id &optional cwd title))
(declare-function agy-emash-new-session "agy-emash" (&optional cwd))
(declare-function agy-emash-usage "agy-emash" ())
(declare-function agy-emash-input-handle-permission "agy-emash-input" (conn req-id params))

(defconst agy-emash-session-buffer-name "*agy-emash-sessions*"
  "Name of the agy-emash session list buffer.")

(defcustom agy-emash-session-recents-limit 10
  "Maximum number of sessions shown in the top Recents section (0 hides it)."
  :type 'integer
  :group 'agy-emash)

(defvar-local agy-emash-session--cwd nil
  "Hint directory associated with this session list buffer.")

(defvar-local agy-emash-session--items nil
  "Cached list of session hash-tables from the latest `session/list'.")

(defvar agy-emash-session-list-mode-map (make-sparse-keymap)
  "Keymap for `agy-emash-session-list-mode'.")

(define-key agy-emash-session-list-mode-map (kbd "RET") #'agy-emash-session-open-at-point)
(define-key agy-emash-session-list-mode-map (kbd "c") #'agy-emash-session-create-at-point)
(define-key agy-emash-session-list-mode-map (kbd "u") #'agy-emash-usage)
(define-key agy-emash-session-list-mode-map (kbd "g") #'agy-emash-session-refresh)
(define-key agy-emash-session-list-mode-map (kbd "n") #'next-line)
(define-key agy-emash-session-list-mode-map (kbd "p") #'previous-line)

(define-derived-mode agy-emash-session-list-mode special-mode "AGY-Sessions"
  "Major mode for browsing and opening Antigravity ACP sessions."
  (setq truncate-lines t))

(defun agy-emash-session--short-time (iso-str)
  "Format ISO-8601 timestamp ISO-STR as a compact MM-DD HH:MM string."
  (if (and (stringp iso-str)
           (string-match "\\`[0-9]\\{4\\}-\\([0-9]\\{2\\}-[0-9]\\{2\\}\\)T\\([0-9]\\{2\\}:[0-9]\\{2\\}\\)"
                         iso-str))
      (format "%s %s" (match-string 1 iso-str) (match-string 2 iso-str))
    (or iso-str "")))

(defun agy-emash-session--insert-row (session &optional show-cwd)
  "Insert one selectable session row for SESSION hash-table."
  (let* ((sid (or (agy-emash-acp--hash-get session "sessionId") ""))
         (cwd (or (agy-emash-acp--hash-get session "cwd") ""))
         (title (or (agy-emash-acp--hash-get session "title") "Untitled"))
         (updated (agy-emash-session--short-time
                   (agy-emash-acp--hash-get session "updatedAt")))
         (dir-tag (when (and show-cwd (not (string-empty-p cwd)))
                    (propertize (format "  [%s]" (file-name-nondirectory
                                                  (directory-file-name cwd)))
                                'face 'agy-emash-meta-face)))
         (line (concat "  "
                       (propertize "● " 'face 'agy-emash-meta-face)
                       (propertize title 'face 'bold)
                       (or dir-tag "")
                       (unless (string-empty-p updated)
                         (propertize (format "  %s" updated)
                                     'face 'agy-emash-meta-face))
                       "\n")))
    (insert (propertize line
                        'agy-emash-session-id sid
                        'agy-emash-session-cwd cwd
                        'agy-emash-session-title title
                        'mouse-face 'highlight))))

(defun agy-emash-session-render (sessions)
  "Render SESSIONS (sequence of hash-tables) into the current list buffer."
  (let ((inhibit-read-only t)
        (items (if (sequencep sessions) (append sessions nil) nil)))
    (setq agy-emash-session--items items)
    (erase-buffer)
    (insert (propertize "agy-emash Sessions" 'face 'bold)
            (propertize "   [RET: open  c: new  u: usage  g: refresh  q: quit]\n"
                        'face 'agy-emash-meta-face)
            (propertize "────────────────────────────────────────────────────────\n\n"
                        'face 'agy-emash-divider-face))
    (if (null items)
        (insert (propertize "  No sessions found. Press `c' to start a new session.\n"
                            'face 'agy-emash-meta-face))
      ;; Recents section
      (when (> agy-emash-session-recents-limit 0)
        (insert (propertize "Recents\n" 'face 'agy-emash-prompt-face))
        (let ((count 0))
          (dolist (s items)
            (when (< count agy-emash-session-recents-limit)
              (agy-emash-session--insert-row s t)
              (setq count (1+ count)))))
        (insert "\n"))
      ;; Grouped by cwd
      (let ((groups (make-hash-table :test 'equal))
            (order nil))
        (dolist (s items)
          (let ((cwd (or (agy-emash-acp--hash-get s "cwd") "(unknown)")))
            (unless (gethash cwd groups)
              (push cwd order))
            (push s (gethash cwd groups))))
        (dolist (cwd (nreverse order))
          (insert (propertize (concat (abbreviate-file-name cwd) "\n")
                              'face 'agy-emash-prompt-face
                              'agy-emash-group-cwd cwd))
          (dolist (s (nreverse (gethash cwd groups)))
            (agy-emash-session--insert-row s nil))
          (insert "\n"))))
    (goto-char (point-min))
    (forward-line 3)))

(defun agy-emash-session-open-at-point ()
  "Open the session on the current line."
  (interactive)
  (let ((sid (get-text-property (point) 'agy-emash-session-id))
        (cwd (get-text-property (point) 'agy-emash-session-cwd))
        (title (get-text-property (point) 'agy-emash-session-title)))
    (if sid
        (agy-emash-open-session sid cwd title)
      (user-error "No session on this line"))))

(defun agy-emash-session-create-at-point ()
  "Create a new session in the directory at point or current default directory."
  (interactive)
  (let ((cwd (or (get-text-property (point) 'agy-emash-session-cwd)
                 (get-text-property (point) 'agy-emash-group-cwd)
                 agy-emash-session--cwd
                 default-directory)))
    (agy-emash-new-session cwd)))

(defun agy-emash-session-refresh ()
  "Fetch the latest session list from ACP and repaint the list buffer."
  (interactive)
  (let ((buf (get-buffer-create agy-emash-session-buffer-name))
        (cwd (or agy-emash-session--cwd default-directory)))
    (with-current-buffer buf
      (unless (derived-mode-p 'agy-emash-session-list-mode)
        (agy-emash-session-list-mode))
      (setq agy-emash-session--cwd cwd)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Loading sessions from agy acp…\n"
                            'face 'agy-emash-meta-face))))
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
                          'face 'agy-emash-tool-error-face)))))
         (agy-emash-acp-session-list
          conn-or-err cwd
          (lambda (list-ok res)
            (when (buffer-live-p buf)
              (with-current-buffer buf
                (if list-ok
                    (agy-emash-session-render
                     (agy-emash-acp--hash-get res "sessions"))
                  (let ((inhibit-read-only t))
                    (erase-buffer)
                    (insert (propertize
                             (format "session/list failed: %s\n"
                                     (agy-emash-acp-error-message res))
                             'face 'agy-emash-tool-error-face))))))))))
     #'agy-emash-input-handle-permission)
    (pop-to-buffer buf)))

(provide 'agy-emash-session)
;;; agy-emash-session.el ends here
