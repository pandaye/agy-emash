;;; agy-emash-acp.el --- ACP JSON-RPC stdio client for agy-emash -*- lexical-binding: t; -*-

;; Author: agy-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, ai, acp

;;; Commentary:
;; Thin JSON-RPC 2.0 client over stdio for `agy acp --stdio'.
;; Owns subprocess lifecycle, line-framed JSON decoding, request/response
;; correlation, `session/update' routing, and server-initiated
;; `session/request_permission' dispatch.
;;
;; All credentials and session storage stay inside the unmodified `agy'
;; binary; this module never reads token files or proxies model APIs.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup agy-emash nil
  "TUI-friendly Emacs client for Antigravity CLI (`agy') via ACP."
  :group 'tools
  :prefix "agy-emash-")

(defcustom agy-emash-executable "agy"
  "Path or command name of the Antigravity CLI binary."
  :type 'string
  :group 'agy-emash)

(defcustom agy-emash-acp-args '("acp" "--stdio")
  "Arguments passed to `agy-emash-executable' when starting ACP."
  :type '(repeat string)
  :group 'agy-emash)

(defcustom agy-emash-extra-args nil
  "Extra flags appended to `agy-emash-acp-args', e.g. (\"--sandbox\")."
  :type '(repeat string)
  :group 'agy-emash)

(cl-defstruct (agy-emash-acp-conn (:constructor agy-emash-acp--make-conn))
  "Live or mocked connection to an `agy acp --stdio' server."
  process
  (partial "")
  (next-id 0)
  (pending (make-hash-table :test 'equal))
  (initialized nil)
  (initializing nil)
  (init-waiters nil)
  capabilities
  agent-info
  (session-handlers (make-hash-table :test 'equal))
  permission-handler
  stderr-buffer
  (closed nil)
  send-fn)

(defvar agy-emash-acp--default-conn nil
  "Shared default ACP connection for interactive Emacs sessions.")

(defun agy-emash-acp--hash-get (obj key &optional default)
  "Fetch string KEY from hash-table OBJ, or return DEFAULT."
  (if (hash-table-p obj)
      (gethash key obj default)
    default))

(defun agy-emash-acp-live-p (conn)
  "Return non-nil when CONN is open and able to accept requests."
  (and (agy-emash-acp-conn-p conn)
       (not (agy-emash-acp-conn-closed conn))
       (or (functionp (agy-emash-acp-conn-send-fn conn))
           (let ((proc (agy-emash-acp-conn-process conn)))
             (and (processp proc) (process-live-p proc))))))

(defun agy-emash-acp--send-raw (conn obj)
  "Serialize OBJ as a single NDJSON line and write it to CONN."
  (unless (agy-emash-acp-live-p conn)
    (error "ACP connection is not live"))
  (let ((line (concat (json-serialize obj) "\n"))
        (send-fn (agy-emash-acp-conn-send-fn conn)))
    (if (functionp send-fn)
        (funcall send-fn line)
      (process-send-string (agy-emash-acp-conn-process conn) line))))

(defun agy-emash-acp-request (conn method params callback)
  "Send JSON-RPC request METHOD with PARAMS on CONN.
CALLBACK is called as (CALLBACK OK RESULT-OR-ERROR)."
  (if (not (agy-emash-acp-live-p conn))
      (progn
        (when (functionp callback)
          (funcall callback nil '((message . "ACP connection is closed"))))
        nil)
    (let* ((id (cl-incf (agy-emash-acp-conn-next-id conn)))
           (payload `((jsonrpc . "2.0")
                      (id . ,id)
                      (method . ,method)
                      (params . ,(or params (make-hash-table :test 'equal))))))
      (when (functionp callback)
        (puthash id callback (agy-emash-acp-conn-pending conn)))
      (agy-emash-acp--send-raw conn payload)
      id)))

(defun agy-emash-acp-notify (conn method params)
  "Send JSON-RPC notification METHOD with PARAMS on CONN."
  (when (agy-emash-acp-live-p conn)
    (agy-emash-acp--send-raw
     conn `((jsonrpc . "2.0")
            (method . ,method)
            (params . ,(or params (make-hash-table :test 'equal)))))))

(defun agy-emash-acp-respond (conn id result &optional error-obj)
  "Reply to a server-initiated request ID on CONN.
ID is preserved as received (string or integer)."
  (when (agy-emash-acp-live-p conn)
    (agy-emash-acp--send-raw
     conn (if error-obj
              `((jsonrpc . "2.0") (id . ,id) (error . ,error-obj))
            `((jsonrpc . "2.0") (id . ,id) (result . ,result))))))

(defun agy-emash-acp-register-session (conn session-id handler)
  "Route `session/update' notifications for SESSION-ID on CONN to HANDLER.
HANDLER is called with the decoded `update' hash-table."
  (when (and (agy-emash-acp-conn-p conn) session-id)
    (if handler
        (puthash session-id handler (agy-emash-acp-conn-session-handlers conn))
      (remhash session-id (agy-emash-acp-conn-session-handlers conn)))))

(defun agy-emash-acp--fail-pending (conn reason)
  "Fail all pending requests and init waiters on CONN with REASON."
  (let ((pending (agy-emash-acp-conn-pending conn))
        (waiters (agy-emash-acp-conn-init-waiters conn))
        (err (let ((ht (make-hash-table :test 'equal)))
               (puthash "message" reason ht)
               ht)))
    (setf (agy-emash-acp-conn-init-waiters conn) nil
          (agy-emash-acp-conn-initializing conn) nil)
    (let ((cbs nil))
      (maphash (lambda (_k cb) (push cb cbs)) pending)
      (clrhash pending)
      (dolist (cb (nreverse cbs))
        (condition-case nil
            (funcall cb nil err)
          (error nil))))
    (dolist (cb (nreverse waiters))
      (condition-case nil
          (funcall cb nil err)
        (error nil)))))

(defun agy-emash-acp--handle-message (conn msg)
  "Dispatch a single decoded JSON-RPC hash-table MSG on CONN."
  (let ((id (gethash "id" msg))
        (method (gethash "method" msg))
        (result (gethash "result" msg))
        (err (gethash "error" msg))
        (params (gethash "params" msg)))
    (cond
     ;; Server notification
     ((and method (null id))
      (when (equal method "session/update")
        (let* ((sid (agy-emash-acp--hash-get params "sessionId"))
               (upd (agy-emash-acp--hash-get params "update"))
               (handler (and sid
                             (gethash sid (agy-emash-acp-conn-session-handlers conn)))))
          (when (functionp handler)
            (condition-case handler-err
                (funcall handler upd params)
              (error
               (message "agy-emash: session handler error: %s"
                        (error-message-string handler-err))))))))
     ;; Server -> Client request
     ((and method id)
      (if (equal method "session/request_permission")
          (let ((handler (agy-emash-acp-conn-permission-handler conn)))
            (if (functionp handler)
                (condition-case handler-err
                    (funcall handler conn id params)
                  (error
                   (message "agy-emash: permission handler error: %s"
                            (error-message-string handler-err))
                   (agy-emash-acp-reply-permission-cancelled conn id)))
              (agy-emash-acp-reply-permission-cancelled conn id)))
        (agy-emash-acp-respond
         conn id nil
         `((code . -32601)
           (message . ,(format "Method %s not implemented" method))))))
     ;; Response to our request
     (id
      (let* ((pending (agy-emash-acp-conn-pending conn))
             (cb (or (gethash id pending)
                     (and (stringp id)
                          (gethash (string-to-number id) pending)))))
        (remhash id pending)
        (when (stringp id)
          (remhash (string-to-number id) pending))
        (when (functionp cb)
          (condition-case cb-err
              (if err
                  (funcall cb nil err)
                (funcall cb t result))
            (error
             (message "agy-emash: RPC callback error: %s"
                      (error-message-string cb-err))))))))))

(defun agy-emash-acp--handle-line (conn line)
  "Parse and dispatch one NDJSON LINE for CONN."
  (let ((trimmed (string-trim line)))
    (unless (string-empty-p trimmed)
      (condition-case err
          (let ((msg (json-parse-string trimmed :object-type 'hash-table)))
            (when (hash-table-p msg)
              (agy-emash-acp--handle-message conn msg)))
        (error
         (message "agy-emash: malformed ACP JSON: %s"
                  (error-message-string err)))))))

(defun agy-emash-acp--process-filter (conn _proc chunk)
  "Accumulate CHUNK into CONN's line buffer and dispatch complete lines."
  (let ((buf (concat (agy-emash-acp-conn-partial conn) chunk))
        (start 0))
    (while (string-match "\n" buf start)
      (let ((line (substring buf start (match-beginning 0))))
        (setq start (match-end 0))
        (agy-emash-acp--handle-line conn line)))
    (setf (agy-emash-acp-conn-partial conn) (substring buf start))))

(defun agy-emash-acp--process-sentinel (conn _proc event)
  "Handle ACP subprocess termination EVENT on CONN."
  (unless (agy-emash-acp-conn-closed conn)
    (setf (agy-emash-acp-conn-closed conn) t
          (agy-emash-acp-conn-initialized conn) nil)
    (agy-emash-acp--fail-pending
     conn (format "ACP process exited: %s" (string-trim event)))
    (when (eq conn agy-emash-acp--default-conn)
      (setq agy-emash-acp--default-conn nil))))

(defun agy-emash-acp-start (&optional permission-handler)
  "Start a new `agy acp --stdio' process and return its `agy-emash-acp-conn'."
  (unless (executable-find agy-emash-executable)
    (user-error "Cannot find `%s' in PATH" agy-emash-executable))
  (let* ((stderr-buf (generate-new-buffer " *agy-emash-acp-stderr*"))
         (conn (agy-emash-acp--make-conn
                :permission-handler permission-handler
                :stderr-buffer stderr-buf))
         (cmd (append (list agy-emash-executable)
                      agy-emash-acp-args
                      agy-emash-extra-args))
         (proc (make-process
                :name "agy-emash-acp"
                :command cmd
                :connection-type 'pipe
                :coding 'utf-8-unix
                :noquery t
                :stderr stderr-buf
                :filter (lambda (p chunk)
                          (agy-emash-acp--process-filter conn p chunk))
                :sentinel (lambda (p ev)
                            (agy-emash-acp--process-sentinel conn p ev)))))
    (setf (agy-emash-acp-conn-process conn) proc)
    conn))

(defun agy-emash-acp-stop (conn)
  "Gracefully close CONN and terminate its subprocess if live."
  (when (agy-emash-acp-conn-p conn)
    (setf (agy-emash-acp-conn-closed conn) t
          (agy-emash-acp-conn-initialized conn) nil)
    (agy-emash-acp--fail-pending conn "ACP connection stopped")
    (let ((proc (agy-emash-acp-conn-process conn)))
      (when (and (processp proc) (process-live-p proc))
        (delete-process proc)))
    (let ((sbuf (agy-emash-acp-conn-stderr-buffer conn)))
      (when (buffer-live-p sbuf)
        (kill-buffer sbuf)))
    (when (eq conn agy-emash-acp--default-conn)
      (setq agy-emash-acp--default-conn nil))))

(defun agy-emash-acp-initialize (conn callback)
  "Perform ACP `initialize' handshake on CONN and invoke CALLBACK."
  (cond
   ((agy-emash-acp-conn-initialized conn)
    (when (functionp callback)
      (funcall callback t conn)))
   ((agy-emash-acp-conn-initializing conn)
    (when (functionp callback)
      (push callback (agy-emash-acp-conn-init-waiters conn))))
   (t
    (setf (agy-emash-acp-conn-initializing conn) t)
    (when (functionp callback)
      (push callback (agy-emash-acp-conn-init-waiters conn)))
    (agy-emash-acp-request
     conn "initialize"
     `((protocolVersion . 1)
       (clientInfo . ((name . "agy-emash") (version . "0.1.0")))
       (clientCapabilities . ((fs . ((readTextFile . :false)
                                     (writeTextFile . :false))))))
     (lambda (ok res)
       (let ((waiters (nreverse (agy-emash-acp-conn-init-waiters conn))))
         (setf (agy-emash-acp-conn-initializing conn) nil
               (agy-emash-acp-conn-init-waiters conn) nil)
         (if ok
             (progn
               (setf (agy-emash-acp-conn-initialized conn) t
                     (agy-emash-acp-conn-capabilities conn)
                     (agy-emash-acp--hash-get res "agentCapabilities")
                     (agy-emash-acp-conn-agent-info conn)
                     (agy-emash-acp--hash-get res "agentInfo"))
               (dolist (cb waiters)
                 (funcall cb t conn)))
           (dolist (cb waiters)
             (funcall cb nil res)))))))))

(defun agy-emash-acp-ensure (callback &optional permission-handler)
  "Ensure the shared ACP connection is started and initialized.
CALLBACK is called as (CALLBACK OK CONN-OR-ERROR)."
  (unless (agy-emash-acp-live-p agy-emash-acp--default-conn)
    (setq agy-emash-acp--default-conn
          (agy-emash-acp-start permission-handler)))
  (when (and permission-handler
             (null (agy-emash-acp-conn-permission-handler
                    agy-emash-acp--default-conn)))
    (setf (agy-emash-acp-conn-permission-handler agy-emash-acp--default-conn)
          permission-handler))
  (agy-emash-acp-initialize agy-emash-acp--default-conn callback))

;;; High-level ACP methods

(defun agy-emash-acp-error-message (err)
  "Format an ACP JSON-RPC error object ERR as a readable string."
  (cond
   ((hash-table-p err)
    (or (gethash "message" err)
        (format "code %s" (gethash "code" err "unknown"))))
   ((listp err)
    (or (alist-get 'message err) (format "%S" err)))
   ((stringp err) err)
   (t (format "%S" err))))

(defun agy-emash-acp-session-new (conn cwd callback)
  "Create a new session in CWD on CONN."
  (agy-emash-acp-request
   conn "session/new"
   `((cwd . ,(expand-file-name cwd))
     (mcpServers . []))
   callback))

(defun agy-emash-acp-session-list (conn cwd callback)
  "List sessions (optionally scoped/hinted by CWD) on CONN."
  (agy-emash-acp-request
   conn "session/list"
   (if cwd `((cwd . ,(expand-file-name cwd))) (make-hash-table :test 'equal))
   callback))

(defun agy-emash-acp-session-load (conn session-id cwd callback)
  "Load SESSION-ID in CWD on CONN, replaying history via `session/update'."
  (agy-emash-acp-request
   conn "session/load"
   `((sessionId . ,session-id)
     (cwd . ,(expand-file-name cwd))
     (mcpServers . []))
   callback))

(defun agy-emash-acp-session-prompt (conn session-id text callback)
  "Send TEXT prompt to SESSION-ID on CONN."
  (agy-emash-acp-request
   conn "session/prompt"
   `((sessionId . ,session-id)
     (prompt . [((type . "text") (text . ,text))]))
   callback))

(defun agy-emash-acp-session-cancel (conn session-id)
  "Cancel the currently running turn for SESSION-ID on CONN."
  (agy-emash-acp-notify
   conn "session/cancel"
   `((sessionId . ,session-id))))

(defun agy-emash-acp-set-config-option (conn session-id config-id value callback)
  "Set CONFIG-ID (model / thought_level / mode) to VALUE for SESSION-ID."
  (agy-emash-acp-request
   conn "session/set_config_option"
   `((sessionId . ,session-id)
     (configId . ,config-id)
     (value . ,value))
   callback))

(defun agy-emash-acp-reply-permission (conn request-id option-id)
  "Reply to `session/request_permission' REQUEST-ID with selected OPTION-ID."
  (agy-emash-acp-respond
   conn request-id
   `((outcome . ((outcome . "selected")
                 (optionId . ,option-id))))))

(defun agy-emash-acp-reply-permission-cancelled (conn request-id)
  "Reply to `session/request_permission' REQUEST-ID with cancelled outcome."
  (agy-emash-acp-respond
   conn request-id
   '((outcome . ((outcome . "cancelled"))))))

(provide 'agy-emash-acp)
;;; agy-emash-acp.el ends here
