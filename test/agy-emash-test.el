;;; agy-emash-test.el --- Offline ERT unit tests for agy-emash -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests ACP protocol handling, permission queue integration, transcript
;; rendering, replay trimming, quota formatting, and session list views
;; against `emash-core'.  All subprocesses and connections are mocked.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'agy-emash)

(defun agy-emash-test--ht (&rest kvs)
  "Build an `equal' hash-table from plist KVS."
  (apply #'emash-ht kvs))

(defun agy-emash-test--mock-conn ()
  "Create a fake ACP conn and captured outbound message box `(list nil)'."
  (let ((sent (list nil))
        (conn (agy-emash-acp--make-conn
               :process nil
               :session-handlers (make-hash-table :test 'equal)
               :pending (make-hash-table :test 'equal)
               :initialized t)))
    (cons conn sent)))

(ert-deftest agy-emash-test-acp-handshake-and-framing ()
  "Verify ACP newline framing, initialize payload, and callback dispatch."
  (let* ((sent nil)
         (conn (agy-emash-acp--make-conn
                :session-handlers (make-hash-table :test 'equal)
                :pending (make-hash-table :test 'equal)
                :send-fn (lambda (line)
                           (push (json-parse-string line :object-type 'alist)
                                 sent))))
         (init-ok nil)
         (init-res nil))
    (agy-emash-acp-initialize
     conn (lambda (ok res) (setq init-ok ok init-res res)))
    (should (= (length sent) 1))
    (let* ((req (car sent))
           (id (alist-get 'id req))
           (params (alist-get 'params req)))
      (should (equal (alist-get 'method req) "initialize"))
      (should (equal (alist-get 'protocolVersion params) 1))
      ;; Feed fragmented JSON line across two chunks
      (let ((resp (concat "{\"jsonrpc\":\"2.0\",\"id\":"
                          (number-to-string id)
                          ",\"result\":{\"agentInfo\":{\"name\":\"agy\",\"version\":\"1.0\"}}}\n")))
        (agy-emash-acp--process-filter conn nil (substring resp 0 18))
        (should-not init-ok)
        (agy-emash-acp--process-filter conn nil (substring resp 18)))
      (should init-ok)
      (should (eq init-res conn))
      (should (equal (emash-hash-get (agy-emash-acp-conn-agent-info conn) "name")
                     "agy"))
      (should (agy-emash-acp-conn-initialized conn)))))

(ert-deftest agy-emash-test-acp-permission-roundtrip ()
  "Verify `session/request_permission' routes to UI and responds cleanly."
  (let* ((sent nil)
         (conn (agy-emash-acp--make-conn
                :session-handlers (make-hash-table :test 'equal)
                :pending (make-hash-table :test 'equal)
                :initialized t
                :permission-handler #'agy-emash-input-handle-permission
                :send-fn (lambda (line)
                           (push (json-parse-string line :object-type 'alist)
                                 sent))))
         (emash-auto-approve-policy 'off)
         (emash-composer-permission-reader
          (lambda (_prompt choices)
            (should (member "Allow once" choices))
            "Allow once")))
    (agy-emash-acp--handle-line
     conn
     (json-serialize
      (agy-emash-test--ht
       "jsonrpc" "2.0"
       "id" 77
       "method" "session/request_permission"
       "params"
       (agy-emash-test--ht
        "sessionId" "sess-1"
        "toolCall" (agy-emash-test--ht "title" "Run ls" "kind" "execute")
        "options" (vector
                   (agy-emash-test--ht "optionId" "opt-allow"
                                       "name" "Allow once"
                                       "kind" "allow_once")
                   (agy-emash-test--ht "optionId" "opt-reject"
                                       "name" "Reject"
                                       "kind" "reject_once"))))))
    (should (= (length sent) 1))
    (let ((reply (car sent)))
      (should (equal (alist-get 'id reply) 77))
      (should (equal (alist-get 'optionId
                                (alist-get 'outcome (alist-get 'result reply)))
                     "opt-allow")))))

(ert-deftest agy-emash-test-auto-approve-and-non-intrusive-queue ()
  "Verify `all-safe' auto-approval, queuing, manual answer, and toggle draining."
  (let* ((sent nil)
         (conn (agy-emash-acp--make-conn
                :session-handlers (make-hash-table :test 'equal)
                :pending (make-hash-table :test 'equal)
                :initialized t
                :send-fn (lambda (line)
                           (push (json-parse-string line :object-type 'alist)
                                 sent))))
         (emash-composer--pending-interactions nil)
         (emash-permission-prompt-policy 'always-queue))
    (with-temp-buffer
      (agy-emash-mode)
      (puthash "s-perm" (current-buffer) agy-emash--chat-buffers)
      (setq-local emash-auto-approve-policy 'all-safe)
      ;; 1) Read tool -> auto-approved immediately
      (agy-emash-input-handle-permission
       conn 10
       (agy-emash-test--ht
        "sessionId" "s-perm"
        "toolCall" (agy-emash-test--ht "title" "Read foo.el" "kind" "read")
        "options" (vector (agy-emash-test--ht "optionId" "allow-1"
                                             "kind" "allow_once"
                                             "name" "Allow"))))
      (should (= (length sent) 1))
      (should (= (emash-composer-pending-count (current-buffer)) 0))
      ;; 2) Execute command -> queued, not auto-approved under `all-safe'
      (agy-emash-input-handle-permission
       conn 11
       (agy-emash-test--ht
        "sessionId" "s-perm"
        "toolCall" (agy-emash-test--ht
                    "title" "Run shell"
                    "kind" "execute"
                    "rawInput" (agy-emash-test--ht "CommandLine" "rm -rf /tmp/x"))
        "options" (vector (agy-emash-test--ht "optionId" "allow-2"
                                             "kind" "allow_once"
                                             "name" "Allow once"))))
      (should (= (length sent) 1))
      (should (= (emash-composer-pending-count (current-buffer)) 1))
      ;; 3) Answer pending manually via reader
      (let ((emash-composer-permission-reader (lambda (_p _c) "Allow once")))
        (agy-emash-answer-permission))
      (should (= (length sent) 2))
      (should (= (emash-composer-pending-count (current-buffer)) 0))
      ;; 4) Turn auto-approve off, queue another execute, then toggle to `all'
      (setq-local emash-auto-approve-policy nil)
      (agy-emash-input-handle-permission
       conn 12
       (agy-emash-test--ht
        "sessionId" "s-perm"
        "toolCall" (agy-emash-test--ht "title" "Run echo" "kind" "execute")
        "options" (vector (agy-emash-test--ht "optionId" "allow-3"
                                             "kind" "allow_once"
                                             "name" "Allow once"))))
      (should (= (emash-composer-pending-count (current-buffer)) 1))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "all (auto-approve everything, unsafe)")))
        (emash-composer-toggle-auto-approve t))
      (should (eq emash-auto-approve-policy 'all))
      (should (= (length sent) 3))
      (should (= (emash-composer-pending-count (current-buffer)) 0))
      (remhash "s-perm" agy-emash--chat-buffers))))

(ert-deftest agy-emash-test-live-turn-tools-diff-and-modeline ()
  "Verify user echo suppression, tool cards, diffs, mode-line, and derivation."
  (with-temp-buffer
    (agy-emash-mode)
    (should (derived-mode-p 'emash-mode))
    (setq emash-transcript--last-user-text "fix foo")
    (emash-transcript-user-message "fix foo")
    ;; Server replays user chunk matching last-user-text -> suppressed once
    (agy-emash-render-handle-update
     (agy-emash-test--ht
      "sessionUpdate" "user_message_chunk"
      "content" (agy-emash-test--ht "text" "fix foo")))
    ;; Second identical text is not suppressed
    (should-not emash-transcript--last-user-text)
    ;; Thought + edit tool with diff + markdown message
    (agy-emash-render-handle-update
     (agy-emash-test--ht
      "sessionUpdate" "agent_thought_chunk"
      "content" (agy-emash-test--ht "text" "Inspecting foo.el")))
    (agy-emash-render-handle-update
     (agy-emash-test--ht
      "sessionUpdate" "tool_call"
      "toolCallId" "tc-edit"
      "name" "replace_file"
      "title" "Edit foo.el"
      "kind" "edit"
      "status" "completed"
      "locations" (vector (agy-emash-test--ht "path" "/tmp/foo.el"))
      "content" (vector (agy-emash-test--ht "type" "diff"
                                             "path" "/tmp/foo.el"
                                             "oldText" "(defun old () nil)"
                                             "newText" "(defun new () t)"))))
    (agy-emash-render-handle-update
     (agy-emash-test--ht
      "sessionUpdate" "agent_message_chunk"
      "content" (agy-emash-test--ht "text" "Updated **foo.el** cleanly.")))
    (agy-emash-render-handle-update
     (agy-emash-test--ht "sessionUpdate" "usage_update" "used" 5000 "size" 100000))
    (agy-emash-render-handle-update
     (agy-emash-test--ht
      "sessionUpdate" "config_option_update"
      "configOptions"
      (vector
       (agy-emash-test--ht
        "id" "model" "currentValue" "m1"
        "options" (vector (agy-emash-test--ht "value" "m1" "name" "Gemini Pro")))
       (agy-emash-test--ht "id" "thought_level" "currentValue" "high"))))
    (emash-transcript-finish-turn 120 40 "end_turn" '("end_turn"))
    (save-excursion
      (goto-char (point-min))
      (search-forward "Edit foo.el")
      (beginning-of-line)
      (emash-ui-toggle-fold-at-point))
    (let ((text (buffer-substring-no-properties (point-min) (point-max)))
          (ml (emash-transcript-mode-line)))
      (should (= (cl-count t (split-string text "\n")
                           :test (lambda (_ line) (string-match-p "^fix foo$" line)))
                 1))
      (should (string-match-p "Think  Inspecting foo\\.el" text))
      (should (string-match-p "Edit foo\\.el" text))
      (should (string-match-p "\\+ (defun new () t)" text))
      (should (string-match-p "Updated foo\\.el cleanly\\." text))
      (should (string-match-p "Gemini Pro" ml))
      (should (string-match-p "high" ml))
      (should (string-match-p "5%" ml)))))

(ert-deftest agy-emash-test-slash-command-capf ()
  "Verify `available_commands_update' feeds `emash-composer-capf' `/` completion."
  (with-temp-buffer
    (agy-emash-mode)
    (agy-emash-render-handle-update
     (agy-emash-test--ht
      "sessionUpdate" "available_commands_update"
      "availableCommands"
      (vector (agy-emash-test--ht "name" "compact" "description" "Compact context")
              (agy-emash-test--ht "name" "plan" "description" "Plan mode"))))
    (goto-char (point-max))
    (insert "/co")
    (let* ((res (emash-composer-capf))
           (cands (nth 2 res)))
      (should res)
      (should (member "/compact" cands))
      (should (equal (try-completion "/co" cands) "/compact")))))

(ert-deftest agy-emash-test-session-load-replay-and-turn-limit ()
  "Verify `session/load' replay trims to recent turns and expands with load-all."
  (with-temp-buffer
    (agy-emash-mode)
    (let ((emash-max-replay-turns 1))
      (agy-emash-render-begin-replay nil)
      (agy-emash-render-handle-update
       (agy-emash-test--ht
        "sessionUpdate" "user_message_chunk"
        "content" (agy-emash-test--ht "text" "turn one prompt")))
      (agy-emash-render-handle-update
       (agy-emash-test--ht
        "sessionUpdate" "agent_message_chunk"
        "content" (agy-emash-test--ht "text" "turn one reply")))
      (agy-emash-render-handle-update
       (agy-emash-test--ht
        "sessionUpdate" "user_message_chunk"
        "content" (agy-emash-test--ht "text" "turn two prompt")))
      (agy-emash-render-handle-update
       (agy-emash-test--ht
        "sessionUpdate" "agent_message_chunk"
        "content" (agy-emash-test--ht "text" "turn two reply")))
      (agy-emash-render-finish-replay)
      (let ((txt (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match-p "1 earlier turn hidden" txt))
        (should-not (string-match-p "turn one prompt" txt))
        (should (string-match-p "turn two prompt" txt))
        (should (string-match-p "turn two reply" txt)))
      ;; Reload all
      (emash-transcript-reset-state)
      (agy-emash-render-begin-replay t)
      (agy-emash-render-handle-update
       (agy-emash-test--ht
        "sessionUpdate" "user_message_chunk"
        "content" (agy-emash-test--ht "text" "turn one prompt")))
      (agy-emash-render-handle-update
       (agy-emash-test--ht
        "sessionUpdate" "user_message_chunk"
        "content" (agy-emash-test--ht "text" "turn two prompt")))
      (agy-emash-render-finish-replay)
      (let ((txt (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match-p "turn one prompt" txt))
        (should (string-match-p "turn two prompt" txt))))))

(ert-deftest agy-emash-test-default-model-effort-and-title-rename ()
  "Verify default model/effort config application and `session_info_update' rename."
  (let* ((sent nil)
         (conn (agy-emash-acp--make-conn
                :session-handlers (make-hash-table :test 'equal)
                :pending (make-hash-table :test 'equal)
                :initialized t))
         (agy-emash-default-model "gemini-4-hydrogen")
         (agy-emash-default-effort "high"))
    (cl-letf (((symbol-function 'agy-emash-acp-live-p) (lambda (_) t))
              ((symbol-function 'agy-emash-acp-set-config-option)
               (lambda (_c _sid cid val cb)
                 (push (cons cid val) sent)
                 (funcall cb t
                          (agy-emash-test--ht
                           "configOptions"
                           (vector
                            (agy-emash-test--ht
                             "id" "model" "currentValue" (if (equal cid "model") val "gemini-4-hydrogen")
                             "options" (vector (agy-emash-test--ht "value" "gemini-4-hydrogen")))
                            (agy-emash-test--ht
                             "id" "thought_level" "currentValue" (if (equal cid "thought_level") val "low")
                             "options" (vector (agy-emash-test--ht "value" "low")
                                               (agy-emash-test--ht "value" "high")))))))))
      (with-temp-buffer
        (agy-emash-mode)
        (setq agy-emash--session-id "sid-abc123")
        (setq agy-emash--config-options
              (vector
               (agy-emash-test--ht
                "id" "model" "currentValue" "old-m"
                "options" (vector (agy-emash-test--ht "value" "gemini-4-hydrogen")
                                  (agy-emash-test--ht "value" "old-m")))
               (agy-emash-test--ht
                "id" "thought_level" "currentValue" "low"
                "options" (vector (agy-emash-test--ht "value" "low")
                                  (agy-emash-test--ht "value" "high")))))
        (agy-emash--apply-default-config (current-buffer) conn "sid-abc123")
        (should (equal (nreverse sent)
                       '(("model" . "gemini-4-hydrogen")
                         ("thought_level" . "high"))))
        (agy-emash-render-handle-update
         (agy-emash-test--ht "sessionUpdate" "session_info_update"
                             "title" "Refactor core layer"))
        (should (string-match-p "^agy: Refactor core layer" (buffer-name)))))))

(ert-deftest agy-emash-test-usage-json-formatting ()
  "Verify `agy-emash--render-usage-json' renders quota groups and bars."
  (with-temp-buffer
    (agy-emash--render-usage-json
     (json-serialize
      (agy-emash-test--ht
       "command"
       (agy-emash-test--ht
        "data"
        (agy-emash-test--ht
         "groups"
         (vector
          (agy-emash-test--ht
           "name" "Gemini Models"
           "description" "Daily pool"
           "buckets"
           (vector (agy-emash-test--ht "name" "Gemini 4"
                                       "remaining_fraction" 0.75
                                       "reset_time" "2026-12-09T00:00:00Z")))))))))
    (let ((txt (buffer-substring-no-properties (point-min) (point-max))))
      (should (string-match-p "agy Account Quota" txt))
      (should (string-match-p "Gemini Models" txt))
      (should (string-match-p "75%" txt))
      (should (string-match-p "Resets: 2026-12-09T00:00:00Z" txt)))))

(ert-deftest agy-emash-test-session-list-render ()
  "Verify `agy-emash-session-render' delegates cleanly to `emash-session-render'."
  (with-temp-buffer
    (emash-session-list-mode)
    (setq-local emash-session--cwd "/tmp/proj-a")
    (agy-emash-session-render
     (vector
      (agy-emash-test--ht "sessionId" "s1" "cwd" "/tmp/proj-a"
                          "title" "Session One" "updatedAt" "2026-12-08T10:00:00Z")
      (agy-emash-test--ht "sessionId" "s2" "cwd" "/tmp/proj-b"
                          "title" "Session Two" "updatedAt" "2026-12-08T09:00:00Z")))
    (let ((txt (buffer-substring-no-properties (point-min) (point-max))))
      (should (string-match-p "agy-emash Sessions" txt))
      (should (string-match-p "Session One" txt))
      (should (string-match-p "Session Two" txt)))))

(ert-deftest agy-emash-test-ibuffer-registration-and-normalization ()
  "Verify `agy' registers in `emash-ibuffer' and normalizes ACP sessions."
  (let ((spec (cdr (assoc "agy" emash-ibuffer-backends))))
    (should spec)
    (should (eq (plist-get spec :mode) 'agy-emash-mode))
    (let ((items (agy-emash--normalize-sessions
                  (vector (agy-emash-test--ht
                           "sessionId" "acp-1"
                           "cwd" "/tmp/proj-a"
                           "title" "ACP Task"
                           "updatedAt" "2026-12-09T01:00:00Z")))))
      (should (= (length items) 1))
      (should (equal (plist-get (car items) :id) "acp-1"))
      (should (equal (plist-get (car items) :title) "ACP Task")))
    (let ((conn (agy-emash-acp--make-conn
                 :session-handlers (make-hash-table :test 'equal)
                 :pending (make-hash-table :test 'equal)
                 :initialized t)))
      (with-temp-buffer
        (agy-emash-mode)
        (agy-emash--bind-session (current-buffer) conn "acp-1" "/tmp/proj-a" "ACP Task")
        (should (equal emash-chat--backend "agy"))
        (should (equal emash-chat--session-id "acp-1"))
        (remhash "acp-1" agy-emash--chat-buffers)))))

(provide 'agy-emash-test)
;;; agy-emash-test.el ends here
