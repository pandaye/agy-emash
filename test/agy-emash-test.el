;;; agy-emash-test.el --- Offline ERT unit tests for agy-emash -*- lexical-binding: t; -*-

;;; Commentary:
;; 100% offline unit tests using mocked ACP connections and real ACP JSON-RPC
;; message shapes.  Never spawns `agy' or performs network requests.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)

(let ((root (file-name-directory
             (directory-file-name
              (file-name-directory (or load-file-name buffer-file-name))))))
  (add-to-list 'load-path root))

(require 'agy-emash)

(defun agy-emash-test--make-mock-conn (&optional permission-handler)
  "Create an offline mock `agy-emash-acp-conn' capturing outgoing JSON lines.
Returns (CONN . SENT-CELL) where (car SENT-CELL) is newest-first sent lines."
  (let* ((sent (list nil))
         (conn (agy-emash-acp--make-conn
                :permission-handler permission-handler
                :send-fn (lambda (line)
                           (push (string-trim-right line) (car sent))))))
    (cons conn sent)))

(defun agy-emash-test--feed (conn json-str)
  "Feed JSON-STR (as if received from stdout) into CONN."
  (agy-emash-acp--process-filter conn nil (concat json-str "\n")))

(defun agy-emash-test--json (str)
  "Parse JSON STR into a hash-table."
  (json-parse-string str :object-type 'hash-table))

(ert-deftest agy-emash-test-acp-handshake-and-chunked-framing ()
  "Verify `initialize' coalescing and partial chunk reassembly."
  (pcase-let* ((`(,conn . ,sent) (agy-emash-test--make-mock-conn))
               (waiter1 nil)
               (waiter2 nil))
    (agy-emash-acp-initialize conn (lambda (ok _c) (setq waiter1 ok)))
    (agy-emash-acp-initialize conn (lambda (ok _c) (setq waiter2 ok)))
    ;; Only one initialize request sent despite two concurrent callers
    (should (= (length (car sent)) 1))
    ;; Feed response split across two chunks
    (let ((resp "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"protocolVersion\":1,\"agentInfo\":{\"name\":\"Antigravity ACP Server\",\"version\":\"1.5.22\"},\"agentCapabilities\":{\"loadSession\":true}}}"))
      (agy-emash-acp--process-filter conn nil (substring resp 0 25))
      (should-not waiter1)
      (agy-emash-acp--process-filter conn nil (concat (substring resp 25) "\n")))
    (should (eq waiter1 t))
    (should (eq waiter2 t))
    (should (agy-emash-acp-conn-initialized conn))
    (should (equal (gethash "name" (agy-emash-acp-conn-agent-info conn))
                   "Antigravity ACP Server"))))

(ert-deftest agy-emash-test-acp-permission-roundtrip ()
  "Verify server-initiated `session/request_permission' preserves string ID."
  (pcase-let* ((`(,conn . ,sent)
                (agy-emash-test--make-mock-conn #'agy-emash-input-handle-permission))
               (agy-emash-input-permission-reader
                (lambda (_prompt choices)
                  (should (equal choices '("Allow" "Deny")))
                  "Allow")))
    (agy-emash-test--feed
     conn
     "{\"jsonrpc\":\"2.0\",\"id\":\"1\",\"method\":\"session/request_permission\",\"params\":{\"sessionId\":\"s1\",\"toolCall\":{\"toolCallId\":\"c1\",\"name\":\"run_command\",\"title\":\"echo acp-ok\",\"kind\":\"execute\",\"status\":\"pending\"},\"options\":[{\"optionId\":\"allow\",\"name\":\"Allow\",\"kind\":\"allow_once\"},{\"optionId\":\"deny\",\"name\":\"Deny\",\"kind\":\"reject_once\"}]}}")
    (should (= (length (car sent)) 1))
    (let* ((reply (agy-emash-test--json (caar sent)))
           (res (gethash "result" reply))
           (outcome (gethash "outcome" res)))
      (should (equal (gethash "id" reply) "1"))
      (should (equal (gethash "outcome" outcome) "selected"))
      (should (equal (gethash "optionId" outcome) "allow")))))

(ert-deftest agy-emash-test-render-live-turn-tools-and-modeline ()
  "Verify live turn streaming, tool card updates, folding, and mode-line."
  (with-temp-buffer
    (agy-emash-mode)
    (setq agy-emash-render--busy t)
    ;; Config + usage + commands
    (agy-emash-render-handle-update
     (agy-emash-test--json
      "{\"sessionUpdate\":\"config_option_update\",\"configOptions\":[{\"id\":\"model\",\"currentValue\":\"gemini-4-neon\",\"options\":[{\"value\":\"gemini-4-neon\",\"name\":\"Gemini 4 Neon\"}]},{\"id\":\"thought_level\",\"currentValue\":\"low\",\"options\":[]},{\"id\":\"mode\",\"currentValue\":\"default\",\"options\":[]}]}"))
    (agy-emash-render-handle-update
     (agy-emash-test--json
      "{\"sessionUpdate\":\"usage_update\",\"used\":24372,\"size\":1048576}"))
    (should (string-prefix-p "<" (agy-emash-render-mode-line)))
    (should (string-suffix-p ">" (agy-emash-render-mode-line)))
    (should (string-match-p "Gemini 4 Neon" (agy-emash-render-mode-line)))
    (should (string-match-p "low" (agy-emash-render-mode-line)))
    (should (string-match-p "2%%" (agy-emash-render-mode-line)))
    (should (member '(:eval (agy-emash-render-mode-line)) mode-line-misc-info))
    (should (equal (agy-emash--buffer-name "s1" "Demo") "agy: Demo"))
    (should (equal (agy-emash--buffer-name "1234567890" nil) "agy: 12345678"))

    ;; Thinking chunk
    (agy-emash-render-handle-update
     (agy-emash-test--json
      "{\"sessionUpdate\":\"agent_thought_chunk\",\"content\":{\"type\":\"text\",\"text\":\"Checking package file\"}}"))
    (should (string-match-p "✶ Think" (buffer-string)))

    ;; Tool call in_progress -> pending -> completed
    (agy-emash-render-handle-update
     (agy-emash-test--json
      "{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"c1\",\"name\":\"run_command\",\"kind\":\"execute\",\"title\":\"echo acp-ok\",\"status\":\"in_progress\",\"rawInput\":{\"CommandLine\":\"echo acp-ok\"}}"))
    ;; User manually unfolds tool card before it finishes
    (let ((bounds (agy-emash-ui-find-fragment "tool-c1")))
      (should bounds)
      (goto-char (car bounds))
      (agy-emash-ui-toggle-fold-at-point))
    ;; Subsequent update must preserve unfolded state and show output
    (agy-emash-render-handle-update
     (agy-emash-test--json
      "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"c1\",\"name\":\"run_command\",\"kind\":\"execute\",\"title\":\"echo acp-ok\",\"status\":\"completed\",\"rawInput\":{\"CommandLine\":\"echo acp-ok\"},\"rawOutput\":{\"output\":\"acp-ok\\n\",\"exit_code\":0},\"content\":[{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"acp-ok\"}}]}"))
    (should (string-match-p "\\$ echo acp-ok" (buffer-string)))
    (should (string-match-p "acp-ok" (buffer-string)))

    ;; Assistant chunks + turn completion
    (agy-emash-render-handle-update
     (agy-emash-test--json
      "{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"Done with **bold** and `code`.\"}}"))
    (agy-emash-render-finish-turn
     (agy-emash-test--json "{\"totalTokens\":1200,\"outputTokens\":42}")
     "end_turn")
    (should-not agy-emash-render--busy)
    ;; Process cards carry the faint `┆ ' left rail
    (let ((tb (agy-emash-ui-find-fragment "tool-c1")))
      (should tb)
      (should (equal (substring-no-properties
                      (get-text-property (car tb) 'line-prefix))
                     "┆ ")))
    ;; Blank line separates process output from final assistant prose
    (should (string-match-p "\n\nDone with bold and code\\." (buffer-string)))
    (should (string-match-p "1200 tok (42 out)" (buffer-string)))
    (should (string-match-p "Copy" (buffer-string)))))

(ert-deftest agy-emash-test-edit-diff-card-rendering ()
  "Verify `edit_file' and `write_file' tool cards render aligned +/- diff bodies."
  (with-temp-buffer
    (agy-emash-mode)
    ;; 1. In-progress `edit_file' previews rawInput Target/Replacement
    (agy-emash-render-handle-update
     (agy-emash-test--json
      "{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"ed1\",\"name\":\"edit_file\",\"kind\":\"edit\",\"title\":\"File demo.txt\",\"status\":\"in_progress\",\"locations\":[{\"path\":\"/tmp/demo.txt\"}],\"rawInput\":{\"Path\":\"/tmp/demo.txt\",\"Target\":\"hello\",\"Replacement\":\"world\"}}"))
    ;; Unfold card
    (let ((tb (agy-emash-ui-find-fragment "tool-ed1")))
      (should tb)
      (goto-char (car tb))
      (agy-emash-ui-toggle-fold-at-point))
    (should (string-match-p "- hello" (buffer-string)))
    (should (string-match-p "\\+ world" (buffer-string)))

    ;; 2. Settled `edit_file' with `{type: "diff", oldText, newText}' replaces preview
    (agy-emash-render-handle-update
     (agy-emash-test--json
      "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"ed1\",\"name\":\"edit_file\",\"kind\":\"edit\",\"title\":\"File demo.txt\",\"status\":\"completed\",\"locations\":[{\"path\":\"/tmp/demo.txt\"}],\"rawInput\":{\"Path\":\"/tmp/demo.txt\",\"Target\":\"hello\",\"Replacement\":\"world\"},\"rawOutput\":{},\"content\":[{\"type\":\"diff\",\"path\":\"/tmp/demo.txt\",\"oldText\":\"line 1\\nhello\\nline 3\\n\",\"newText\":\"line 1\\nworld\\nline 3\\n\"}]}"))
    (let ((txt (buffer-string)))
      (should (string-match-p "/tmp/demo.txt" txt))
      (should (string-match-p "line 1" txt))
      (should (string-match-p "- hello" txt))
      (should (string-match-p "\\+ world" txt))
      (should (string-match-p "line 3" txt))
      (should (string-match-p "└ \\+1 -1" txt))
      (should-not (string-match-p "{}" txt)))
    (goto-char (point-min))
    (search-forward "- hello")
    (should (eq (get-text-property (match-beginning 0) 'face)
                'agy-emash-diff-del-face))
    (search-forward "+ world")
    (should (eq (get-text-property (match-beginning 0) 'face)
                'agy-emash-diff-add-face))

    ;; 3. Settled `write_file' (newText only, no oldText)
    (agy-emash-render-handle-update
     (agy-emash-test--json
      "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"wr1\",\"name\":\"write_file\",\"kind\":\"edit\",\"title\":\"File new.txt\",\"status\":\"completed\",\"locations\":[{\"path\":\"/tmp/new.txt\"}],\"content\":[{\"type\":\"diff\",\"path\":\"/tmp/new.txt\",\"newText\":\"alpha\\nbeta\"}]}"))
    (let ((tb (agy-emash-ui-find-fragment "tool-wr1")))
      (should tb)
      (goto-char (car tb))
      (agy-emash-ui-toggle-fold-at-point))
    (let ((txt (buffer-string)))
      (should (string-match-p "\\+ alpha" txt))
      (should (string-match-p "\\+ beta" txt))
      (should (string-match-p "└ \\+2 -0" txt)))))

(ert-deftest agy-emash-test-markdown-rendering ()
  "Verify org-level headings (no underline), fenced code blocks, and links."
  (with-temp-buffer
    (insert "# Title\n## Sub\n\nSee [pkg](file:///tmp/demo.el) and `foo`.\n\n```elisp\n(message \"hi\")\n```\n")
    (agy-emash-markdown-render-region (point-min) (point-max))
    (let ((txt (buffer-string)))
      (should (string-match-p "Title" txt))
      (should-not (string-match-p "^# " txt))
      (should (string-match-p "─── elisp ───" txt))
      (should (string-match-p "pkg" txt))
      ;; Level 1 & 2 headings inherit org-level-1 / org-level-2 with no underline
      (goto-char (point-min))
      (search-forward "Title")
      (let ((f1 (get-text-property (1- (point)) 'face)))
        (should (or (eq f1 'agy-emash-markdown-heading-1-face)
                    (memq 'agy-emash-markdown-heading-1-face f1))))
      (should (eq (face-attribute 'agy-emash-markdown-heading-1-face :inherit)
                  'org-level-1))
      (should-not (eq (face-attribute 'agy-emash-markdown-heading-1-face :underline) t))
      (search-forward "Sub")
      (let ((f2 (get-text-property (1- (point)) 'face)))
        (should (or (eq f2 'agy-emash-markdown-heading-2-face)
                    (memq 'agy-emash-markdown-heading-2-face f2))))
      (should (eq (face-attribute 'agy-emash-markdown-heading-2-face :inherit)
                  'org-level-2))
      ;; User message face carries background and full-line extend
      (should (equal (face-attribute 'agy-emash-user-body-face :background)
                     "#3c3836"))
      (should (eq (face-attribute 'agy-emash-user-body-face :extend) t))
      ;; `font-lock-face' mirrors `face' on headings
      (goto-char (point-min))
      (search-forward "Title")
      (should (get-text-property (1- (point)) 'font-lock-face))
      ;; Clickable file link
      (search-forward "pkg")
      (should (equal (get-text-property (1- (point)) 'help-echo)
                     "file:///tmp/demo.el")))))

(ert-deftest agy-emash-test-markdown-multilevel-lists ()
  "Verify multi-level ordered/unordered lists get level faces, glyphs, and wrap-prefix."
  (with-temp-buffer
    (insert (concat "1. First **bold**\n"
                    "   - Sub unordered `code`\n"
                    "     1. Third level ordered\n"
                    "       * Fourth level bullet\n"
                    "> Quote with **bold**\n"))
    (agy-emash-markdown-render-region (point-min) (point-max))
    (goto-char (point-min))
    ;; Level 0 ordered marker `1.'
    (should (eq (get-text-property (point) 'face)
                'agy-emash-markdown-list-1-face))
    (should (equal (get-text-property (point) 'wrap-prefix) "   "))
    ;; Level 1 unordered marker `-` -> `◦` with list-2 face
    (forward-line 1)
    (search-forward "-")
    (let ((pos (match-beginning 0)))
      (should (eq (get-text-property pos 'face) 'agy-emash-markdown-list-2-face))
      (should (equal (get-text-property pos 'display) "◦"))
      (should (equal (get-text-property pos 'wrap-prefix) "     ")))
    ;; Level 2 ordered marker `1.' -> list-3 face
    (forward-line 1)
    (search-forward "1.")
    (let ((pos (match-beginning 0)))
      (should (eq (get-text-property pos 'face) 'agy-emash-markdown-list-3-face))
      (should (equal (get-text-property pos 'wrap-prefix) "        ")))
    ;; Level 3 unordered marker `*` -> `▫` with list-4 face
    (forward-line 1)
    (search-forward "*")
    (let ((pos (match-beginning 0)))
      (should (eq (get-text-property pos 'face) 'agy-emash-markdown-list-4-face))
      (should (equal (get-text-property pos 'display) "▫")))
    ;; Blockquote renders accent bar, readable quote face, wrap-prefix, and inline bold
    (forward-line 1)
    (should (eq (get-text-property (point) 'face)
                'agy-emash-markdown-quote-bar-face))
    (should (equal (substring-no-properties (get-text-property (point) 'wrap-prefix))
                   "│ "))
    (should-not (eq (face-attribute 'agy-emash-markdown-quote-face :inherit) 'shadow))
    (search-forward "bold")
    (let ((f (get-text-property (match-beginning 0) 'face)))
      (should (memq 'bold f))
      (should (memq 'agy-emash-markdown-quote-face f)))))

(defun agy-emash-test--visual-width (str)
  "Return terminal visual width of STR treating box-drawing glyphs as 1 column."
  (let ((w 0))
    (dotimes (i (length str))
      (let ((ch (aref str i)))
        (setq w (+ w (if (memq ch '(?│ ?├ ?─ ?┼ ?┤))
                         1
                       (char-width ch))))))
    w))

(ert-deftest agy-emash-test-markdown-table-cjk-align-and-inline ()
  "Verify GFM tables render with Unicode borders, CJK alignment, inline markup, and `<br>'."
  (with-temp-buffer
    (insert (concat "| 模块 | 状态 | 数量 |\n"
                    "| :--- | :---: | ---: |\n"
                    "| `acp` | **完成** | 12 |\n"
                    "| [链接](file:///tmp/a.el) | 行一<br>行二 | 3\\|4 |\n"))
    (agy-emash-markdown-render-region (point-min) (point-max))
    (let* ((txt (string-trim-right (buffer-string) "\n"))
           (lines (split-string txt "\n"))
           (widths (mapcar #'agy-emash-test--visual-width lines)))
      ;; Header + separator + row1 + 2 physical lines for row2 = 5 lines
      (should (= (length lines) 5))
      ;; Every physical row must share the exact same terminal display width
      (should (cl-every (lambda (w) (= w (car widths))) widths))
      ;; Unicode box-drawing borders
      (should (string-prefix-p "│" (nth 0 lines)))
      (should (string-prefix-p "├" (nth 1 lines)))
      (should (string-match-p "┼" (nth 1 lines)))
      (should (string-suffix-p "┤" (nth 1 lines)))
      ;; Escaped pipe and inline formatting preserved, <br> split cleanly
      (should (string-match-p "3|4" txt))
      (should-not (string-match-p "<br>" txt))
      (should (string-match-p "行一" (nth 3 lines)))
      (should (string-match-p "行二" (nth 4 lines)))
      ;; Right alignment: 1 left margin space + 2 alignment spaces before `12`
      (should (string-match-p "│   12 │" (nth 2 lines)))
      ;; Clickable link survives inside table cell
      (goto-char (point-min))
      (search-forward "链接")
      (should (equal (get-text-property (1- (point)) 'help-echo)
                     "file:///tmp/a.el")))))

(ert-deftest agy-emash-test-markdown-table-wrapping-and-code-fence-guard ()
  "Verify narrow-width column wrapping keeps alignment and code blocks stay untouched."
  (cl-letf (((symbol-function 'agy-emash-markdown--table-target-width)
             (lambda (&optional _w) 40)))
    (with-temp-buffer
      (insert (concat "| ColA | Description |\n"
                      "| --- | --- |\n"
                      "| ok | This is a very long description containing [file](file:///tmp/x.el) and more words |\n\n"
                      "```markdown\n"
                      "| raw | table |\n"
                      "| --- | --- |\n"
                      "```\n"))
      (agy-emash-markdown-render-region (point-min) (point-max))
      (let* ((txt (buffer-string))
             (table-lines
              (cl-remove-if-not
               (lambda (l) (or (string-prefix-p "│" l) (string-prefix-p "├" l)))
               (split-string txt "\n"))))
        ;; Long row must wrap into multiple physical lines
        (should (> (length table-lines) 3))
        ;; Every physical table line fits target width 40 and aligns evenly
        (let ((w0 (agy-emash-test--visual-width (car table-lines))))
          (should (<= w0 40))
          (should (cl-every (lambda (l) (= (agy-emash-test--visual-width l) w0))
                            table-lines)))
        ;; Link inside wrapped cell still clickable
        (goto-char (point-min))
        (search-forward "file")
        (should (equal (get-text-property (1- (point)) 'help-echo)
                       "file:///tmp/x.el"))
        ;; Table inside fenced code block was NOT converted to Unicode borders
        (should (string-match-p "| raw | table |" txt))))))

(ert-deftest agy-emash-test-input-history-and-slash-capf ()
  "Verify composer input history and `/` command CAPF."
  (with-temp-buffer
    (agy-emash-mode)
    (agy-emash-render-handle-update
     (agy-emash-test--json
      "{\"sessionUpdate\":\"available_commands_update\",\"availableCommands\":[{\"name\":\"compact\",\"description\":\"Compact conversation\"},{\"name\":\"goal\",\"description\":\"Run goal\"}]}"))
    ;; History recall preserves unsent draft
    (agy-emash-input-record-history "first question")
    (agy-emash-input-record-history "second question")
    (agy-emash-input-replace "unsent draft")
    (agy-emash-input-history-prev)
    (should (equal (agy-emash-input-text) "second question"))
    (agy-emash-input-history-prev)
    (should (equal (agy-emash-input-text) "first question"))
    (agy-emash-input-history-next)
    (should (equal (agy-emash-input-text) "second question"))
    (agy-emash-input-history-next)
    (should (equal (agy-emash-input-text) "unsent draft"))

    ;; Slash CAPF triggers immediately at `/', supplies metadata, and exits with space
    (should (memq #'agy-emash-input-command-capf completion-at-point-functions))
    (should (memq #'agy-emash-input-file-capf completion-at-point-functions))
    (agy-emash-input-replace "/")
    (goto-char (point-max))
    (let ((capf (agy-emash-input-command-capf)))
      (should capf)
      (should (member "/compact" (nth 2 capf)))
      (should (member "/goal" (nth 2 capf)))
      (should (eq (plist-get (nthcdr 3 capf) :company-prefix-length) t))
      (should (eq (funcall (plist-get (nthcdr 3 capf) :company-kind) "/compact")
                  'function))
      (should (string-match-p
               "Compact conversation"
               (funcall (plist-get (nthcdr 3 capf) :annotation-function) "/compact"))))

    ;; Exit function appends trailing space once without duplicating existing spaces
    (agy-emash-input-replace "/compact")
    (goto-char (point-max))
    (let ((exit (plist-get (nthcdr 3 (agy-emash-input-command-capf)) :exit-function)))
      (funcall exit "/compact" 'exact)
      (should (equal (agy-emash-input-text) "/compact"))
      (funcall exit "/compact" 'finished)
      (should (equal (agy-emash-input-text) "/compact "))
      (goto-char (1- (point-max)))
      (funcall exit "/compact" 'finished)
      (should (equal (agy-emash-input-text) "/compact ")))

    ;; Typed characters after `❯ ' must NOT inherit `agy-emash-prompt-face'
    (agy-emash-input-replace "")
    (goto-char (point-max))
    (self-insert-command 1 ?a)
    (should (equal (agy-emash-input-text) "a"))
    (should-not (get-text-property (agy-emash-input-start-pos) 'face))

    ;; Combined CAPF stays nil on plain prose
    (agy-emash-input-replace "hello world")
    (goto-char (point-max))
    (should-not (agy-emash-input-capf))))

(ert-deftest agy-emash-test-file-capf-cache-and-exit-space ()
  "Verify `@' file CAPF avoids 400-file truncation, caches, and appends space."
  (let* ((tmp-dir (file-name-as-directory (make-temp-file "agy-capf-" t)))
         (fake-files (cl-loop for i from 1 to 500
                              collect (format "%sfile-%03d.el" tmp-dir i)))
         (scan-count 0))
    (unwind-protect
        (cl-letf (((symbol-function 'project-current)
                   (lambda (&optional _maybe-prompt _dir) 'mock-proj))
                  ((symbol-function 'project-files)
                   (lambda (_proj)
                     (setq scan-count (1+ scan-count))
                     fake-files)))
          (with-temp-buffer
            (setq default-directory tmp-dir)
            (agy-emash-mode)
            ;; Typing bare `@' immediately triggers file CAPF with empty prefix
            (agy-emash-input-replace "check @")
            (goto-char (point-max))
            (let* ((capf (agy-emash-input-file-capf))
                   (beg (nth 0 capf))
                   (end (nth 1 capf))
                   (cands (nth 2 capf))
                   (props (nthcdr 3 capf)))
              (should capf)
              (should (= beg end))
              (should (= (length cands) 500))
              (should (member "file-500.el" cands))
              (should (eq (plist-get props :category) 'agy-emash-file))
              (should (eq (plist-get props :company-prefix-length) t))
              (should (eq (plist-get props :exclusive) 'no))
              ;; Subsequent query within TTL reuses cached file list
              (agy-emash-input-replace "check @file-500")
              (goto-char (point-max))
              (should (agy-emash-input-file-capf))
              (should (= scan-count 1))
              ;; Completing `@' token appends a single trailing space
              (agy-emash-input-replace "check @file-500.el")
              (goto-char (point-max))
              (funcall (plist-get props :exit-function) "file-500.el" 'finished)
              (should (equal (agy-emash-input-text) "check @file-500.el ")))))
      (delete-directory tmp-dir t))))

(ert-deftest agy-emash-test-session-list-and-load-replay ()
  "Verify session list grouping and `session/load' history replay."
  (with-temp-buffer
    (agy-emash-session-list-mode)
    (agy-emash-session-render
     (vector
      (agy-emash-test--json
       "{\"sessionId\":\"s-1\",\"cwd\":\"/tmp/proj-a\",\"title\":\"Alpha\",\"updatedAt\":\"2026-12-03T03:32:21Z\"}")
      (agy-emash-test--json
       "{\"sessionId\":\"s-2\",\"cwd\":\"/tmp/proj-b\",\"title\":\"Beta\",\"updatedAt\":\"2026-12-02T01:10:00Z\"}")))
    (let ((txt (buffer-string)))
      (should (string-match-p "Recents" txt))
      (should (string-match-p "Alpha" txt))
      (should (string-match-p "/tmp/proj-a" txt))
      (should (string-match-p "Beta" txt))))

  ;; Replay via `session/load' buffered updates
  (with-temp-buffer
    (agy-emash-mode)
    (agy-emash-render-begin-replay)
    (agy-emash-render-handle-update
     (agy-emash-test--json
      "{\"sessionUpdate\":\"user_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"Hello\"}}"))
    (agy-emash-render-handle-update
     (agy-emash-test--json
      "{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"r1\",\"name\":\"read_file\",\"kind\":\"read\",\"title\":\"File a.el\",\"status\":\"completed\",\"locations\":[{\"path\":\"/tmp/a.el\"}],\"rawOutput\":\"line 1\"}"))
    (agy-emash-render-handle-update
     (agy-emash-test--json
      "{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"Replayed reply.\"}}"))
    (agy-emash-render-finish-replay)
    (let ((txt (buffer-string)))
      (should (string-match-p "Hello" txt))
      (should (string-match-p "File a\\.el" txt))
      (should (string-match-p "Replayed reply\\." txt)))))

(ert-deftest agy-emash-test-long-session-scalability-guards ()
  "Verify O(1) fragment cache, tool output truncation, and replay turn trimming."
  ;; 1. O(1) fragment index tracks updates and survives fold toggles
  (with-temp-buffer
    (agy-emash-mode)
    (agy-emash-ui-upsert-fragment "k1" :header "Card 1" :body "body1" :folded t)
    (agy-emash-ui-upsert-fragment "k2" :header "Card 2" :body "body2" :folded t)
    (should (markerp (gethash "k1" agy-emash-ui--fragment-index)))
    (should (markerp (gethash "k2" agy-emash-ui--fragment-index)))
    (let ((b1 (agy-emash-ui-find-fragment "k1")))
      (should b1)
      (goto-char (car b1))
      (agy-emash-ui-toggle-fold-at-point))
    ;; Expanding k1 shifts k2 downward; cached marker for k2 must auto-shift
    (let ((b2 (agy-emash-ui-find-fragment "k2")))
      (should b2)
      (should (equal (get-text-property (car b2) 'agy-emash-block-id) "k2"))))

  ;; 2. Oversized tool output truncates preserving head and tail
  (let ((agy-emash-max-tool-output-chars 400))
    (let* ((big (concat "HEAD-MARKER-" (make-string 1000 ?x) "-TAIL-MARKER"))
           (out (agy-emash-render--truncate-output big)))
      (should (string-match-p "HEAD-MARKER-" out))
      (should (string-match-p "-TAIL-MARKER" out))
      (should (string-match-p "truncated" out))
      (should (< (length out) (length big)))))

  ;; 3. Replay trims to latest N turns and shows notice; load-all keeps all
  (let ((agy-emash-max-replay-turns 2))
    (with-temp-buffer
      (agy-emash-mode)
      (agy-emash-render-begin-replay)
      (dolist (n '(1 2 3 4))
        (agy-emash-render-handle-update
         (agy-emash-test--json
          (format "{\"sessionUpdate\":\"user_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"Turn %d\"}}" n)))
        (agy-emash-render-handle-update
         (agy-emash-test--json
          (format "{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"Reply %d\"}}" n))))
      (agy-emash-render-finish-replay)
      (let ((txt (buffer-string)))
        (should (string-match-p "2 earlier turns hidden" txt))
        (should-not (string-match-p "Turn 1" txt))
        (should-not (string-match-p "Turn 2" txt))
        (should (string-match-p "Turn 3" txt))
        (should (string-match-p "Reply 4" txt))))))

(ert-deftest agy-emash-test-usage-render ()
  "Verify `agy usage --json' account quota formatting."
  (with-temp-buffer
    (agy-emash-usage-mode)
    (agy-emash--render-usage-json
     "{\"status\":\"SUCCESS\",\"command\":{\"name\":\"usage\",\"data\":{\"groups\":[{\"name\":\"Gemini Models\",\"description\":\"Models: Gemini 4 Neon\",\"buckets\":[{\"name\":\"Weekly Limit Remaining\",\"remaining_fraction\":0.79,\"description\":\"Refreshes in 4 days.\"},{\"name\":\"Five Hour Limit Remaining\",\"remaining_fraction\":0.15,\"reset_time\":\"2026-12-03T08:00:00Z\"}]}]}}}")
    (let ((txt (buffer-string)))
      (should (string-match-p "Gemini Models" txt))
      (should (string-match-p "Weekly Limit Remaining" txt))
      (should (string-match-p "79%" txt))
      (should (string-match-p "15%" txt))
      (should (string-match-p "Refreshes in 4 days\\." txt))
      (should (string-match-p "Resets: 2026-12-03T08:00:00Z" txt)))))

(ert-deftest agy-emash-test-auto-approve-rules-and-denylist ()
  "Verify client auto-approval policies, chaining-bypass defense, and denylist."
  (let ((safe-cmd (agy-emash-test--json
                   "{\"toolCall\":{\"name\":\"run_command\",\"kind\":\"execute\",\"args\":{\"CommandLine\":\"git status\"}}}"))
        (chained-cmd (agy-emash-test--json
                      "{\"toolCall\":{\"name\":\"run_command\",\"kind\":\"execute\",\"args\":{\"CommandLine\":\"git status && rm -rf /tmp/x\"}}}"))
        (danger-cmd (agy-emash-test--json
                     "{\"toolCall\":{\"name\":\"run_command\",\"kind\":\"execute\",\"args\":{\"CommandLine\":\"git push --force origin main\"}}}"))
        (normal-cmd (agy-emash-test--json
                     "{\"toolCall\":{\"name\":\"run_command\",\"kind\":\"execute\",\"args\":{\"CommandLine\":\"echo hi\"}}}"))
        (edit-tool (agy-emash-test--json
                    "{\"toolCall\":{\"name\":\"edit_file\",\"kind\":\"edit\",\"args\":{}}}")))
    ;; nil policy never auto-approves
    (should-not (agy-emash-input--should-auto-approve-p safe-cmd nil))
    ;; `rules' allows safe prefix & safe kind, blocks chained/unknown/dangerous
    (should (agy-emash-input--should-auto-approve-p safe-cmd 'rules))
    (should (agy-emash-input--should-auto-approve-p edit-tool 'rules))
    (should-not (agy-emash-input--should-auto-approve-p normal-cmd 'rules))
    (should-not (agy-emash-input--should-auto-approve-p chained-cmd 'rules))
    (should-not (agy-emash-input--should-auto-approve-p danger-cmd 'rules))
    ;; `all-safe' allows normal command, still blocks dangerous commands
    (should (agy-emash-input--should-auto-approve-p normal-cmd 'all-safe))
    (should-not (agy-emash-input--should-auto-approve-p danger-cmd 'all-safe))
    (should-not (agy-emash-input--should-auto-approve-p chained-cmd 'all-safe))
    ;; `all' approves everything
    (should (agy-emash-input--should-auto-approve-p danger-cmd 'all)))

  ;; Auto-approve replies silently without emitting echo-area messages
  (let ((agy-emash-auto-approve-policy 'all-safe)
        (messages nil))
    (pcase-let* ((`(,conn . ,sent)
                  (agy-emash-test--make-mock-conn #'agy-emash-input-handle-permission)))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (agy-emash-test--feed
         conn
         "{\"jsonrpc\":\"2.0\",\"id\":\"9\",\"method\":\"session/request_permission\",\"params\":{\"sessionId\":\"s1\",\"toolCall\":{\"toolCallId\":\"c9\",\"name\":\"run_command\",\"title\":\"echo ok\",\"kind\":\"execute\",\"status\":\"pending\",\"args\":{\"CommandLine\":\"echo ok\"}},\"options\":[{\"optionId\":\"allow\",\"name\":\"Allow\",\"kind\":\"allow_once\"}]}}"))
      (should (= (length (car sent)) 1))
      (should-not messages))))

(ert-deftest agy-emash-test-default-model-effort-and-title-rename ()
  "Verify default model/effort auto-selection and late title buffer renaming."
  (let ((agy-emash-default-model "gemini-4-hydrogen")
        (agy-emash-default-effort "high"))
    (pcase-let* ((`(,conn . ,sent) (agy-emash-test--make-mock-conn))
                 (buf (agy-emash--prepare-chat-buffer "s-new" "/tmp" "New Session")))
      (unwind-protect
          (progn
            (agy-emash--bind-session buf conn "s-new" "/tmp" "New Session")
            (should (equal (buffer-name buf) "agy: New Session"))
            (with-current-buffer buf
              (agy-emash--apply-session-meta
               (agy-emash-test--json
                "{\"configOptions\":[{\"id\":\"model\",\"currentValue\":\"gemini-4-neon\",\"options\":[{\"value\":\"gemini-4-neon\",\"name\":\"Gemini 4 Neon\"},{\"value\":\"gemini-4-hydrogen\",\"name\":\"Gemini 4 Hydrogen\"}]},{\"id\":\"thought_level\",\"currentValue\":\"low\",\"options\":[{\"value\":\"low\",\"name\":\"Low\"},{\"value\":\"high\",\"name\":\"High\"}]}]}")))
            (agy-emash--apply-default-config buf conn "s-new")
            ;; First request switches model to gemini-4-hydrogen
            (should (= (length (car sent)) 1))
            (let ((req1 (agy-emash-test--json (caar sent))))
              (should (equal (gethash "method" req1) "session/set_config_option"))
              (should (equal (gethash "configId" (gethash "params" req1)) "model"))
              (should (equal (gethash "value" (gethash "params" req1))
                             "gemini-4-hydrogen"))
              ;; Server responds with updated model, effort still low
              (agy-emash-test--feed
               conn
               (format "{\"jsonrpc\":\"2.0\",\"id\":%d,\"result\":{\"configOptions\":[{\"id\":\"model\",\"currentValue\":\"gemini-4-hydrogen\",\"options\":[{\"value\":\"gemini-4-hydrogen\",\"name\":\"Gemini 4 Hydrogen\"}]},{\"id\":\"thought_level\",\"currentValue\":\"low\",\"options\":[{\"value\":\"low\",\"name\":\"Low\"},{\"value\":\"high\",\"name\":\"High\"}]}]}}"
                       (gethash "id" req1))))
            ;; Second request switches thought_level to high
            (should (= (length (car sent)) 2))
            (let ((req2 (agy-emash-test--json (caar sent))))
              (should (equal (gethash "configId" (gethash "params" req2))
                             "thought_level"))
              (should (equal (gethash "value" (gethash "params" req2)) "high"))
              (agy-emash-test--feed
               conn
               (format "{\"jsonrpc\":\"2.0\",\"id\":%d,\"result\":{\"configOptions\":[{\"id\":\"model\",\"currentValue\":\"gemini-4-hydrogen\",\"options\":[{\"value\":\"gemini-4-hydrogen\",\"name\":\"Gemini 4 Hydrogen\"}]},{\"id\":\"thought_level\",\"currentValue\":\"high\",\"options\":[{\"value\":\"low\",\"name\":\"Low\"},{\"value\":\"high\",\"name\":\"High\"}]}]}}"
                       (gethash "id" req2))))
            (with-current-buffer buf
              (let ((ml (agy-emash-render-mode-line)))
                (should (string-match-p "Gemini 4 Hydrogen" ml))
                (should (string-match-p "high" ml))))
            ;; Late `session_info_update' renames buffer from `agy: New Session'
            (agy-emash-test--feed
             conn
             "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s-new\",\"update\":{\"sessionUpdate\":\"session_info_update\",\"title\":\"Hydrogen Session\"}}}")
            (should (equal (buffer-name buf) "agy: Hydrogen Session")))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest agy-emash-test-hyperbole-target-resolution ()
  "Verify Hyperbole target extraction in thinking, tool cards, and prose."
  (let* ((tmp-dir (make-temp-file "agy-hb-" t))
         (sub-dir (expand-file-name "sub" tmp-dir))
         (f1 (expand-file-name "foo.el" tmp-dir))
         (f2 (expand-file-name "bar.el" sub-dir)))
    (unwind-protect
        (progn
          (make-directory sub-dir t)
          (with-temp-file f1 (insert "line1\nline2\n"))
          (with-temp-file f2 (insert "line1\nline2\nline3\n"))
          (with-temp-buffer
            (setq default-directory (file-name-as-directory tmp-dir))
            (agy-emash-mode)
            ;; Thinking block with CJK-adjacent filename and sub/bar.el:3
            (agy-emash-render-thought-chunk "先看下foo.el，还有sub/bar.el:3。")
            ;; Tool card header with :location
            (agy-emash-render-handle-update
             (agy-emash-test--json
              (format "{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"tc1\",\"name\":\"read_file\",\"kind\":\"read\",\"title\":\"File bar.el\",\"status\":\"completed\",\"locations\":[{\"path\":%S}],\"rawOutput\":\"ok\"}"
                      f2)))
            ;; Assistant Markdown link with custom label and trailing period path
            (agy-emash-render-assistant-chunk
             (format "Open [custom label](file://%s#L2) and foo.el.\n" f1))
            (agy-emash-render-finish-turn nil "end_turn")
            ;; Expand thinking card so its body is visible
            (goto-char (car (agy-emash-ui-find-fragment "thought-1")))
            (agy-emash-ui-toggle-fold-at-point)

            ;; 1. CJK-adjacent file in thinking body
            (goto-char (point-min))
            (search-forward "先看下foo")
            (let ((t1 (agy-emash-ui--hyperbole-at-point)))
              (should (eq (plist-get t1 :kind) 'file))
              (should (equal (plist-get t1 :path) f1)))

            ;; 2. sub/bar.el:3 with trailing Chinese period
            (search-forward "sub/bar.el")
            (let ((t2 (agy-emash-ui--hyperbole-at-point)))
              (should (eq (plist-get t2 :kind) 'file))
              (should (equal (plist-get t2 :path) f2))
              (should (equal (plist-get t2 :line) 3)))

            ;; 3. Tool card header `:location' when cursor sits on `File'
            (let ((tb (agy-emash-ui-find-fragment "tool-tc1")))
              (goto-char (car tb))
              (search-forward "File" (cdr tb))
              (let ((t3 (agy-emash-ui--hyperbole-at-point)))
                (should (eq (plist-get t3 :kind) 'file))
                (should (equal (plist-get t3 :path) f2))))

            ;; 4. Rendered Markdown link (`custom label')
            (search-forward "custom")
            (let ((t4 (agy-emash-ui--hyperbole-at-point)))
              (should (eq (plist-get t4 :kind) 'link))
              (should (equal (plist-get t4 :url) (format "file://%s#L2" f1))))

            ;; 5. Trailing period after filename in prose
            (search-forward "and foo")
            (let ((t5 (agy-emash-ui--hyperbole-at-point)))
              (should (eq (plist-get t5 :kind) 'file))
              (should (equal (plist-get t5 :path) f1)))))
      (delete-directory tmp-dir t))))

(ert-deftest agy-emash-test-non-intrusive-permission-queue ()
  "Verify permission requests never steal focus from another buffer."
  (let ((agy-emash-input--pending-permissions nil)
        (agy-emash-permission-prompt-policy 'active-chat-only)
        (agy-emash-auto-approve-policy nil)
        (prompted nil))
    (pcase-let* ((`(,conn . ,sent)
                  (agy-emash-test--make-mock-conn #'agy-emash-input-handle-permission))
                 (agy-emash-input-permission-reader
                  (lambda (_prompt _choices)
                    (setq prompted t)
                    "Allow")))
      (let ((chat-buf (generate-new-buffer " *test-chat*"))
            (other-buf (generate-new-buffer " *test-other*")))
        (unwind-protect
            (let ((agy-emash-input-session-buffer-fn
                   (lambda (sid) (when (equal sid "s-bg") chat-buf))))
              (with-current-buffer chat-buf
                (agy-emash-mode))
              ;; User is working in OTHER-BUF when permission arrives
              (with-current-buffer other-buf
                (agy-emash-test--feed
                 conn
                 "{\"jsonrpc\":\"2.0\",\"id\":\"7\",\"method\":\"session/request_permission\",\"params\":{\"sessionId\":\"s-bg\",\"toolCall\":{\"toolCallId\":\"c7\",\"name\":\"run_command\",\"title\":\"echo hi\",\"kind\":\"execute\",\"status\":\"pending\",\"args\":{\"CommandLine\":\"echo hi\"}},\"options\":[{\"optionId\":\"allow\",\"name\":\"Allow\",\"kind\":\"allow_once\"},{\"optionId\":\"deny\",\"name\":\"Deny\",\"kind\":\"reject_once\"}]}}"))
              ;; Must NOT have popped up or sent a reply yet
              (should-not prompted)
              (should (= (length (car sent)) 0))
              (should (= (agy-emash-input-pending-count chat-buf) 1))
              (with-current-buffer chat-buf
                (should (string-match-p "APPROVAL(1)" (agy-emash-render-mode-line))))
              ;; User explicitly answers when ready (C-c C-a)
              (with-current-buffer chat-buf
                (agy-emash-answer-permission))
              (should prompted)
              (should (= (agy-emash-input-pending-count chat-buf) 0))
              (should (= (length (car sent)) 1))
              (let ((reply (agy-emash-test--json (caar sent))))
                (should (equal (gethash "id" reply) "7"))
                (should (equal (gethash "optionId"
                                        (gethash "outcome" (gethash "result" reply)))
                               "allow"))))
          (kill-buffer chat-buf)
          (kill-buffer other-buf))))))

(ert-deftest agy-emash-test-adjacent-folded-fragments-isolate-mouse-face ()
  "Verify consecutive folded fragment headers do not share a contiguous `mouse-face'."
  (with-temp-buffer
    (agy-emash-mode)
    (agy-emash-ui-upsert-fragment "f1" :header "Think 1" :body "b1" :folded t)
    (agy-emash-ui-upsert-fragment "f2" :header "Tool 2" :body "b2" :folded t)
    (let* ((b1 (agy-emash-ui-find-fragment "f1"))
           (b2 (agy-emash-ui-find-fragment "f2"))
           (eol1 (1- (cdr b1))))
      (should (eq (get-text-property (car b1) 'mouse-face) 'highlight))
      (should-not (get-text-property eol1 'mouse-face))
      (should (eq (get-text-property eol1 'keymap) agy-emash-ui-header-map))
      (should (eq (get-text-property (car b2) 'mouse-face) 'highlight))
      ;; `next-single-property-change' from `car b1' stops at `eol1', not `cdr b2'.
      (should (= (next-single-property-change (car b1) 'mouse-face) eol1)))))

(provide 'agy-emash-test)
;;; agy-emash-test.el ends here
