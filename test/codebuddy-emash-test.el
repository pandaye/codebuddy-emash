;;; codebuddy-emash-test.el --- Offline ERT unit tests for codebuddy-emash -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests CodeBuddy ACP protocol handling, vendor notification tolerance,
;; localized error formatting, incremental tool merging, permission &
;; elicitation queue integration, disk session scanning, JSONL fallback
;; replay, replay trimming, config options, and session list views against
;; `emash-core'.  All subprocesses and connections are mocked.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'codebuddy-emash)

(defun codebuddy-emash-test--ht (&rest kvs)
  "Build an `equal' hash-table from alternating KVS."
  (apply #'emash-ht kvs))

(ert-deftest codebuddy-emash-test-acp-handshake-framing-and-notifications ()
  "Verify NDJSON framing, initialize (without agentInfo), and vendor notifications."
  (let* ((sent nil)
         (conn (codebuddy-emash-acp--make-conn
                :session-handlers (make-hash-table :test 'equal)
                :pending (make-hash-table :test 'equal)
                :send-fn (lambda (line)
                           (push (json-parse-string line :object-type 'alist)
                                 sent))))
         (init-ok nil)
         (init-res nil))
    (codebuddy-emash-acp-initialize
     conn (lambda (ok res) (setq init-ok ok init-res res)))
    (should (= (length sent) 1))
    (let* ((req (car sent))
           (id (alist-get 'id req))
           (params (alist-get 'params req)))
      (should (equal (alist-get 'method req) "initialize"))
      (should (equal (alist-get 'protocolVersion params) 1))
      ;; Vendor notification before response must be silently ignored
      (codebuddy-emash-acp--handle-line
       conn
       "{\"jsonrpc\":\"2.0\",\"method\":\"_codebuddy.ai/command\",\"params\":{\"action\":\"workspace_info\"}}\n")
      ;; Fragmented initialize response without agentInfo
      (let ((resp (concat "{\"jsonrpc\":\"2.0\",\"id\":"
                          (number-to-string id)
                          ",\"result\":{\"protocolVersion\":1,\"agentCapabilities\":{\"loadSession\":true},\"authMethods\":[{\"id\":\"iOA\",\"name\":\"Login with iOA\"}]}}\n")))
        (codebuddy-emash-acp--process-filter conn nil (substring resp 0 22))
        (should-not init-ok)
        (codebuddy-emash-acp--process-filter conn nil (substring resp 22)))
      (should init-ok)
      (should (eq init-res conn))
      (should (null (codebuddy-emash-acp-conn-agent-info conn)))
      (should (equal (codebuddy-emash-acp-conn-protocol-version conn) 1))
      (should (codebuddy-emash-acp-conn-initialized conn)))))

(ert-deftest codebuddy-emash-test-acp-process-starts-in-requested-cwd ()
  "Verify the ACP subprocess inherits the connection's working directory."
  (let (captured conn)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (&rest _) "/tmp/codebuddy"))
              ((symbol-function 'make-process)
               (lambda (&rest _)
                 (setq captured default-directory)
                 'mock-process)))
      (unwind-protect
          (progn
            (setq conn (codebuddy-emash-acp-start :cwd "/home/pandaye/aish"))
            (should (equal captured "/home/pandaye/aish/"))
            (should (equal (codebuddy-emash-acp-conn-cwd conn)
                           "/home/pandaye/aish/")))
        (when conn
          (codebuddy-emash-acp-stop conn))))))

(ert-deftest codebuddy-emash-test-chats-isolate-acp-within-a-project ()
  "Create A, open B, and return to A without switching ACP sessions."
  (let ((codebuddy-emash-acp--connections (make-hash-table :test 'eq))
        (codebuddy-emash--chat-buffers (make-hash-table :test 'equal))
        (cwd temporary-file-directory)
        buffers started created loaded)
    (cl-letf (((symbol-function 'codebuddy-emash-acp-start)
               (lambda (&rest args)
                 (let ((conn (codebuddy-emash-acp--make-conn
                              :cwd (plist-get args :cwd)
                              :initialized t :send-fn #'ignore)))
                   (push conn started)
                   conn)))
              ((symbol-function 'codebuddy-emash-acp-session-new)
               (lambda (conn _cwd callback)
                 (push conn created)
                 (funcall callback t (emash-ht "sessionId" "session-a"))))
              ((symbol-function 'codebuddy-emash-acp-session-load)
               (lambda (conn sid _cwd callback)
                 (push (cons sid conn) loaded)
                 (funcall callback t (emash-ht))))
              ((symbol-function 'codebuddy-emash-session-read-replay-events)
               #'ignore)
              ((symbol-function 'pop-to-buffer)
               (lambda (buf &rest _) (push buf buffers) buf)))
      (unwind-protect
          (progn
            (codebuddy-emash-new-session cwd)
            (codebuddy-emash-open-session "session-b" cwd)
            (let ((a (gethash "session-a" codebuddy-emash--chat-buffers))
                  (b (gethash "session-b" codebuddy-emash--chat-buffers)))
              (codebuddy-emash-open-session "session-a" cwd)
              (should (eq a (car buffers)))
              (should-not (eq (car created) (cdar loaded)))
              (should (= (length started) 2))
              (kill-buffer b)
              (should (codebuddy-emash-acp-conn-closed (cdar loaded)))
              (should (codebuddy-emash-acp-live-p (car created)))))
        (mapc #'kill-buffer (delete-dups buffers))))))

(ert-deftest codebuddy-emash-test-disconnect-is-scoped-by-default ()
  "Verify that disconnect is scoped to a chat, a directory, or all chats."
  (let* ((codebuddy-emash-acp--connections (make-hash-table :test 'eq))
         (codebuddy-emash--chat-buffers (make-hash-table :test 'equal))
         (cwd "/tmp/project-a/")
         (conn-a (codebuddy-emash-acp--make-conn :cwd cwd :send-fn #'ignore))
         (conn-b (codebuddy-emash-acp--make-conn :cwd cwd :send-fn #'ignore))
         (conn-c (codebuddy-emash-acp--make-conn
                  :cwd "/tmp/project-b/" :send-fn #'ignore)))
    (dolist (conn (list conn-a conn-b conn-c))
      (puthash conn t codebuddy-emash-acp--connections))
    (with-temp-buffer
      (codebuddy-emash-mode)
      (setq codebuddy-emash--conn conn-a)
      (codebuddy-emash-disconnect)
      (should (codebuddy-emash-acp-conn-closed conn-a))
      (should (codebuddy-emash-acp-live-p conn-b))
      (should (codebuddy-emash-acp-live-p conn-c)))
    (let ((default-directory cwd))
      (codebuddy-emash-disconnect))
    (should (codebuddy-emash-acp-conn-closed conn-b))
    (should (codebuddy-emash-acp-live-p conn-c))
    (codebuddy-emash-disconnect t)
    (should (codebuddy-emash-acp-conn-closed conn-c))
    (should (= (hash-table-count codebuddy-emash-acp--connections) 0))))

(ert-deftest codebuddy-emash-test-new-session-uses-requested-connection ()
  "Verify a failed creation closes the connection for the requested directory."
  (let ((codebuddy-emash-acp--connections (make-hash-table :test 'eq))
        conn)
    (cl-letf (((symbol-function 'codebuddy-emash-acp-start)
               (lambda (&rest args)
                 (setq conn (codebuddy-emash-acp--make-conn
                             :cwd (plist-get args :cwd)
                             :initialized t :send-fn #'ignore))))
              ((symbol-function 'codebuddy-emash-acp-session-new)
               (lambda (_conn _cwd callback)
                 (funcall callback nil (emash-ht "message" "stop")))))
      (codebuddy-emash-new-session "/tmp/project-a")
      (should (equal (codebuddy-emash-acp-conn-cwd conn) "/tmp/project-a"))
      (should (codebuddy-emash-acp-conn-closed conn)))))

(ert-deftest codebuddy-emash-test-error-display-msg-and-boolean-config ()
  "Verify localized error formatting and boolean config option wire format."
  (let ((codebuddy-emash-error-language 'zh))
    (should (equal (codebuddy-emash-acp-error-message
                    (codebuddy-emash-test--ht
                     "code" -32603
                     "message" "Internal error"
                     "data" (codebuddy-emash-test--ht
                             "displayMsg" (codebuddy-emash-test--ht
                                           "zh" "模型不可用"
                                           "en" "Model unavailable"))))
                   "模型不可用"))
    (let ((codebuddy-emash-error-language 'en))
      (should (equal (codebuddy-emash-acp-error-message
                      (codebuddy-emash-test--ht
                       "code" -32603
                       "message" "Internal error"
                       "data" (codebuddy-emash-test--ht
                               "displayMsg" (codebuddy-emash-test--ht
                                             "zh" "模型不可用"
                                             "en" "Model unavailable"))))
                     "Model unavailable"))))
  ;; Boolean config option sends `type: "boolean"' and true/false
  (let* ((sent nil)
         (conn (codebuddy-emash-acp--make-conn
                :session-handlers (make-hash-table :test 'equal)
                :pending (make-hash-table :test 'equal)
                :initialized t
                :send-fn (lambda (line)
                           (push (json-parse-string line :object-type 'alist)
                                 sent)))))
    (codebuddy-emash-acp-set-config-option
     conn "sid-1" "multitask" t #'ignore "boolean")
    (let ((p (alist-get 'params (car sent))))
      (should (equal (alist-get 'configId p) "multitask"))
      (should (equal (alist-get 'type p) "boolean"))
      (should (eq (alist-get 'value p) t)))))

(ert-deftest codebuddy-emash-test-acp-permission-roundtrip-and-auto-approve ()
  "Verify `session/request_permission' infers kind from _meta toolName and queues."
  (let* ((sent nil)
         (conn (codebuddy-emash-acp--make-conn
                :session-handlers (make-hash-table :test 'equal)
                :pending (make-hash-table :test 'equal)
                :initialized t
                :send-fn (lambda (line)
                           (push (json-parse-string line :object-type 'alist)
                                 sent))))
         (emash-composer--pending-interactions nil)
         (emash-permission-prompt-policy 'always-queue))
    (with-temp-buffer
      (codebuddy-emash-mode)
      (puthash "s-perm" (current-buffer) codebuddy-emash--chat-buffers)
      (setq-local emash-auto-approve-policy 'rules)
      ;; 1) Read tool without `kind' field, only `_meta.codebuddy.ai/toolName: "Read"'
      (codebuddy-emash-input-handle-permission
       conn 10
       (codebuddy-emash-test--ht
        "sessionId" "s-perm"
        "toolCall" (codebuddy-emash-test--ht
                    "toolCallId" "tc-read"
                    "rawInput" (codebuddy-emash-test--ht "file_path" "/tmp/a.el")
                    "_meta" (codebuddy-emash-test--ht "codebuddy.ai/toolName" "Read"))
        "options" (vector (codebuddy-emash-test--ht "optionId" "allow"
                                                    "kind" "allow_once"
                                                    "name" "Allow"))))
      (should (= (length sent) 1))
      (should (= (emash-composer-pending-count (current-buffer)) 0))
      ;; 2) Bash tool with dangerous rm -rf -> queued under `rules' and `all-safe'
      (setq-local emash-auto-approve-policy 'all-safe)
      (codebuddy-emash-input-handle-permission
       conn 11
       (codebuddy-emash-test--ht
        "sessionId" "s-perm"
        "toolCall" (codebuddy-emash-test--ht
                    "toolCallId" "tc-bash"
                    "rawInput" (codebuddy-emash-test--ht "command" "rm -rf /tmp/x")
                    "_meta" (codebuddy-emash-test--ht "codebuddy.ai/toolName" "Bash"))
        "options" (vector (codebuddy-emash-test--ht "optionId" "allow"
                                                    "kind" "allow_once"
                                                    "name" "Allow")
                          (codebuddy-emash-test--ht "optionId" "reject"
                                                    "kind" "reject_once"
                                                    "name" "Reject"))))
      (should (= (length sent) 1))
      (should (= (emash-composer-pending-count (current-buffer)) 1))
      ;; 3) Manual answer via `codebuddy-emash-answer-permission'
      (let ((emash-composer-permission-reader
             (lambda (prompt choices)
               (should (string-match-p "rm -rf /tmp/x" prompt))
               (should (member "Allow" choices))
               "Allow")))
        (codebuddy-emash-answer-permission))
      (should (= (length sent) 2))
      (should (equal (alist-get 'optionId
                                (alist-get 'outcome (alist-get 'result (car sent))))
                     "allow"))
      (should (= (emash-composer-pending-count (current-buffer)) 0))
      ;; 4) Queue another and drain via `emash-composer-toggle-auto-approve' to `all'
      (setq-local emash-auto-approve-policy nil)
      (codebuddy-emash-input-handle-permission
       conn 12
       (codebuddy-emash-test--ht
        "sessionId" "s-perm"
        "toolCall" (codebuddy-emash-test--ht
                    "toolCallId" "tc-bash-2"
                    "rawInput" (codebuddy-emash-test--ht "command" "echo ok")
                    "_meta" (codebuddy-emash-test--ht "codebuddy.ai/toolName" "Bash"))
        "options" (vector (codebuddy-emash-test--ht "optionId" "allow"
                                                    "kind" "allow_once"
                                                    "name" "Allow"))))
      (should (= (emash-composer-pending-count (current-buffer)) 1))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "all (auto-approve everything, unsafe)")))
        (emash-composer-toggle-auto-approve t))
      (should (eq emash-auto-approve-policy 'all))
      (should (= (length sent) 3))
      (should (= (emash-composer-pending-count (current-buffer)) 0))
      (remhash "s-perm" codebuddy-emash--chat-buffers))))

(ert-deftest codebuddy-emash-test-live-turn-tool-merging-diff-plan-and-usage ()
  "Verify CodeBuddy incremental tool merging, diff retention, plan, usage, and mode-line."
  (with-temp-buffer
    (codebuddy-emash-mode)
    (should (derived-mode-p 'emash-mode))
    (setq emash-transcript--busy t
          emash-transcript--last-user-text "edit foo"
          codebuddy-emash--turn-usage-by-msg (make-hash-table :test 'equal))
    (emash-transcript-user-message "edit foo")
    ;; User echo suppression
    (codebuddy-emash-render-handle-update
     (codebuddy-emash-test--ht
      "sessionUpdate" "user_message_chunk"
      "content" (codebuddy-emash-test--ht "text" "edit foo")))
    (should-not emash-transcript--last-user-text)
    ;; Thought chunk
    (codebuddy-emash-render-handle-update
     (codebuddy-emash-test--ht
      "sessionUpdate" "agent_thought_chunk"
      "content" (codebuddy-emash-test--ht "text" "Checking foo.el")))
    ;; Bash tool: 1) initial tool_call (kind "other", no name field)
    (codebuddy-emash-render-handle-update
     (codebuddy-emash-test--ht
      "sessionUpdate" "tool_call"
      "toolCallId" "tc-bash"
      "title" "Bash"
      "kind" "other"
      "status" "in_progress"
      "_meta" (codebuddy-emash-test--ht "codebuddy.ai/toolName" "Bash")))
    ;; 2) streaming JSON arg chunk in tool_call_update -> must NOT appear as output
    (codebuddy-emash-render-handle-update
     (codebuddy-emash-test--ht
      "sessionUpdate" "tool_call_update"
      "toolCallId" "tc-bash"
      "rawInput" (codebuddy-emash-test--ht "command" "echo hi")
      "content" (vector (codebuddy-emash-test--ht
                         "type" "content"
                         "content" (codebuddy-emash-test--ht
                                    "type" "text"
                                    "text" "{\"command\":\"echo hi\"}")))))
    ;; 3) pending tool_call with full title/kind
    (codebuddy-emash-render-handle-update
     (codebuddy-emash-test--ht
      "sessionUpdate" "tool_call"
      "toolCallId" "tc-bash"
      "title" "`echo hi`"
      "kind" "execute"
      "status" "pending"
      "rawInput" (codebuddy-emash-test--ht "command" "echo hi")
      "_meta" (codebuddy-emash-test--ht "codebuddy.ai/toolName" "Bash")))
    ;; 4) completed tool_call_update WITHOUT title/kind/rawInput -> preserves them!
    (codebuddy-emash-render-handle-update
     (codebuddy-emash-test--ht
      "sessionUpdate" "tool_call_update"
      "toolCallId" "tc-bash"
      "status" "completed"
      "rawOutput" (codebuddy-emash-test--ht "type" "text" "text" "Stdout: hi")
      "_meta" (codebuddy-emash-test--ht
               "codebuddy.ai/rawResponse" (codebuddy-emash-test--ht "exitCode" 0))))
    ;; Edit tool: pending has diff content, completed overwrites content with message -> diff preserved!
    (codebuddy-emash-render-handle-update
     (codebuddy-emash-test--ht
      "sessionUpdate" "tool_call"
      "toolCallId" "tc-edit"
      "title" "Edit `/tmp/foo.el`"
      "kind" "edit"
      "status" "pending"
      "locations" (vector (codebuddy-emash-test--ht "path" "/tmp/foo.el"))
      "rawInput" (codebuddy-emash-test--ht "file_path" "/tmp/foo.el"
                                           "old_string" "(defun old () nil)"
                                           "new_string" "(defun new () t)")
      "content" (vector (codebuddy-emash-test--ht "type" "diff"
                                                  "path" "/tmp/foo.el"
                                                  "oldText" "(defun old () nil)"
                                                  "newText" "(defun new () t)"))
      "_meta" (codebuddy-emash-test--ht "codebuddy.ai/toolName" "Edit")))
    (codebuddy-emash-render-handle-update
     (codebuddy-emash-test--ht
      "sessionUpdate" "tool_call_update"
      "toolCallId" "tc-edit"
      "status" "completed"
      "content" (vector (codebuddy-emash-test--ht
                         "type" "content"
                         "content" (codebuddy-emash-test--ht
                                    "type" "text"
                                    "text" "Successfully edited file: /tmp/foo.el")))
      "rawOutput" (codebuddy-emash-test--ht
                   "type" "text"
                   "text" "Successfully edited file: /tmp/foo.el")))
    ;; Plan update
    (codebuddy-emash-render-handle-update
     (codebuddy-emash-test--ht
      "sessionUpdate" "plan"
      "entries" (vector (codebuddy-emash-test--ht "content" "Step A" "status" "completed")
                        (codebuddy-emash-test--ht "content" "Step B" "status" "in_progress"))))
    ;; Assistant message + usage updates + config options
    (codebuddy-emash-render-handle-update
     (codebuddy-emash-test--ht
      "sessionUpdate" "agent_message_chunk"
      "content" (codebuddy-emash-test--ht "text" "Done editing **foo.el**.")))
    (codebuddy-emash-render-handle-update
     (codebuddy-emash-test--ht
      "sessionUpdate" "usage_update"
      "used" 50000 "size" 1000000
      "_meta" (codebuddy-emash-test--ht
               "codebuddy.ai/messageId" "m-1"
               "usage" (codebuddy-emash-test--ht
                        "total_tokens" 1200
                        "completion_tokens" 45))))
    (codebuddy-emash-render-handle-update
     (codebuddy-emash-test--ht
      "sessionUpdate" "config_option_update"
      "configOptions"
      (vector
       (codebuddy-emash-test--ht
        "id" "model" "type" "select" "currentValue" "hy4std"
        "options" (vector (codebuddy-emash-test--ht "value" "hy4std" "name" "Hy4")))
       (codebuddy-emash-test--ht "id" "thought_level" "type" "select" "currentValue" "high")
       (codebuddy-emash-test--ht "id" "mode" "type" "select" "currentValue" "acceptEdits")
       (codebuddy-emash-test--ht "id" "sandbox" "type" "select" "currentValue" "true")
       (codebuddy-emash-test--ht "id" "multitask" "type" "boolean" "currentValue" t))))
    (let ((turn-u (codebuddy-emash--sum-turn-usage)))
      (emash-transcript-finish-turn (car turn-u) (cdr turn-u) "end_turn" '("end_turn")))
    ;; Unfold Bash & Edit cards to verify preserved details
    (save-excursion
      (goto-char (point-min))
      (search-forward "`echo hi`")
      (beginning-of-line)
      (emash-ui-toggle-fold-at-point)
      (search-forward "Edit `/tmp/foo.el`")
      (beginning-of-line)
      (emash-ui-toggle-fold-at-point))
    (let ((text (buffer-substring-no-properties (point-min) (point-max)))
          (ml (emash-transcript-mode-line)))
      (should (string-match-p "Think  Checking foo\\.el" text))
      (should (string-match-p "\\$ echo hi" text))
      (should (string-match-p "Stdout: hi" text))
      (should-not (string-match-p "{\"command\":\"echo hi\"}" text))
      (should (string-match-p "\\+ (defun new () t)" text))
      (should (string-match-p "Plan (1/2)" text))
      (should (string-match-p "Done editing foo\\.el\\." text))
      (should (string-match-p "1200 tok (45 out)" text))
      (should (string-match-p "Hy4" ml))
      (should (string-match-p "high" ml))
      (should (string-match-p "acceptEdits" ml))
      (should (string-match-p "sandbox" ml))
      (should (string-match-p "multitask" ml))
      (should (string-match-p "5%" ml)))))

(ert-deftest codebuddy-emash-test-slash-command-capf ()
  "Verify `available_commands_update' feeds `emash-composer-capf' `/` completion."
  (with-temp-buffer
    (codebuddy-emash-mode)
    (codebuddy-emash-render-handle-update
     (codebuddy-emash-test--ht
      "sessionUpdate" "available_commands_update"
      "availableCommands"
      (vector (codebuddy-emash-test--ht
               "name" "compact"
               "description" "Compact context"
               "input" (codebuddy-emash-test--ht "hint" "[instructions]"))
              (codebuddy-emash-test--ht
               "name" "effort"
               "description" "Set reasoning effort"))))
    (goto-char (point-max))
    (insert "/co")
    (let* ((res (emash-composer-capf))
           (cands (nth 2 res))
           (ann (plist-get (nthcdr 3 res) :annotation-function)))
      (should res)
      (should (member "/compact" cands))
      (should (equal (try-completion "/co" cands) "/compact"))
      (should (string-match-p "Compact context" (funcall ann "/compact"))))))

(ert-deftest codebuddy-emash-test-disk-session-scan-and-jsonl-replay ()
  "Verify disk session scanner and JSONL fallback replay with turn trimming."
  (let* ((root (make-temp-file "cb-sessions-" t))
         (proj-dir (expand-file-name "tmp-proj" root))
         (sub-dir (expand-file-name "sess-1/subagents" proj-dir))
         (empty-file (expand-file-name "sess-empty.jsonl" proj-dir))
         (sess-file (expand-file-name "sess-1.jsonl" proj-dir))
         (sub-file (expand-file-name "agent-1.jsonl" sub-dir)))
    (unwind-protect
        (progn
          (make-directory sub-dir t)
          ;; Empty session (only session-meta) -> filtered when hide-empty=t
          (with-temp-file empty-file
            (insert "{\"type\":\"session-meta\",\"sessionId\":\"sess-empty\"}\n"))
          ;; Subagent transcript -> ignored
          (with-temp-file sub-file
            (insert "{\"type\":\"message\",\"role\":\"user\",\"content\":[{\"type\":\"input_text\",\"text\":\"sub\"}],\"cwd\":\"/tmp/proj\"}\n"))
          ;; Real multi-turn session with reasoning + function_call + function_call_result
          (with-temp-file sess-file
            (insert "{\"type\":\"session-meta\",\"sessionId\":\"sess-1\",\"timestamp\":1700000000000}\n")
            (insert "{\"type\":\"message\",\"role\":\"user\",\"cwd\":\"/tmp/proj\",\"content\":[{\"type\":\"input_text\",\"text\":\"turn one prompt\"}]}\n")
            (insert "{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"turn one reply\"}]}\n")
            (insert "{\"type\":\"message\",\"role\":\"user\",\"cwd\":\"/tmp/proj\",\"content\":[{\"type\":\"input_text\",\"text\":\"turn two prompt\"}]}\n")
            (insert "{\"type\":\"reasoning\",\"rawContent\":[{\"type\":\"reasoning_text\",\"text\":\"thinking two\"}]}\n")
            (insert "{\"type\":\"function_call\",\"callId\":\"call-1\",\"name\":\"Bash\",\"arguments\":\"{\\\"command\\\":\\\"ls\\\"}\"}\n")
            (insert "{\"type\":\"function_call_result\",\"callId\":\"call-1\",\"name\":\"Bash\",\"status\":\"completed\",\"output\":{\"type\":\"text\",\"text\":\"file.el\"}}\n")
            (insert "{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"turn two reply\"}]}\n")
            (insert "{\"type\":\"ai-title\",\"aiTitle\":\"List Project Files\"}\n"))
          (codebuddy-emash-session-clear-cache)
          (let ((codebuddy-emash-sessions-root root)
                (codebuddy-emash-session-hide-empty t))
            (let ((items (codebuddy-emash-session-list)))
              (should (= (length items) 1))
              (should (equal (emash-hash-get (car items) "sessionId") "sess-1"))
              (should (equal (emash-hash-get (car items) "cwd") "/tmp/proj"))
              (should (equal (emash-hash-get (car items) "title") "List Project Files")))
            ;; Test fallback replay via `codebuddy-emash--finish-session-load'
            (let ((emash-max-replay-turns 1)
                  (conn (codebuddy-emash-acp--make-conn
                         :session-handlers (make-hash-table :test 'equal)
                         :pending (make-hash-table :test 'equal)
                         :initialized t
                         :send-fn #'ignore)))
              (with-temp-buffer
                (codebuddy-emash-mode)
                (setq codebuddy-emash--session-id "sess-1"
                      codebuddy-emash--conn conn)
                (codebuddy-emash-render-begin-replay nil)
                (codebuddy-emash--finish-session-load
                 (current-buffer) conn "sess-1" t (codebuddy-emash-test--ht))
                (let ((txt (buffer-substring-no-properties (point-min) (point-max))))
                  (should (string-match-p "1 earlier turn hidden" txt))
                  (should-not (string-match-p "turn one prompt" txt))
                  (should (string-match-p "turn two prompt" txt))
                  (should (string-match-p "Think  thinking two" txt))
                  (should (string-match-p "`ls`" txt))
                  (should (string-match-p "turn two reply" txt))
                  (should (string-match-p "^codebuddy: List Project Files"
                                          (buffer-name))))))))
      (delete-directory root t))))

(ert-deftest codebuddy-emash-test-default-config-and-title-rename ()
  "Verify sequential default config application and `session_info_update' rename."
  (let* ((sent nil)
         (conn (codebuddy-emash-acp--make-conn
                :session-handlers (make-hash-table :test 'equal)
                :pending (make-hash-table :test 'equal)
                :initialized t))
         (codebuddy-emash-default-model "hy4std")
         (codebuddy-emash-default-effort "high")
         (codebuddy-emash-default-mode "acceptEdits"))
    (cl-letf (((symbol-function 'codebuddy-emash-acp-live-p) (lambda (_) t))
              ((symbol-function 'codebuddy-emash-acp-set-config-option)
               (lambda (_c _sid cid val cb &optional _type)
                 (push (cons cid val) sent)
                 (funcall cb t
                          (codebuddy-emash-test--ht
                           "configOptions"
                           (vector
                            (codebuddy-emash-test--ht
                             "id" "model" "currentValue" (if (equal cid "model") val "glm-5.0")
                             "options" (vector (codebuddy-emash-test--ht "value" "hy4std")))
                            (codebuddy-emash-test--ht
                             "id" "thought_level" "currentValue" (if (equal cid "thought_level") val "enabled")
                             "options" (vector (codebuddy-emash-test--ht "value" "high")))
                            (codebuddy-emash-test--ht
                             "id" "mode" "currentValue" (if (equal cid "mode") val "default")
                             "options" (vector (codebuddy-emash-test--ht "value" "acceptEdits")))))))))
      (with-temp-buffer
        (codebuddy-emash-mode)
        (setq codebuddy-emash--session-id "sid-abc123")
        (setq codebuddy-emash--config-options
              (vector
               (codebuddy-emash-test--ht
                "id" "model" "currentValue" "glm-5.0"
                "options" (vector (codebuddy-emash-test--ht "value" "hy4std")))
               (codebuddy-emash-test--ht
                "id" "thought_level" "currentValue" "enabled"
                "options" (vector (codebuddy-emash-test--ht "value" "high")))
               (codebuddy-emash-test--ht
                "id" "mode" "currentValue" "default"
                "options" (vector (codebuddy-emash-test--ht "value" "acceptEdits")))))
        (codebuddy-emash--apply-default-config (current-buffer) conn "sid-abc123")
        (should (equal (nreverse sent)
                       '(("model" . "hy4std")
                         ("thought_level" . "high")
                         ("mode" . "acceptEdits"))))
        (codebuddy-emash-render-handle-update
         (codebuddy-emash-test--ht "sessionUpdate" "session_info_update"
                                   "title" "Refactor ACP layer"))
        (should (string-match-p "^codebuddy: Refactor ACP layer" (buffer-name)))))))

(ert-deftest codebuddy-emash-test-session-list-render ()
  "Verify `codebuddy-emash-session-render' delegates cleanly to `emash-session-render'."
  (with-temp-buffer
    (emash-session-list-mode)
    (setq-local emash-session--cwd "/tmp/proj-a")
    (codebuddy-emash-session-render
     (vector
      (codebuddy-emash-test--ht "sessionId" "s1" "cwd" "/tmp/proj-a"
                                "title" "Session One" "updatedAt" 1700000000000)
      (codebuddy-emash-test--ht "sessionId" "s2" "cwd" "/tmp/proj-b"
                                "title" "Session Two" "updatedAt" "2026-12-08T09:00:00Z")))
    (let ((txt (buffer-substring-no-properties (point-min) (point-max))))
      (should (string-match-p "codebuddy-emash Sessions" txt))
      (should (string-match-p "Session One" txt))
      (should (string-match-p "Session Two" txt)))))

(ert-deftest codebuddy-emash-test-agent-workspace-write-roundtrip ()
  "Verify `codebuddy' delegation supports `workspace-write' roundtrip and cancel."
  (let* ((backend (alist-get 'codebuddy emash-agent--backends))
         (codebuddy-emash-acp--connections (make-hash-table :test 'eq))
         (codebuddy-emash--chat-buffers (make-hash-table :test 'equal))
         (emash-agent--tasks (make-hash-table :test 'equal))
         (emash-composer--pending-interactions nil)
         (emash-permission-prompt-policy 'always-queue)
         (emash-auto-approve-policy 'all)
         (codebuddy-emash-default-mode "bypassPermissions")
         (sent nil)
         (config-calls nil)
         (prompt-calls nil)
         (started 0)
         (conn nil)
         (job (make-emash-agent-task
               :id "task-cb-ww"
               :name "cb-writer"
               :role "cb-writer"
               :profile '(:backend codebuddy :access workspace-write :role "cb-writer")
               :cwd (file-name-as-directory (expand-file-name temporary-file-directory))
               :title "Write test"
               :round 1
               :last 1
               :status 'starting)))
    (should backend)
    (should (equal (plist-get backend :access-modes) '(read-only workspace-write)))
    (puthash (emash-agent-task-id job) job emash-agent--tasks)
    (emash-agent--save job 1 'starting)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (&rest _) "/tmp/codebuddy"))
              ((symbol-function 'codebuddy-emash-acp-start)
               (lambda (&rest args)
                 (cl-incf started)
                 (setq conn (codebuddy-emash-acp--make-conn
                             :cwd (plist-get args :cwd)
                             :permission-handler (plist-get args :permission-handler)
                             :elicitation-handler (plist-get args :elicitation-handler)
                             :session-handlers (make-hash-table :test 'equal)
                             :pending (make-hash-table :test 'equal)
                             :send-fn (lambda (line)
                                        (push (json-parse-string line :object-type 'alist)
                                              sent))))
                 conn))
              ((symbol-function 'codebuddy-emash-acp-initialize)
               (lambda (c cb)
                 (setf (codebuddy-emash-acp-conn-initialized c) t)
                 (funcall cb t c)))
              ((symbol-function 'codebuddy-emash-acp-session-new)
               (lambda (_c _cwd cb)
                 (funcall cb t
                          (codebuddy-emash-test--ht
                           "sessionId" "sid-cb-ww"
                           "configOptions"
                           (vector
                            (codebuddy-emash-test--ht
                             "id" "mode" "type" "select"
                             "currentValue" "bypassPermissions"
                             "options"
                             (vector
                              (codebuddy-emash-test--ht "value" "default")
                              (codebuddy-emash-test--ht "value" "auto")
                              (codebuddy-emash-test--ht "value" "bypassPermissions"))))))))
              ((symbol-function 'codebuddy-emash-acp-set-config-option)
               (lambda (_c _sid cid val cb &optional _type)
                 (push (cons cid val) config-calls)
                 (funcall cb t
                          (codebuddy-emash-test--ht
                           "configOptions"
                           (vector
                            (codebuddy-emash-test--ht
                             "id" "mode" "type" "select"
                             "currentValue" val
                             "options"
                             (vector
                              (codebuddy-emash-test--ht "value" "default")
                              (codebuddy-emash-test--ht "value" "auto")
                              (codebuddy-emash-test--ht "value" "bypassPermissions"))))))))
              ((symbol-function 'codebuddy-emash-acp-session-prompt)
               (lambda (_c sid text cb)
                 (push (list sid text cb) prompt-calls))))
      (unwind-protect
          (progn
            (let ((listed (plist-get (emash-agent-list) :backends)))
              (should (cl-some (lambda (b)
                                 (and (equal (plist-get b :backend) "codebuddy")
                                      (equal (plist-get b :access_modes)
                                             ["read-only" "workspace-write"])))
                               listed)))
            (codebuddy-emash-agent-start job 1 "Edit foo.el")
            (should (= started 1))
            (should (buffer-live-p (emash-agent-task-buffer job)))
            (with-current-buffer (emash-agent-task-buffer job)
              (should (eq emash-agent-current job))
              (should (local-variable-p 'emash-auto-approve-policy))
              (should-not emash-auto-approve-policy))
            (should (equal (nreverse config-calls) '(("mode" . "default"))))
            (should (eq (emash-agent-task-status job) 'running))
            (should (= (length prompt-calls) 1))
            ;; Permission queues even when global auto-approve policy is `all'
            (codebuddy-emash-input-handle-permission
             conn 101
             (codebuddy-emash-test--ht
              "sessionId" "sid-cb-ww"
              "toolCall" (codebuddy-emash-test--ht
                          "toolCallId" "tc-edit"
                          "title" "Edit foo.el"
                          "_meta" (codebuddy-emash-test--ht
                                   "codebuddy.ai/toolName" "Edit"))
              "options" (vector
                         (codebuddy-emash-test--ht "optionId" "allow"
                                                   "kind" "allow_once"
                                                   "name" "Allow")
                         (codebuddy-emash-test--ht "optionId" "reject"
                                                   "kind" "reject_once"
                                                   "name" "Reject"))))
            (should (eq (emash-agent-task-status job) 'waiting-user))
            (should (equal (plist-get (gethash 1 (emash-agent-task-history job)) :reason)
                           "permission"))
            (should (= (emash-composer-pending-count (emash-agent-task-buffer job)) 1))
            ;; Resolve via reader -> resumes `running'
            (with-current-buffer (emash-agent-task-buffer job)
              (let ((emash-composer-permission-reader (lambda (&rest _) "Allow")))
                (codebuddy-emash-answer-permission)))
            (should (equal (alist-get 'optionId
                                      (alist-get 'outcome (alist-get 'result (car sent))))
                           "allow"))
            (should (= (emash-composer-pending-count (emash-agent-task-buffer job)) 0))
            (should (eq (emash-agent-task-status job) 'running))
            ;; Second permission resolved via `:on-decision' (popup path) -> resumes `running'
            (codebuddy-emash-input-handle-permission
             conn 102
             (codebuddy-emash-test--ht
              "sessionId" "sid-cb-ww"
              "toolCall" (codebuddy-emash-test--ht
                          "toolCallId" "tc-edit-2"
                          "title" "Edit bar.el"
                          "_meta" (codebuddy-emash-test--ht
                                   "codebuddy.ai/toolName" "Edit"))
              "options" (vector
                         (codebuddy-emash-test--ht "optionId" "allow"
                                                   "kind" "allow_once"
                                                   "name" "Allow")
                         (codebuddy-emash-test--ht "optionId" "reject"
                                                   "kind" "reject_once"
                                                   "name" "Reject"))))
            (should (eq (emash-agent-task-status job) 'waiting-user))
            (let ((item (car emash-composer--pending-interactions)))
              (setq emash-composer--pending-interactions
                    (delq item emash-composer--pending-interactions))
              (funcall (plist-get item :on-decision) "reject"))
            (should (equal (alist-get 'optionId
                                      (alist-get 'outcome (alist-get 'result (car sent))))
                           "reject"))
            (should (eq (emash-agent-task-status job) 'running))
            ;; Third permission with empty options replies cancelled and resumes `running'
            (codebuddy-emash-input-handle-permission
             conn 103
             (codebuddy-emash-test--ht
              "sessionId" "sid-cb-ww"
              "toolCall" (codebuddy-emash-test--ht
                          "toolCallId" "tc-empty"
                          "title" "Empty options"
                          "_meta" (codebuddy-emash-test--ht
                                   "codebuddy.ai/toolName" "Edit"))
              "options" []))
            (should (eq (emash-agent-task-status job) 'waiting-user))
            (with-current-buffer (emash-agent-task-buffer job)
              (let ((emash-composer-permission-reader
                     (lambda (&rest _) (error "Reader must not be called"))))
                (codebuddy-emash-answer-permission)))
            (should (equal (alist-get 'outcome
                                      (alist-get 'outcome (alist-get 'result (car sent))))
                           "cancelled"))
            (should (= (emash-composer-pending-count (emash-agent-task-buffer job)) 0))
            (should (eq (emash-agent-task-status job) 'running))
            ;; Streaming chunks settle on `end_turn'
            (with-current-buffer (emash-agent-task-buffer job)
              (codebuddy-emash-render-handle-update
               (codebuddy-emash-test--ht
                "sessionUpdate" "agent_message_chunk"
                "content" (codebuddy-emash-test--ht "text" "hello ")))
              (codebuddy-emash-render-handle-update
               (codebuddy-emash-test--ht
                "sessionUpdate" "agent_message_chunk"
                "content" (codebuddy-emash-test--ht "text" "world"))))
            (funcall (nth 2 (car prompt-calls)) t
                     (codebuddy-emash-test--ht "stopReason" "end_turn"))
            (should (eq (emash-agent-task-status job) 'completed))
            (should (equal (emash-agent-task-result job) "hello world"))
            ;; Round 2 cancel
            (setf (emash-agent-task-round job) 2
                  (emash-agent-task-last job) 2
                  (emash-agent-task-status job) 'running)
            (emash-agent--save job 2 'running)
            (codebuddy-emash-agent-send job 2 "Second turn")
            (should (= (length prompt-calls) 2))
            (codebuddy-emash-agent-cancel job 2)
            (should (equal (alist-get 'method (car sent)) "session/cancel"))
            (funcall (nth 2 (car prompt-calls)) t
                     (codebuddy-emash-test--ht "stopReason" "cancelled"))
            (should (eq (emash-agent-task-status job) 'cancelled)))
        (when (buffer-live-p (emash-agent-task-buffer job))
          (kill-buffer (emash-agent-task-buffer job)))))))

(ert-deftest codebuddy-emash-test-agent-readonly-and-elicitation ()
  "Verify `read-only' mode fallback, fail-closed, tool gating, and elicitation decline."
  (let* ((codebuddy-emash-acp--connections (make-hash-table :test 'eq))
         (codebuddy-emash--chat-buffers (make-hash-table :test 'equal))
         (emash-agent--tasks (make-hash-table :test 'equal))
         (emash-composer--pending-interactions nil)
         (emash-permission-prompt-policy 'always-queue))
    ;; Helper to start a read-only job with supplied mode options
    (cl-flet ((run-ro-start
               (id sid cur-mode mode-vals)
               (let ((sent nil)
                     (config-calls nil)
                     (prompt-calls nil)
                     (conn nil)
                     (job (make-emash-agent-task
                           :id id :name "cb-ro" :role "cb-ro"
                           :profile '(:backend codebuddy :access read-only :role "cb-ro")
                           :cwd (file-name-as-directory
                                 (expand-file-name temporary-file-directory))
                           :title "Review" :round 1 :last 1 :status 'starting)))
                 (puthash id job emash-agent--tasks)
                 (emash-agent--save job 1 'starting)
                 (cl-letf (((symbol-function 'codebuddy-emash-acp-start)
                            (lambda (&rest args)
                              (setq conn (codebuddy-emash-acp--make-conn
                                          :cwd (plist-get args :cwd)
                                          :permission-handler (plist-get args :permission-handler)
                                          :elicitation-handler (plist-get args :elicitation-handler)
                                          :session-handlers (make-hash-table :test 'equal)
                                          :pending (make-hash-table :test 'equal)
                                          :send-fn (lambda (line)
                                                     (push (json-parse-string line :object-type 'alist)
                                                           sent))))
                              conn))
                           ((symbol-function 'codebuddy-emash-acp-initialize)
                            (lambda (c cb)
                              (setf (codebuddy-emash-acp-conn-initialized c) t)
                              (funcall cb t c)))
                           ((symbol-function 'codebuddy-emash-acp-session-new)
                            (lambda (_c _cwd cb)
                              (funcall cb t
                                       (codebuddy-emash-test--ht
                                        "sessionId" sid
                                        "configOptions"
                                        (vector
                                         (codebuddy-emash-test--ht
                                          "id" "mode" "type" "select"
                                          "currentValue" cur-mode
                                          "options"
                                          (vconcat
                                           (mapcar (lambda (v)
                                                     (codebuddy-emash-test--ht "value" v))
                                                   mode-vals))))))))
                           ((symbol-function 'codebuddy-emash-acp-set-config-option)
                            (lambda (_c _sid cid val cb &optional _type)
                              (push (cons cid val) config-calls)
                              (funcall cb t
                                       (codebuddy-emash-test--ht
                                        "configOptions"
                                        (vector
                                         (codebuddy-emash-test--ht
                                          "id" "mode" "type" "select"
                                          "currentValue" val
                                          "options"
                                          (vconcat
                                           (mapcar (lambda (v)
                                                     (codebuddy-emash-test--ht "value" v))
                                                   mode-vals))))))))
                           ((symbol-function 'codebuddy-emash-acp-session-prompt)
                            (lambda (_c _sid text cb)
                              (push (cons text cb) prompt-calls))))
                   (codebuddy-emash-agent-start job 1 "Inspect repo"))
                 (list :job job :conn conn :sent (lambda () sent)
                       :configs (nreverse config-calls) :prompts prompt-calls))))
      ;; 1) Prefers "plan" over "default"
      (let* ((r1 (run-ro-start "ro-1" "sid-ro-1" "bypassPermissions"
                               '("plan" "default" "bypassPermissions")))
             (job1 (plist-get r1 :job))
             (conn1 (plist-get r1 :conn)))
        (unwind-protect
            (progn
              (should (equal (plist-get r1 :configs) '(("mode" . "plan"))))
              (should (eq (emash-agent-task-status job1) 'running))
              ;; Safe read-only tools auto-allow without queuing
              (codebuddy-emash-input-handle-permission
               conn1 201
               (codebuddy-emash-test--ht
                "sessionId" "sid-ro-1"
                "toolCall" (codebuddy-emash-test--ht
                            "toolCallId" "tc-read"
                            "_meta" (codebuddy-emash-test--ht
                                     "codebuddy.ai/toolName" "Read"))
                "options" (vector
                           (codebuddy-emash-test--ht "optionId" "allow"
                                                     "kind" "allow_once"
                                                     "name" "Allow")
                           (codebuddy-emash-test--ht "optionId" "reject"
                                                     "kind" "reject_once"
                                                     "name" "Reject"))))
              (should (equal (alist-get 'optionId
                                        (alist-get 'outcome
                                                   (alist-get 'result
                                                              (car (funcall (plist-get r1 :sent))))))
                             "allow"))
              (should (= (emash-composer-pending-count (emash-agent-task-buffer job1)) 0))
              (should (eq (emash-agent-task-status job1) 'running))
              ;; Non-read-only tool auto-rejected without queuing
              (codebuddy-emash-input-handle-permission
               conn1 202
               (codebuddy-emash-test--ht
                "sessionId" "sid-ro-1"
                "toolCall" (codebuddy-emash-test--ht
                            "toolCallId" "tc-edit"
                            "_meta" (codebuddy-emash-test--ht
                                     "codebuddy.ai/toolName" "Edit"))
                "options" (vector
                           (codebuddy-emash-test--ht "optionId" "allow"
                                                     "kind" "allow_once"
                                                     "name" "Allow")
                           (codebuddy-emash-test--ht "optionId" "reject"
                                                     "kind" "reject_once"
                                                     "name" "Reject"))))
              (should (equal (alist-get 'optionId
                                        (alist-get 'outcome
                                                   (alist-get 'result
                                                              (car (funcall (plist-get r1 :sent))))))
                             "reject"))
              (should (= (emash-composer-pending-count (emash-agent-task-buffer job1)) 0))
              (should (eq (emash-agent-task-status job1) 'running))
              ;; Non-read-only tool without reject option cancels cleanly
              (codebuddy-emash-input-handle-permission
               conn1 203
               (codebuddy-emash-test--ht
                "sessionId" "sid-ro-1"
                "toolCall" (codebuddy-emash-test--ht
                            "toolCallId" "tc-bash"
                            "rawInput" (codebuddy-emash-test--ht "command" "rm -rf /tmp/x")
                            "_meta" (codebuddy-emash-test--ht
                                     "codebuddy.ai/toolName" "Bash"))
                "options" (vector
                           (codebuddy-emash-test--ht "optionId" "allow"
                                                     "kind" "allow_once"
                                                     "name" "Allow"))))
              (should (equal (alist-get 'outcome
                                        (alist-get 'outcome
                                                   (alist-get 'result
                                                              (car (funcall (plist-get r1 :sent))))))
                             "cancelled"))
              (should (= (emash-composer-pending-count (emash-agent-task-buffer job1)) 0))
              ;; Relaxed user auto-approve lists must NOT weaken `read-only' gating
              (let ((emash-auto-approve-safe-tools
                     '("read" "grep" "glob" "search" "edit" "execute" "other"))
                    (emash-auto-approve-safe-command-prefixes
                     '("ls" "git status" "echo" "rm")))
                ;; Shell command `ls' must still be rejected
                (codebuddy-emash-input-handle-permission
                 conn1 204
                 (codebuddy-emash-test--ht
                  "sessionId" "sid-ro-1"
                  "toolCall" (codebuddy-emash-test--ht
                              "toolCallId" "tc-bash-ls"
                              "rawInput" (codebuddy-emash-test--ht "command" "ls")
                              "_meta" (codebuddy-emash-test--ht
                                       "codebuddy.ai/toolName" "Bash"))
                  "options" (vector
                             (codebuddy-emash-test--ht "optionId" "allow"
                                                       "kind" "allow_once"
                                                       "name" "Allow")
                             (codebuddy-emash-test--ht "optionId" "reject"
                                                       "kind" "reject_once"
                                                       "name" "Reject"))))
                (should (equal (alist-get 'optionId
                                          (alist-get 'outcome
                                                     (alist-get 'result
                                                                (car (funcall (plist-get r1 :sent))))))
                               "reject"))
                ;; Edit tool must still be rejected
                (codebuddy-emash-input-handle-permission
                 conn1 205
                 (codebuddy-emash-test--ht
                  "sessionId" "sid-ro-1"
                  "toolCall" (codebuddy-emash-test--ht
                              "toolCallId" "tc-edit-relaxed"
                              "_meta" (codebuddy-emash-test--ht
                                       "codebuddy.ai/toolName" "Edit"))
                  "options" (vector
                             (codebuddy-emash-test--ht "optionId" "allow"
                                                       "kind" "allow_once"
                                                       "name" "Allow")
                             (codebuddy-emash-test--ht "optionId" "reject"
                                                       "kind" "reject_once"
                                                       "name" "Reject"))))
                (should (equal (alist-get 'optionId
                                          (alist-get 'outcome
                                                     (alist-get 'result
                                                                (car (funcall (plist-get r1 :sent))))))
                               "reject"))
                ;; Unknown/custom tool must still be rejected
                (codebuddy-emash-input-handle-permission
                 conn1 206
                 (codebuddy-emash-test--ht
                  "sessionId" "sid-ro-1"
                  "toolCall" (codebuddy-emash-test--ht
                              "toolCallId" "tc-custom"
                              "_meta" (codebuddy-emash-test--ht
                                       "codebuddy.ai/toolName" "CustomWrite"))
                  "options" (vector
                             (codebuddy-emash-test--ht "optionId" "allow"
                                                       "kind" "allow_once"
                                                       "name" "Allow")
                             (codebuddy-emash-test--ht "optionId" "reject"
                                                       "kind" "reject_once"
                                                       "name" "Reject"))))
                (should (equal (alist-get 'optionId
                                          (alist-get 'outcome
                                                     (alist-get 'result
                                                                (car (funcall (plist-get r1 :sent))))))
                               "reject"))
                (should (= (emash-composer-pending-count (emash-agent-task-buffer job1)) 0))
                (should (eq (emash-agent-task-status job1) 'running)))
              ;; Elicitation auto-declines without queuing or blocking
              (codebuddy-emash-input-handle-elicitation
               conn1 301
               (codebuddy-emash-test--ht
                "sessionId" "sid-ro-1"
                "message" "Need confirmation"))
              (should (equal (alist-get 'outcome
                                        (alist-get 'outcome
                                                   (alist-get 'result
                                                              (car (funcall (plist-get r1 :sent))))))
                             "decline"))
              (should (= (emash-composer-pending-count (emash-agent-task-buffer job1)) 0))
              (should (eq (emash-agent-task-status job1) 'running)))
          (when (buffer-live-p (emash-agent-task-buffer job1))
            (kill-buffer (emash-agent-task-buffer job1)))))
      ;; 2) Falls back to "default" when "plan" is absent
      (let* ((r2 (run-ro-start "ro-2" "sid-ro-2" "auto" '("default" "auto")))
             (job2 (plist-get r2 :job)))
        (unwind-protect
            (progn
              (should (equal (plist-get r2 :configs) '(("mode" . "default"))))
              (should (eq (emash-agent-task-status job2) 'running)))
          (when (buffer-live-p (emash-agent-task-buffer job2))
            (kill-buffer (emash-agent-task-buffer job2)))))
      ;; 3) Fail-closed with `unsupported_access' when unable to leave silent-allow mode
      (let* ((r3 (run-ro-start "ro-3" "sid-ro-3" "bypassPermissions"
                               '("auto" "accept-edits" "dontAsk" "bypassPermissions")))
             (job3 (plist-get r3 :job))
             (conn3 (plist-get r3 :conn)))
        (unwind-protect
            (progn
              (should (eq (emash-agent-task-status job3) 'failed))
              (should (equal (plist-get (gethash 1 (emash-agent-task-history job3)) :error)
                             "unsupported_access"))
              (should (codebuddy-emash-acp-conn-closed conn3))
              (should-not (plist-get r3 :prompts)))
          (when (buffer-live-p (emash-agent-task-buffer job3))
            (kill-buffer (emash-agent-task-buffer job3))))))))

(ert-deftest codebuddy-emash-test-agent-inactive-permission-cancelled ()
  "Late permissions on inactive/cancelled delegated rounds reply cancelled."
  (let* ((codebuddy-emash-acp--connections (make-hash-table :test 'eq))
         (codebuddy-emash--chat-buffers (make-hash-table :test 'equal))
         (emash-agent--tasks (make-hash-table :test 'equal))
         (emash-composer--pending-interactions nil)
         (emash-permission-prompt-policy 'always-queue))
    (cl-flet ((make-case (id sid access status round buf-round)
                (let* ((sent nil)
                       (conn (codebuddy-emash-acp--make-conn
                              :cwd temporary-file-directory
                              :session-handlers (make-hash-table :test 'equal)
                              :pending (make-hash-table :test 'equal)
                              :send-fn (lambda (line)
                                         (push (json-parse-string line :object-type 'alist)
                                               sent))))
                       (job (make-emash-agent-task
                             :id id :name "cb-late" :role "cb-late"
                             :profile (list :backend 'codebuddy :access access :role "cb-late")
                             :cwd (file-name-as-directory
                                   (expand-file-name temporary-file-directory))
                             :title "Late" :round round :last round :status status))
                       (buf (generate-new-buffer (format " *cb-%s*" id))))
                  (puthash id job emash-agent--tasks)
                  (emash-agent--save job round status)
                  (with-current-buffer buf
                    (codebuddy-emash-mode)
                    (emash-agent-bind job)
                    (setq codebuddy-emash--conn conn
                          codebuddy-emash--session-id sid
                          codebuddy-emash--agent-round buf-round))
                  (puthash sid buf codebuddy-emash--chat-buffers)
                  (list :job job :conn conn :buf buf :sent (lambda () sent)))))
      (let ((c1 (make-case "late-ww" "sid-late-ww" 'workspace-write 'cancelled 1 1))
            (c2 (make-case "late-ro" "sid-late-ro" 'read-only 'cancelled 1 1))
            (c3 (make-case "late-nil-round" "sid-late-nil" 'workspace-write 'running 1 nil)))
        (unwind-protect
            (progn
              ;; Cancelled workspace-write job receiving late Edit permission
              (codebuddy-emash-input-handle-permission
               (plist-get c1 :conn) 501
               (codebuddy-emash-test--ht
                "sessionId" "sid-late-ww"
                "toolCall" (codebuddy-emash-test--ht
                            "toolCallId" "tc-late-edit"
                            "_meta" (codebuddy-emash-test--ht
                                     "codebuddy.ai/toolName" "Edit"))
                "options" (vector (codebuddy-emash-test--ht
                                   "optionId" "allow" "kind" "allow_once" "name" "Allow"))))
              (should (equal (alist-get 'outcome
                                        (alist-get 'outcome
                                                   (alist-get 'result
                                                              (car (funcall (plist-get c1 :sent))))))
                             "cancelled"))
              (should (= (emash-composer-pending-count (plist-get c1 :buf)) 0))
              (should (eq (emash-agent-task-status (plist-get c1 :job)) 'cancelled))
              ;; Cancelled read-only job receiving late Read permission must reply cancelled
              (codebuddy-emash-input-handle-permission
               (plist-get c2 :conn) 502
               (codebuddy-emash-test--ht
                "sessionId" "sid-late-ro"
                "toolCall" (codebuddy-emash-test--ht
                            "toolCallId" "tc-late-read"
                            "_meta" (codebuddy-emash-test--ht
                                     "codebuddy.ai/toolName" "Read"))
                "options" (vector (codebuddy-emash-test--ht
                                   "optionId" "allow" "kind" "allow_once" "name" "Allow"))))
              (should (equal (alist-get 'outcome
                                        (alist-get 'outcome
                                                   (alist-get 'result
                                                              (car (funcall (plist-get c2 :sent))))))
                             "cancelled"))
              (should (= (emash-composer-pending-count (plist-get c2 :buf)) 0))
              ;; Delegated job with nil round must reply cancelled without queuing
              (codebuddy-emash-input-handle-permission
               (plist-get c3 :conn) 503
               (codebuddy-emash-test--ht
                "sessionId" "sid-late-nil"
                "toolCall" (codebuddy-emash-test--ht
                            "toolCallId" "tc-nil-round"
                            "_meta" (codebuddy-emash-test--ht
                                     "codebuddy.ai/toolName" "Edit"))
                "options" (vector (codebuddy-emash-test--ht
                                   "optionId" "allow" "kind" "allow_once" "name" "Allow"))))
              (should (equal (alist-get 'outcome
                                        (alist-get 'outcome
                                                   (alist-get 'result
                                                              (car (funcall (plist-get c3 :sent))))))
                             "cancelled"))
              (should (= (emash-composer-pending-count (plist-get c3 :buf)) 0)))
          (dolist (c (list c1 c2 c3))
            (when (buffer-live-p (plist-get c :buf))
              (kill-buffer (plist-get c :buf)))))))))

(ert-deftest codebuddy-emash-test-agent-workspace-write-fails-closed-on-silent-mode ()
  "Verify `workspace-write' fails closed when unable to leave silent-allow mode."
  (let* ((codebuddy-emash-acp--connections (make-hash-table :test 'eq))
         (codebuddy-emash--chat-buffers (make-hash-table :test 'equal))
         (emash-agent--tasks (make-hash-table :test 'equal))
         (emash-composer--pending-interactions nil)
         (codebuddy-emash-default-model nil)
         (codebuddy-emash-default-effort nil))
    (cl-flet ((run-ww-start (id sid cur-mode mode-vals set-return-mode)
                (let ((prompt-calls nil)
                      (conn nil)
                      (job (make-emash-agent-task
                            :id id :name "cb-ww-silent" :role "cb-ww-silent"
                            :profile '(:backend codebuddy :access workspace-write :role "cb-ww-silent")
                            :cwd (file-name-as-directory
                                  (expand-file-name temporary-file-directory))
                            :title "WW silent" :round 1 :last 1 :status 'starting)))
                  (puthash id job emash-agent--tasks)
                  (emash-agent--save job 1 'starting)
                  (cl-letf (((symbol-function 'codebuddy-emash-acp-start)
                             (lambda (&rest args)
                               (setq conn (codebuddy-emash-acp--make-conn
                                           :cwd (plist-get args :cwd)
                                           :permission-handler (plist-get args :permission-handler)
                                           :elicitation-handler (plist-get args :elicitation-handler)
                                           :session-handlers (make-hash-table :test 'equal)
                                           :pending (make-hash-table :test 'equal)
                                           :send-fn #'ignore))
                               conn))
                            ((symbol-function 'codebuddy-emash-acp-initialize)
                             (lambda (c cb)
                               (setf (codebuddy-emash-acp-conn-initialized c) t)
                               (funcall cb t c)))
                            ((symbol-function 'codebuddy-emash-acp-session-new)
                             (lambda (_c _cwd cb)
                               (funcall cb t
                                        (codebuddy-emash-test--ht
                                         "sessionId" sid
                                         "configOptions"
                                         (vector
                                          (codebuddy-emash-test--ht
                                           "id" "mode" "type" "select"
                                           "currentValue" cur-mode
                                           "options"
                                           (vconcat
                                            (mapcar (lambda (v)
                                                      (codebuddy-emash-test--ht "value" v))
                                                    mode-vals))))))))
                            ((symbol-function 'codebuddy-emash-acp-set-config-option)
                             (lambda (_c _sid _cid _val cb &optional _type)
                               (funcall cb t
                                        (codebuddy-emash-test--ht
                                         "configOptions"
                                         (vector
                                          (codebuddy-emash-test--ht
                                           "id" "mode" "type" "select"
                                           "currentValue" set-return-mode
                                           "options"
                                           (vconcat
                                            (mapcar (lambda (v)
                                                      (codebuddy-emash-test--ht "value" v))
                                                    mode-vals))))))))
                            ((symbol-function 'codebuddy-emash-acp-session-prompt)
                             (lambda (_c _sid text cb)
                               (push (cons text cb) prompt-calls))))
                    (codebuddy-emash-agent-start job 1 "Edit repo"))
                  (list :job job :conn conn :prompts prompt-calls))))
      (dolist (spec '(("ww-no-default" "sid-ww-no-def" "bypassPermissions"
                       ("auto" "bypassPermissions") "bypassPermissions")
                      ("ww-stuck-silent" "sid-ww-stuck" "auto"
                       ("auto" "default") "auto")))
        (let* ((r (apply #'run-ww-start spec))
               (job (plist-get r :job))
               (conn (plist-get r :conn)))
          (unwind-protect
              (progn
                (should (eq (emash-agent-task-status job) 'failed))
                (should (equal (plist-get (gethash 1 (emash-agent-task-history job)) :error)
                               "unsupported_access"))
                (should (codebuddy-emash-acp-conn-closed conn))
                (should-not (plist-get r :prompts)))
            (when (buffer-live-p (emash-agent-task-buffer job))
              (kill-buffer (emash-agent-task-buffer job)))))))))

(provide 'codebuddy-emash-test)
;;; codebuddy-emash-test.el ends here
