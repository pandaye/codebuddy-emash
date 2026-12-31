;;; codebuddy-emash.el --- TUI-first CodeBuddy CLI ACP client on emash-core -*- lexical-binding: t; -*-

;; Author: codebuddy-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1") (emash-core "0.1.0"))
;; Keywords: tools, ai, acp
;; URL: https://github.com/pandaye/codebuddy-emash

;;; Commentary:
;; Thin ACP client for Tencent CodeBuddy CLI (`codebuddy --acp') built on
;; `emash-core'.  Shared UI, Markdown, streaming transcript, composer, and
;; session-list views come from `emash-core'; this package owns the ACP
;; transport (`codebuddy-emash-acp'), disk session scanner and JSONL replay
;; (`codebuddy-emash-session'), event/tool mapping, and permission/elicitation
;; prompts.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emash-core)
(require 'codebuddy-emash-acp)
(require 'codebuddy-emash-session)

(defcustom codebuddy-emash-default-model nil
  "Default model ID (`configId: \"model\"') applied when opening a session.
When nil, keeps the server/account default model."
  :type '(choice (const :tag "Server default" nil)
                 (string :tag "Model ID (e.g. hy4std, glm-5.4)"))
  :group 'emash)

(defcustom codebuddy-emash-default-effort nil
  "Default thinking level (`configId: \"thought_level\"') when opening a session.
When nil, keeps the server default."
  :type '(choice (const :tag "Server default" nil)
                 (string :tag "Level (disabled/minimal/low/medium/high/xhigh/max/enabled)"))
  :group 'emash)

(defcustom codebuddy-emash-default-mode nil
  "Default permission mode (`configId: \"mode\"') when opening a session.
When nil, keeps the server default."
  :type '(choice (const :tag "Server default" nil)
                 (string :tag "Mode (default/acceptEdits/plan/auto/dontAsk/bypassPermissions)"))
  :group 'emash)

(defconst codebuddy-emash-session-buffer-name "*codebuddy-emash-sessions*"
  "Name of the codebuddy-emash session list buffer.")

(defvar codebuddy-emash--chat-buffers (make-hash-table :test 'equal)
  "Map from ACP session ID to live chat buffer.")

;;; Buffer-local ACP state

(defvar-local codebuddy-emash--conn nil
  "ACP connection bound to this chat buffer.")

(defvar-local codebuddy-emash--session-id nil
  "ACP session ID bound to this chat buffer.")

(defvar-local codebuddy-emash--replay-events nil
  "Reversed list of buffered transcript updates during `session/load'.")

(defvar-local codebuddy-emash--replay-limit nil
  "Effective turn limit for current `session/load' replay (nil = all).")

(defvar-local codebuddy-emash--config-options nil
  "Vector/list of latest ACP `configOptions' hash-tables.")

(defvar-local codebuddy-emash--model-fallback nil
  "Fallback model label from `models.currentModelId'.")

(defvar-local codebuddy-emash--mode-fallback nil
  "Fallback mode label from `modes.currentModeId'.")

(defvar-local codebuddy-emash--available-commands nil
  "Vector/list of latest ACP `availableCommands' hash-tables.")

(defvar-local codebuddy-emash--turn-usage-by-msg nil
  "Hash-table mapping messageId to (TOTAL . OUTPUT) tokens in active turn.")

(defvar-local codebuddy-emash--agent-round nil
  "Active Emash delegation round number in this chat buffer, or nil.")

(defvar-local codebuddy-emash--agent-answer ""
  "Accumulated assistant message text for the active delegated round.")

(defconst codebuddy-emash--silent-allow-modes
  '("auto" "acceptEdits" "accept-edits" "bypassPermissions" "dontAsk")
  "ACP permission mode values that silently approve edits or commands.")

(defconst codebuddy-emash--readonly-safe-tools
  '("read" "grep" "glob" "search")
  "Built-in read-only tool names/kinds allowed in `read-only' delegation.")

;;; Major mode

(defvar codebuddy-emash-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-o") #'codebuddy-emash-select-config)
    map)
  "Keymap for `codebuddy-emash-mode' (inherits from `emash-mode-map').")

(defun codebuddy-emash--reset-state ()
  "Reset ACP-local replay and turn-usage state during transcript reset."
  (setq codebuddy-emash--replay-events nil
        codebuddy-emash--replay-limit nil
        codebuddy-emash--turn-usage-by-msg (make-hash-table :test 'equal)))

(defun codebuddy-emash--on-kill-buffer ()
  "Stop the ACP connection owned by the killed chat buffer."
  (when (eq (gethash codebuddy-emash--session-id codebuddy-emash--chat-buffers)
            (current-buffer))
    (remhash codebuddy-emash--session-id codebuddy-emash--chat-buffers))
  (when codebuddy-emash--conn
    (codebuddy-emash-acp-stop codebuddy-emash--conn)))

(defun codebuddy-emash--buffer-name (session-id &optional title)
  "Compute a readable buffer name for SESSION-ID and optional TITLE."
  (format "codebuddy: %s" (emash-chat-short-title session-id title)))

(defun codebuddy-emash--update-buffer-title (title)
  "Rename the current chat buffer to reflect updated session TITLE."
  (let ((trimmed (and (stringp title) (string-trim title))))
    (when (and trimmed (not (string-empty-p trimmed)))
      (let ((target (codebuddy-emash--buffer-name
                     (or codebuddy-emash--session-id "session") trimmed)))
        (unless (equal (buffer-name) target)
          (rename-buffer target t))))))

(defun codebuddy-emash--non-null (val)
  "Return VAL unless VAL is nil or JSON `:null'."
  (unless (or (null val) (eq val :null))
    val))

(defun codebuddy-emash--config-current (config-id &optional prefer-name)
  "Return the current value (or display name when PREFER-NAME) for CONFIG-ID."
  (let ((found nil))
    (when codebuddy-emash--config-options
      (seq-doseq (opt codebuddy-emash--config-options)
        (when (equal (emash-hash-get opt "id") config-id)
          (let ((cur (codebuddy-emash--non-null
                      (emash-hash-get opt "currentValue")))
                (options (emash-hash-get opt "options")))
            (setq found cur)
            (when (and prefer-name cur (sequencep options))
              (seq-doseq (item options)
                (when (equal (emash-hash-get item "value") cur)
                  (when-let* ((name (codebuddy-emash--non-null
                                     (emash-hash-get item "name"))))
                    (setq found name)))))))))
    found))

(defun codebuddy-emash--mode-line-items ()
  "Return mode-line item list for `codebuddy-emash-mode'."
  (let* ((model-raw (or (codebuddy-emash--config-current "model" t)
                        codebuddy-emash--model-fallback
                        "codebuddy"))
         (model (propertize model-raw 'face 'emash-prompt-face))
         (effort-raw (codebuddy-emash--config-current "thought_level"))
         (effort (pcase effort-raw
                   ("disabled" "think:off")
                   ("enabled" nil)
                   ((pred stringp) effort-raw)
                   (_ nil)))
         (mode (or (codebuddy-emash--config-current "mode")
                   codebuddy-emash--mode-fallback))
         (sandbox (when (equal (codebuddy-emash--config-current "sandbox") "true")
                    "sandbox"))
         (multitask (when (eq (codebuddy-emash--config-current "multitask") t)
                      "multitask")))
    (delq nil (list model effort mode sandbox multitask))))

(defun codebuddy-emash--command-alist ()
  "Return `/` command completion alist from ACP `availableCommands'."
  (let ((alist nil))
    (when codebuddy-emash--available-commands
      (seq-doseq (cmd codebuddy-emash--available-commands)
        (let* ((name (codebuddy-emash--non-null (emash-hash-get cmd "name")))
               (desc (codebuddy-emash--non-null (emash-hash-get cmd "description")))
               (input (codebuddy-emash--non-null (emash-hash-get cmd "input")))
               (hint (and input (codebuddy-emash--non-null
                                 (emash-hash-get input "hint"))))
               (ann (cond
                     ((and (stringp hint) (not (string-empty-p hint))
                           (stringp desc) (not (string-empty-p desc)))
                      (format "%s — %s" hint desc))
                     ((and (stringp desc) (not (string-empty-p desc))) desc)
                     ((stringp hint) hint)
                     (t ""))))
          (when (stringp name)
            (push (cons (concat "/" name) ann) alist)))))
    (nreverse alist)))

(define-derived-mode codebuddy-emash-mode emash-mode "CodeBuddy"
  "Major mode for interacting with CodeBuddy CLI (`codebuddy --acp')."
  (setq-local emash-transcript-title-fn #'codebuddy-emash--update-buffer-title
              emash-transcript-mode-line-fn #'codebuddy-emash--mode-line-items
              emash-composer-command-alist-fn #'codebuddy-emash--command-alist
              emash-chat--send-fn #'codebuddy-emash-send-or-cancel
              emash-chat--cancel-fn #'codebuddy-emash-cancel
              emash-chat--select-model-fn #'codebuddy-emash-select-model
              emash-chat--select-effort-fn #'codebuddy-emash-select-effort
              emash-chat--select-mode-fn #'codebuddy-emash-select-mode
              emash-chat--sessions-fn #'codebuddy-emash
              emash-chat--reload-fn #'codebuddy-emash-reload-session
              emash-chat--kill-fn #'codebuddy-emash--on-kill-buffer)
  (add-hook 'emash-transcript-reset-hook #'codebuddy-emash--reset-state nil t))

;;; Tool rendering (`tool_call' / `tool_call_update')

(defun codebuddy-emash--copy-hash (ht)
  "Return a shallow copy of hash-table HT, or a fresh empty hash-table."
  (let ((copy (make-hash-table :test 'equal)))
    (when (hash-table-p ht)
      (maphash (lambda (k v) (puthash k v copy)) ht))
    copy))

(defun codebuddy-emash--merge-meta (prev-meta inc-meta)
  "Merge INC-META onto PREV-META hash-table without mutating inputs."
  (let ((merged (codebuddy-emash--copy-hash prev-meta)))
    (when (hash-table-p inc-meta)
      (maphash (lambda (k v) (puthash k v merged)) inc-meta))
    (unless (zerop (hash-table-count merged))
      merged)))

(defun codebuddy-emash--streaming-arg-chunk-p (upd)
  "Return non-nil when UPD is an incremental JSON-argument chunk.
CodeBuddy emits `tool_call_update' notifications with raw JSON argument
fragments in `content' before `toolArgumentsComplete' is true; those must not
be rendered as tool output."
  (and (equal (emash-hash-get upd "sessionUpdate") "tool_call_update")
       (null (codebuddy-emash--non-null (emash-hash-get upd "status")))
       (null (codebuddy-emash--non-null (emash-hash-get upd "rawOutput")))))

(defun codebuddy-emash--content-has-diff-p (content)
  "Return non-nil if ACP tool CONTENT sequence contains any `diff' block."
  (and (sequencep content)
       (cl-some (lambda (item)
                  (equal (emash-hash-get item "type") "diff"))
                content)))

(defun codebuddy-emash--merge-tool-update (prev upd)
  "Merge incremental ACP tool update UPD onto cached hash-table PREV."
  (let* ((merged (codebuddy-emash--copy-hash prev))
         (meta (codebuddy-emash--merge-meta
                (emash-hash-get prev "_meta")
                (emash-hash-get upd "_meta")))
         (inc-name (or (codebuddy-emash--non-null (emash-hash-get upd "name"))
                       (and meta (codebuddy-emash--non-null
                                  (emash-hash-get meta "codebuddy.ai/toolName")))))
         (name (or inc-name (emash-hash-get prev "name") "tool"))
         (inc-kind (codebuddy-emash--non-null (emash-hash-get upd "kind")))
         (prev-kind (codebuddy-emash--non-null (emash-hash-get prev "kind")))
         (kind (cond
                ((and (stringp inc-kind) (not (equal inc-kind "other"))) inc-kind)
                ((and (stringp prev-kind) (not (equal prev-kind "other"))) prev-kind)
                (t (let ((inferred (codebuddy-emash-session--infer-tool-kind name)))
                     (if (not (equal inferred "other"))
                         inferred
                       (or inc-kind prev-kind "other"))))))
         (inc-title (codebuddy-emash--non-null (emash-hash-get upd "title")))
         (prev-title (codebuddy-emash--non-null (emash-hash-get prev "title")))
         (title (cond
                 ((and (stringp inc-title)
                       (not (string-empty-p inc-title))
                       (not (and (stringp prev-title)
                                 (not (equal prev-title name))
                                 (equal inc-title name))))
                  inc-title)
                 ((and (stringp prev-title) (not (string-empty-p prev-title)))
                  prev-title)
                 (t name)))
         (status (or (codebuddy-emash--non-null (emash-hash-get upd "status"))
                     (codebuddy-emash--non-null (emash-hash-get prev "status"))
                     "in_progress"))
         (inc-raw-in (or (codebuddy-emash--non-null (emash-hash-get upd "rawInput"))
                         (codebuddy-emash--non-null (emash-hash-get upd "args"))))
         (inc-locs (codebuddy-emash--non-null (emash-hash-get upd "locations")))
         (inc-raw-out (codebuddy-emash--non-null (emash-hash-get upd "rawOutput")))
         (inc-content (codebuddy-emash--non-null (emash-hash-get upd "content"))))
    (puthash "toolCallId" (or (emash-hash-get upd "toolCallId")
                              (emash-hash-get prev "toolCallId")
                              "tool")
             merged)
    (puthash "name" name merged)
    (puthash "title" title merged)
    (puthash "kind" kind merged)
    (puthash "status" status merged)
    (when meta
      (puthash "_meta" meta merged))
    (when (and (hash-table-p inc-raw-in) (> (hash-table-count inc-raw-in) 0))
      (puthash "rawInput" inc-raw-in merged))
    (when (and (sequencep inc-locs) (> (length inc-locs) 0))
      (puthash "locations" inc-locs merged))
    (when inc-raw-out
      (puthash "rawOutput" inc-raw-out merged))
    (when (and (sequencep inc-content)
               (> (length inc-content) 0)
               (not (codebuddy-emash--streaming-arg-chunk-p upd)))
      (puthash "content" inc-content merged)
      (when (codebuddy-emash--content-has-diff-p inc-content)
        (puthash "_diffContent" inc-content merged)))
    merged))

(defun codebuddy-emash--tool-output-text (upd status)
  "Extract human-readable output text from merged tool hash-table UPD.
STATUS restricts `content' fallback to finished states."
  (let ((raw-out (codebuddy-emash--non-null (emash-hash-get upd "rawOutput")))
        (content (emash-hash-get upd "content"))
        (chunks nil))
    (cond
     ((stringp raw-out) raw-out)
     ((hash-table-p raw-out)
      (unless (zerop (hash-table-count raw-out))
        (or (codebuddy-emash--non-null (emash-hash-get raw-out "text"))
            (codebuddy-emash--non-null (emash-hash-get raw-out "output"))
            (json-serialize raw-out))))
     ((and (not (member status '("in_progress" "pending")))
           (sequencep content))
      (seq-doseq (item content)
        (unless (equal (emash-hash-get item "type") "diff")
          (let* ((inner (emash-hash-get item "content"))
                 (txt (or (and inner (codebuddy-emash--non-null
                                      (emash-hash-get inner "text")))
                          (codebuddy-emash--non-null
                           (emash-hash-get item "text")))))
            (when (stringp txt)
              (push txt chunks)))))
      (when chunks
        (string-join (nreverse chunks) "\n"))))))

(defun codebuddy-emash--tool-location (upd raw-in)
  "Return the first file path from UPD's `locations' or RAW-IN, or nil."
  (let ((locs (emash-hash-get upd "locations")))
    (or (when (and (sequencep locs) (> (length locs) 0))
          (codebuddy-emash--non-null (emash-hash-get (elt locs 0) "path")))
        (and (hash-table-p raw-in)
             (or (codebuddy-emash--non-null (emash-hash-get raw-in "file_path"))
                 (codebuddy-emash--non-null (emash-hash-get raw-in "path"))
                 (codebuddy-emash--non-null (emash-hash-get raw-in "Path"))
                 (codebuddy-emash--non-null (emash-hash-get raw-in "TargetFile")))))))

(defun codebuddy-emash--tool-command (raw-in)
  "Extract shell command string from tool RAW-IN hash-table, or nil."
  (and (hash-table-p raw-in)
       (or (codebuddy-emash--non-null (emash-hash-get raw-in "command"))
           (codebuddy-emash--non-null (emash-hash-get raw-in "CommandLine"))
           (codebuddy-emash--non-null (emash-hash-get raw-in "cmd")))))

(defun codebuddy-emash--extract-diff-hunks (upd)
  "Extract ((PATH OLD NEW) . SEP-BETWEEN-P) from merged tool hash-table UPD."
  (let* ((content (or (emash-hash-get upd "_diffContent")
                      (emash-hash-get upd "content")))
         (raw-in (or (emash-hash-get upd "rawInput")
                     (emash-hash-get upd "args")))
         (hunks nil))
    (when (sequencep content)
      (seq-doseq (item content)
        (when (equal (emash-hash-get item "type") "diff")
          (push (list (codebuddy-emash--non-null (emash-hash-get item "path"))
                      (codebuddy-emash--non-null (emash-hash-get item "oldText"))
                      (codebuddy-emash--non-null (emash-hash-get item "newText")))
                hunks))))
    (cond
     (hunks (cons (nreverse hunks) nil))
     ((hash-table-p raw-in)
      (let ((path (or (codebuddy-emash--non-null (emash-hash-get raw-in "file_path"))
                      (codebuddy-emash--non-null (emash-hash-get raw-in "Path"))
                      (codebuddy-emash--non-null (emash-hash-get raw-in "path"))
                      (codebuddy-emash--non-null (emash-hash-get raw-in "TargetFile"))))
            (old-str (or (codebuddy-emash--non-null (emash-hash-get raw-in "old_string"))
                         (codebuddy-emash--non-null (emash-hash-get raw-in "oldText"))
                         (codebuddy-emash--non-null (emash-hash-get raw-in "Target"))))
            (new-str (or (codebuddy-emash--non-null (emash-hash-get raw-in "new_string"))
                         (codebuddy-emash--non-null (emash-hash-get raw-in "newText"))
                         (codebuddy-emash--non-null (emash-hash-get raw-in "Replacement"))))
            (edits (or (codebuddy-emash--non-null (emash-hash-get raw-in "edits"))
                       (codebuddy-emash--non-null (emash-hash-get raw-in "Edits"))))
            (written (or (codebuddy-emash--non-null (emash-hash-get raw-in "content"))
                         (codebuddy-emash--non-null (emash-hash-get raw-in "Content"))
                         (codebuddy-emash--non-null (emash-hash-get raw-in "CodeContent")))))
        (cond
         ((or old-str new-str)
          (cons (list (list path (or old-str "") (or new-str ""))) nil))
         ((sequencep edits)
          (let ((list-h nil)
                (first t))
            (seq-doseq (ed edits)
              (let ((o (or (codebuddy-emash--non-null (emash-hash-get ed "old_string"))
                           (codebuddy-emash--non-null (emash-hash-get ed "Target"))
                           ""))
                    (n (or (codebuddy-emash--non-null (emash-hash-get ed "new_string"))
                           (codebuddy-emash--non-null (emash-hash-get ed "Replacement"))
                           "")))
                (push (list (when first path) o n) list-h)
                (setq first nil)))
            (when list-h
              (cons (nreverse list-h) t))))
         (written
          (cons (list (list path nil written)) nil))))))))

(defun codebuddy-emash-render-tool-update (upd)
  "Render or update a tool card from ACP `tool_call' / `tool_call_update' UPD."
  (let* ((call-id (or (emash-hash-get upd "toolCallId") "tool"))
         (prev (and (hash-table-p emash-transcript--tools)
                    (gethash call-id emash-transcript--tools)))
         (merged (codebuddy-emash--merge-tool-update prev upd))
         (name (emash-hash-get merged "name"))
         (title (emash-hash-get merged "title"))
         (kind (emash-hash-get merged "kind"))
         (status (emash-hash-get merged "status"))
         (raw-in (emash-hash-get merged "rawInput"))
         (raw-out (emash-hash-get merged "rawOutput"))
         (meta (emash-hash-get merged "_meta"))
         (raw-resp (and meta (codebuddy-emash--non-null
                              (emash-hash-get meta "codebuddy.ai/rawResponse"))))
         (out-text (codebuddy-emash--tool-output-text merged status))
         (loc (codebuddy-emash--tool-location merged raw-in))
         (cmd (codebuddy-emash--tool-command raw-in))
         (exit-code (or (and (hash-table-p raw-out)
                             (codebuddy-emash--non-null
                              (emash-hash-get raw-out "exit_code")))
                        (and (hash-table-p raw-resp)
                             (codebuddy-emash--non-null
                              (emash-hash-get raw-resp "exitCode")))))
         (sig (and (hash-table-p raw-resp)
                   (codebuddy-emash--non-null
                    (emash-hash-get raw-resp "signal"))))
         (signal-str (and (stringp sig) (not (string-empty-p sig)) sig))
         (diff-spec (when (equal kind "edit")
                      (codebuddy-emash--extract-diff-hunks merged)))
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
                :diff-body diff-body :exit-code exit-code :signal signal-str
                :pending-note (when (equal status "pending")
                                "  ⏸ waiting for approval…"))))
    (when (hash-table-p emash-transcript--tools)
      (puthash call-id merged emash-transcript--tools))
    (emash-transcript-upsert-tool-card
     call-id :title title :subtitle subtitle :status status
     :status-note status-note :body body :location loc)))

(defun codebuddy-emash--render-plan (upd)
  "Render ACP `plan' update UPD as a collapsible plan fragment."
  (let ((entries (emash-hash-get upd "entries")))
    (when (sequencep entries)
      (let ((lines nil)
            (total 0)
            (done 0))
        (seq-doseq (ent entries)
          (setq total (1+ total))
          (let* ((status (or (codebuddy-emash--non-null
                              (emash-hash-get ent "status"))
                             "pending"))
                 (text (or (codebuddy-emash--non-null
                            (emash-hash-get ent "content"))
                           ""))
                 (mark (pcase status
                         ("completed" (setq done (1+ done))
                          (propertize "[x]" 'face 'emash-tool-success-face))
                         ("in_progress"
                          (propertize "[•]" 'face 'emash-tool-running-face))
                         (_ (propertize "[ ]" 'face 'emash-meta-face)))))
            (push (format "  %s %s" mark text) lines)))
        (let ((header (concat (propertize "☰" 'face 'emash-thinking-face)
                              " "
                              (propertize (format "Plan (%d/%d)" done total)
                                          'face 'emash-tool-title-face)))
              (body (when lines (string-join (nreverse lines) "\n"))))
          (emash-ui-upsert-fragment "plan" :header header :body body :folded nil)
          (setq emash-transcript--last-block-kind 'process))))))

;;; ACP `session/update' dispatcher & replay

(defun codebuddy-emash-render-begin-replay (&optional load-all)
  "Enter buffered replay mode for `session/load'."
  (setq emash-transcript--replaying t
        codebuddy-emash--replay-events nil
        codebuddy-emash--replay-limit (if load-all nil emash-max-replay-turns)))

(defun codebuddy-emash-render-finish-replay ()
  "Render buffered `session/load' updates in one non-flickering pass."
  (let* ((events (nreverse codebuddy-emash--replay-events))
         (limit codebuddy-emash--replay-limit)
         (sliced (emash-transcript-slice-recent-turns
                  events limit
                  (lambda (ev)
                    (equal (emash-hash-get ev "sessionUpdate")
                           "user_message_chunk"))))
         (hidden (car sliced))
         (kept (cdr sliced)))
    (setq emash-transcript--replaying nil
          codebuddy-emash--replay-events nil
          codebuddy-emash--replay-limit nil)
    (let ((inhibit-redisplay t))
      (when (> hidden 0)
        (emash-transcript-insert-hidden-notice
         (format "… %d earlier turn%s hidden (showing latest %d; press C-u C-c C-r to load all) …\n\n"
                 hidden (if (= hidden 1) "" "s") limit)))
      (let ((emash-transcript--replaying t))
        (dolist (upd kept)
          (codebuddy-emash--dispatch-update upd)))
      (emash-transcript-flush-stream t))))

(defun codebuddy-emash--record-usage (upd)
  "Update context window metrics and per-turn token counts from UPD."
  (when-let* ((used (codebuddy-emash--non-null (emash-hash-get upd "used"))))
    (setq emash-transcript--ctx-used used))
  (when-let* ((size (codebuddy-emash--non-null (emash-hash-get upd "size"))))
    (setq emash-transcript--ctx-size size))
  (when-let* ((meta (codebuddy-emash--non-null (emash-hash-get upd "_meta")))
              (usage (codebuddy-emash--non-null (emash-hash-get meta "usage"))))
    (when (and emash-transcript--busy (hash-table-p usage))
      (unless (hash-table-p codebuddy-emash--turn-usage-by-msg)
        (setq codebuddy-emash--turn-usage-by-msg
              (make-hash-table :test 'equal)))
      (let* ((msg-id (or (codebuddy-emash--non-null
                          (emash-hash-get meta "codebuddy.ai/messageId"))
                         (codebuddy-emash--non-null
                          (emash-hash-get meta "codebuddy.ai/requestId"))
                         "turn"))
             (tot (or (codebuddy-emash--non-null
                       (emash-hash-get usage "total_tokens"))
                      (codebuddy-emash--non-null
                       (emash-hash-get usage "totalTokens"))))
             (out (or (codebuddy-emash--non-null
                       (emash-hash-get usage "completion_tokens"))
                      (codebuddy-emash--non-null
                       (emash-hash-get usage "outputTokens"))
                      0)))
        (when (integerp tot)
          (puthash msg-id (cons tot (if (integerp out) out 0))
                   codebuddy-emash--turn-usage-by-msg)))))
  (force-mode-line-update))

(defun codebuddy-emash--sum-turn-usage ()
  "Return (TOTAL-TOKENS . OUTPUT-TOKENS) accumulated for the current turn."
  (let ((tot 0)
        (out 0))
    (when (hash-table-p codebuddy-emash--turn-usage-by-msg)
      (maphash (lambda (_k pair)
                 (setq tot (+ tot (car pair))
                       out (+ out (cdr pair))))
               codebuddy-emash--turn-usage-by-msg))
    (cons (when (> tot 0) tot)
          (when (> out 0) out))))

(defun codebuddy-emash--dispatch-update (upd)
  "Immediately render one ACP `session/update' hash-table UPD."
  (when (hash-table-p upd)
    (let ((kind (emash-hash-get upd "sessionUpdate")))
      (pcase kind
        ("user_message_chunk"
         (let* ((content (emash-hash-get upd "content"))
                (text (codebuddy-emash--non-null
                       (emash-hash-get content "text"))))
           (when (and (stringp text) (not (string-empty-p text)))
             (if (and (not emash-transcript--replaying)
                      (equal (string-trim text) emash-transcript--last-user-text))
                 (setq emash-transcript--last-user-text nil)
               (emash-transcript-user-message text)))))
        ("agent_thought_chunk"
         (let* ((content (emash-hash-get upd "content"))
                (text (codebuddy-emash--non-null
                       (emash-hash-get content "text"))))
           (emash-transcript-thought-chunk text)))
        ("agent_message_chunk"
         (let* ((content (emash-hash-get upd "content"))
                (text (codebuddy-emash--non-null
                       (emash-hash-get content "text"))))
           (when (and emash-agent-current
                      codebuddy-emash--agent-round
                      (stringp text))
             (setq codebuddy-emash--agent-answer
                   (concat (or codebuddy-emash--agent-answer "") text)))
           (emash-transcript-assistant-chunk text)))
        ((or "tool_call" "tool_call_update")
         (codebuddy-emash-render-tool-update upd))
        ("plan"
         (codebuddy-emash--render-plan upd))
        ("usage_update"
         (codebuddy-emash--record-usage upd))
        ("config_option_update"
         (setq codebuddy-emash--config-options
               (emash-hash-get upd "configOptions"))
         (force-mode-line-update))
        ("available_commands_update"
         (setq codebuddy-emash--available-commands
               (emash-hash-get upd "availableCommands")))
        ("session_info_update"
         (when-let* ((title (codebuddy-emash--non-null
                             (emash-hash-get upd "title"))))
           (emash-transcript-set-title title)
           (when codebuddy-emash--session-id
             (emash-topics-update-session-title 'codebuddy codebuddy-emash--session-id title))))))))

(defun codebuddy-emash-render-handle-update (upd)
  "Handle one ACP `session/update' hash-table UPD in current chat buffer."
  (when (hash-table-p upd)
    (let ((kind (emash-hash-get upd "sessionUpdate")))
      (if (and emash-transcript--replaying
               (member kind '("user_message_chunk"
                              "agent_thought_chunk"
                              "agent_message_chunk"
                              "tool_call"
                              "tool_call_update"
                              "plan")))
          (push upd codebuddy-emash--replay-events)
        (codebuddy-emash--dispatch-update upd)))))

;;; Permissions (`session/request_permission') & Elicitation (`elicitation/create')

(defun codebuddy-emash--permission-context (params)
  "Resolve normalized (:kind KIND :title TITLE :cmd CMD) for permission PARAMS."
  (let* ((sid (codebuddy-emash--non-null (emash-hash-get params "sessionId")))
         (chat-buf (and sid (gethash sid codebuddy-emash--chat-buffers)))
         (tc (emash-hash-get params "toolCall"))
         (cid (codebuddy-emash--non-null (emash-hash-get tc "toolCallId")))
         (cached (and cid
                      (buffer-live-p chat-buf)
                      (let ((tbl (buffer-local-value 'emash-transcript--tools chat-buf)))
                        (and (hash-table-p tbl) (gethash cid tbl)))))
         (meta (emash-hash-get tc "_meta"))
         (tool-name (or (and meta (codebuddy-emash--non-null
                                   (emash-hash-get meta "codebuddy.ai/toolName")))
                        (codebuddy-emash--non-null (emash-hash-get tc "name"))
                        (and cached (emash-hash-get cached "name"))))
         (raw-kind (or (codebuddy-emash--non-null (emash-hash-get tc "kind"))
                       (and cached (emash-hash-get cached "kind"))))
         (kind (if (and (stringp raw-kind) (not (equal raw-kind "other")))
                   raw-kind
                 (codebuddy-emash-session--infer-tool-kind tool-name)))
         (raw-in (or (codebuddy-emash--non-null (emash-hash-get tc "rawInput"))
                     (codebuddy-emash--non-null (emash-hash-get tc "args"))
                     (and cached (emash-hash-get cached "rawInput"))))
         (cmd (codebuddy-emash--tool-command raw-in))
         (title (or (codebuddy-emash--non-null (emash-hash-get tc "title"))
                    (and cached (emash-hash-get cached "title"))
                    tool-name
                    "tool call")))
    (list :buffer chat-buf :kind kind :tool-name tool-name :title title :cmd cmd)))

(defun codebuddy-emash--pick-allow-option (params)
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

(defun codebuddy-emash--pick-reject-option (params)
  "Return the best reject `optionId' from permission PARAMS, or nil."
  (let ((options (emash-hash-get params "options"))
        (reject-once nil)
        (reject-any nil))
    (when (sequencep options)
      (seq-doseq (opt options)
        (let ((kind (emash-hash-get opt "kind"))
              (oid (emash-hash-get opt "optionId")))
          (when oid
            (cond
             ((equal kind "reject_once") (unless reject-once (setq reject-once oid)))
             ((and (stringp kind) (string-prefix-p "reject" kind))
              (unless reject-any (setq reject-any oid))))))))
    (or reject-once reject-any)))

(defun codebuddy-emash--agent-resume-progress (chat-buf)
  "Resume delegated job in CHAT-BUF to `running' when no interactions remain."
  (when (buffer-live-p chat-buf)
    (with-current-buffer chat-buf
      (when-let* ((job emash-agent-current)
                  (round codebuddy-emash--agent-round))
        (when (and (eq (emash-agent-task-status job) 'waiting-user)
                   (zerop (emash-composer-pending-count chat-buf)))
          (emash-agent-update job round 'progress))))))

(defun codebuddy-emash--readonly-safe-permission-p (params)
  "Return non-nil when PARAMS is strictly a built-in read-only safe tool.
Ignores user-customizable `emash-auto-approve-safe-*' settings and rejects
all shell commands and write/execute tools."
  (let* ((ctx (codebuddy-emash--permission-context params))
         (kind (and (stringp (plist-get ctx :kind))
                    (downcase (plist-get ctx :kind))))
         (tool-name (and (stringp (plist-get ctx :tool-name))
                         (downcase (plist-get ctx :tool-name))))
         (inferred (and tool-name
                        (codebuddy-emash-session--infer-tool-kind tool-name)))
         (cmd (plist-get ctx :cmd)))
    (and (null cmd)
         (not (member kind '("edit" "execute" "bash" "shell" "fetch")))
         (not (member inferred '("edit" "execute" "fetch")))
         (or (member kind '("read" "search"))
             (member tool-name codebuddy-emash--readonly-safe-tools)))))

(defun codebuddy-emash--should-auto-approve-p (params policy)
  "Return non-nil if ACP permission PARAMS auto-approves under POLICY."
  (let* ((ctx (codebuddy-emash--permission-context params))
         (kind (plist-get ctx :kind))
         (cmd (plist-get ctx :cmd)))
    (emash-composer-should-auto-approve-p kind cmd policy)))

(defun codebuddy-emash--prompt-permission-item (item)
  "Interactively resolve ACP queued permission ITEM."
  (let* ((conn (plist-get item :conn))
         (req-id (plist-get item :id))
         (params (plist-get item :params))
         (title (plist-get item :title))
         (cmd (plist-get item :cmd))
         (options (emash-hash-get params "options"))
         (choices nil))
    (when (sequencep options)
      (seq-doseq (opt options)
        (let ((name (or (codebuddy-emash--non-null (emash-hash-get opt "name"))
                        (emash-hash-get opt "optionId")))
              (oid (emash-hash-get opt "optionId")))
          (when oid
            (push (cons name oid) choices)))))
    (setq choices (nreverse choices))
    (if (or (null choices) (not (codebuddy-emash-acp-live-p conn)))
        (when (codebuddy-emash-acp-live-p conn)
          (codebuddy-emash-acp-reply-permission-cancelled conn req-id))
      (let ((detail (if (and cmd (not (equal cmd title))
                             (not (string-match-p (regexp-quote cmd) title)))
                        (format "%s — %s" title cmd)
                      title)))
        (condition-case nil
            (let* ((prompt (format "codebuddy permission [%s]: " detail))
                   (picked (if (functionp emash-composer-permission-reader)
                               (funcall emash-composer-permission-reader
                                        prompt (mapcar #'car choices))
                             (completing-read prompt (mapcar #'car choices) nil t)))
                   (oid (cdr (assoc picked choices))))
              (if oid
                  (codebuddy-emash-acp-reply-permission conn req-id oid)
                (codebuddy-emash-acp-reply-permission-cancelled conn req-id)))
          (quit
           (codebuddy-emash-acp-reply-permission-cancelled conn req-id)))))
    (codebuddy-emash--agent-resume-progress (plist-get item :buffer))))

(defun codebuddy-emash-input-handle-permission (conn req-id params)
  "Handle ACP `session/request_permission' via shared composer queue."
  (let* ((sid (codebuddy-emash--non-null (emash-hash-get params "sessionId")))
         (ctx (codebuddy-emash--permission-context params))
         (chat-buf (plist-get ctx :buffer))
         (title (plist-get ctx :title))
         (cmd (plist-get ctx :cmd))
         (delegated-job (and (buffer-live-p chat-buf)
                             (buffer-local-value 'emash-agent-current chat-buf)))
         (delegated-access (and delegated-job
                                (or (plist-get (emash-agent-task-profile delegated-job) :access)
                                    'read-only)))
         (delegated-readonly-p (eq delegated-access 'read-only))
         (delegated-round (and delegated-job
                               (buffer-local-value 'codebuddy-emash--agent-round chat-buf)))
         (policy (cond
                  (delegated-job nil)
                  ((buffer-live-p chat-buf)
                   (buffer-local-value 'emash-auto-approve-policy chat-buf))
                  (t emash-auto-approve-policy)))
         (allow-oid (and policy
                         (codebuddy-emash--should-auto-approve-p params policy)
                         (codebuddy-emash--pick-allow-option params))))
    (cond
     ((and delegated-job
           (not (and delegated-round
                     (emash-agent-active-p delegated-job delegated-round))))
      (codebuddy-emash-acp-reply-permission-cancelled conn req-id))
     (delegated-readonly-p
      (let ((ro-allow (and (codebuddy-emash--readonly-safe-permission-p params)
                           (codebuddy-emash--pick-allow-option params))))
        (if ro-allow
            (codebuddy-emash-acp-reply-permission conn req-id ro-allow)
          (if-let* ((reject-oid (codebuddy-emash--pick-reject-option params)))
              (codebuddy-emash-acp-reply-permission conn req-id reject-oid)
            (codebuddy-emash-acp-reply-permission-cancelled conn req-id)))))
     (allow-oid
      (codebuddy-emash-acp-reply-permission conn req-id allow-oid))
     (t
      (let* ((options (emash-hash-get params "options"))
             (choices nil)
             (detail (if (and cmd (not (equal cmd title))
                              (not (string-match-p (regexp-quote cmd) title)))
                         (format "%s\n%s" title cmd)
                       title)))
        (when (sequencep options)
          (seq-doseq (opt options)
            (let ((name (or (codebuddy-emash--non-null (emash-hash-get opt "name"))
                            (emash-hash-get opt "optionId")))
                  (oid (emash-hash-get opt "optionId")))
              (when oid
                (push (cons name oid) choices)))))
        (setq choices (nreverse choices))
        (when (and delegated-job delegated-round
                   (emash-agent-active-p delegated-job delegated-round))
          (emash-agent-update delegated-job delegated-round 'permission))
        (emash-composer-enqueue-or-prompt
         (list :id req-id
               :tag 'codebuddy
               :kind 'approval
               :conn conn
               :params params
               :session-id sid
               :buffer chat-buf
               :round delegated-round
               :title title
               :detail detail
               :choices choices
               :cmd cmd
               :on-decision (lambda (oid)
                              (when (codebuddy-emash-acp-live-p conn)
                                (if oid
                                    (codebuddy-emash-acp-reply-permission conn req-id oid)
                                  (codebuddy-emash-acp-reply-permission-cancelled conn req-id)))
                              (codebuddy-emash--agent-resume-progress chat-buf))
               :prompt-fn #'codebuddy-emash--prompt-permission-item
               :cancel-fn (lambda (it)
                            (when (codebuddy-emash-acp-live-p (plist-get it :conn))
                              (codebuddy-emash-acp-reply-permission-cancelled
                               (plist-get it :conn) (plist-get it :id))))
               :auto-approve-fn (lambda (it pol)
                                  (unless delegated-job
                                    (when-let* ((p (plist-get it :params))
                                                ((codebuddy-emash--should-auto-approve-p p pol))
                                                (oid (codebuddy-emash--pick-allow-option p)))
                                      (codebuddy-emash-acp-reply-permission
                                       (plist-get it :conn) (plist-get it :id) oid)
                                      t))))
         (functionp emash-composer-permission-reader)))))))

(defun codebuddy-emash--read-elicitation-field (key spec)
  "Prompt user for a single JSON-Schema field KEY described by SPEC."
  (let* ((ftype (codebuddy-emash--non-null (emash-hash-get spec "type")))
         (title (or (codebuddy-emash--non-null (emash-hash-get spec "title"))
                    (codebuddy-emash--non-null (emash-hash-get spec "description"))
                    key))
         (enum (codebuddy-emash--non-null (emash-hash-get spec "enum")))
         (default (codebuddy-emash--non-null (emash-hash-get spec "default"))))
    (cond
     ((and (sequencep enum) (> (length enum) 0))
      (let ((opts (mapcar (lambda (v) (format "%s" v)) enum)))
        (completing-read (format "%s: " title) opts nil t nil nil
                         (when default (format "%s" default)))))
     ((equal ftype "boolean")
      (if (y-or-n-p (format "%s? " title)) t :false))
     ((or (equal ftype "integer") (equal ftype "number"))
      (string-to-number
       (read-string (format "%s: " title)
                    (when (numberp default) (number-to-string default)))))
     (t
      (read-string (format "%s: " title) (when (stringp default) default))))))

(defun codebuddy-emash--prompt-elicitation-item (item)
  "Interactively resolve ACP queued `elicitation/create' ITEM."
  (let* ((conn (plist-get item :conn))
         (req-id (plist-get item :id))
         (params (plist-get item :params))
         (msg (or (codebuddy-emash--non-null (emash-hash-get params "message"))
                  "CodeBuddy requests input"))
         (url (codebuddy-emash--non-null (emash-hash-get params "url")))
         (schema (codebuddy-emash--non-null (emash-hash-get params "requestedSchema")))
         (props (and schema (codebuddy-emash--non-null
                             (emash-hash-get schema "properties")))))
    (if (not (codebuddy-emash-acp-live-p conn))
        nil
      (condition-case nil
          (cond
           ((and (hash-table-p props) (> (hash-table-count props) 0))
            (let ((answers nil))
              (maphash (lambda (k spec)
                         (push (cons (intern k)
                                     (codebuddy-emash--read-elicitation-field k spec))
                               answers))
                       props)
              (codebuddy-emash-acp-reply-elicitation
               conn req-id
               `((action . "accept") (content . ,(nreverse answers))))))
           ((stringp url)
            (let ((choice (completing-read
                           (format "%s (%s): " msg url)
                           '("Accept" "Decline") nil t)))
              (if (equal choice "Accept")
                  (progn
                    (browse-url url)
                    (codebuddy-emash-acp-reply-elicitation
                     conn req-id '((action . "accept"))))
                (codebuddy-emash-acp-reply-elicitation-decline conn req-id))))
           (t
            (let ((choice (completing-read (format "%s: " msg)
                                           '("Accept" "Decline") nil t)))
              (if (equal choice "Accept")
                  (codebuddy-emash-acp-reply-elicitation
                   conn req-id '((action . "accept")))
                (codebuddy-emash-acp-reply-elicitation-decline conn req-id)))))
        (quit
         (codebuddy-emash-acp-reply-elicitation-decline conn req-id))))))

(defun codebuddy-emash-input-handle-elicitation (conn req-id params)
  "Handle ACP `elicitation/create' via shared composer queue.
Delegated sessions auto-decline immediately so background jobs never stall."
  (let* ((sid (codebuddy-emash--non-null (emash-hash-get params "sessionId")))
         (chat-buf (and sid (gethash sid codebuddy-emash--chat-buffers))))
    (if (and (buffer-live-p chat-buf)
             (buffer-local-value 'emash-agent-current chat-buf))
        (when (codebuddy-emash-acp-live-p conn)
          (codebuddy-emash-acp-reply-elicitation-decline conn req-id))
      (let* ((title (or (codebuddy-emash--non-null (emash-hash-get params "message"))
                        "Elicitation"))
             (url (codebuddy-emash--non-null (emash-hash-get params "url")))
             (schema (codebuddy-emash--non-null (emash-hash-get params "requestedSchema")))
             (props (and schema (codebuddy-emash--non-null
                                 (emash-hash-get schema "properties"))))
             (simple-p (not (and (hash-table-p props) (> (hash-table-count props) 0)))))
        (emash-composer-enqueue-or-prompt
         (append
          (list :id req-id
                :tag 'codebuddy
                :conn conn
                :params params
                :session-id sid
                :buffer chat-buf
                :title title
                :prompt-fn #'codebuddy-emash--prompt-elicitation-item
                :cancel-fn (lambda (it)
                             (when (codebuddy-emash-acp-live-p (plist-get it :conn))
                               (codebuddy-emash-acp-reply-elicitation-decline
                                (plist-get it :conn) (plist-get it :id)))))
          (when simple-p
            (list :kind 'approval
                  :detail (if (stringp url) (format "%s\n%s" title url) title)
                  :choices '(("Accept" . "accept") ("Decline" . "decline"))
                  :on-decision
                  (lambda (decision)
                    (when (codebuddy-emash-acp-live-p conn)
                      (if (equal decision "accept")
                          (progn
                            (when (stringp url) (browse-url url))
                            (codebuddy-emash-acp-reply-elicitation
                             conn req-id '((action . "accept"))))
                        (codebuddy-emash-acp-reply-elicitation-decline
                         conn req-id)))))))
         nil)))))

;;; Session lifecycle & buffer binding

(defun codebuddy-emash--config-option-available-p (config-options config-id value)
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

(defun codebuddy-emash--apply-session-meta (res)
  "Store `configOptions' and fallback model/mode info from ACP response RES."
  (when-let* ((opts (codebuddy-emash--non-null (emash-hash-get res "configOptions"))))
    (setq codebuddy-emash--config-options opts))
  (when-let* ((models (codebuddy-emash--non-null (emash-hash-get res "models")))
              (cur-id (codebuddy-emash--non-null (emash-hash-get models "currentModelId"))))
    (let ((label cur-id)
          (avail (emash-hash-get models "availableModels")))
      (when (sequencep avail)
        (seq-doseq (m avail)
          (when (equal (emash-hash-get m "modelId") cur-id)
            (when-let* ((name (codebuddy-emash--non-null
                               (emash-hash-get m "name"))))
              (setq label name)))))
      (setq codebuddy-emash--model-fallback label)))
  (when-let* ((modes (codebuddy-emash--non-null (emash-hash-get res "modes")))
              (cur-mode (codebuddy-emash--non-null (emash-hash-get modes "currentModeId"))))
    (setq codebuddy-emash--mode-fallback cur-mode))
  (force-mode-line-update))

(defun codebuddy-emash--apply-default-config (buf conn session-id)
  "Apply configured default model/effort/mode sequentially to BUF."
  (let ((desired (delq nil
                       (list (when codebuddy-emash-default-model
                               (cons "model" codebuddy-emash-default-model))
                             (when codebuddy-emash-default-effort
                               (cons "thought_level" codebuddy-emash-default-effort))
                             (when codebuddy-emash-default-mode
                               (cons "mode" codebuddy-emash-default-mode))))))
    (cl-labels ((step (rest)
                  (when (and rest (buffer-live-p buf) (codebuddy-emash-acp-live-p conn))
                    (with-current-buffer buf
                      (let* ((pair (car rest))
                             (cid (car pair))
                             (want (cdr pair))
                             (cur (codebuddy-emash--config-current cid))
                             (opts codebuddy-emash--config-options))
                        (if (and want
                                 (not (equal cur want))
                                 (codebuddy-emash--config-option-available-p
                                  opts cid want))
                            (codebuddy-emash-acp-set-config-option
                             conn session-id cid want
                             (lambda (ok res)
                               (when (and ok (buffer-live-p buf))
                                 (with-current-buffer buf
                                   (codebuddy-emash--apply-session-meta res)))
                               (step (cdr rest))))
                          (step (cdr rest))))))))
      (step desired))))

(defun codebuddy-emash--bind-session (buf conn session-id cwd &optional title no-topic)
  "Bind chat buffer BUF to CONN and SESSION-ID in CWD.
When NO-TOPIC is non-nil, skip attaching the session to Emash Topics."
  (with-current-buffer buf
    (setq default-directory (file-name-as-directory (expand-file-name cwd))
          codebuddy-emash--conn conn
          codebuddy-emash--session-id session-id
          emash-transcript--title title)
    (puthash session-id buf codebuddy-emash--chat-buffers)
    (unless no-topic
      (emash-topics-attach-buffer 'codebuddy session-id default-directory title))
    (codebuddy-emash-acp-register-session
     conn session-id
     (lambda (upd _params)
       (when (buffer-live-p buf)
         (with-current-buffer buf
           (codebuddy-emash-render-handle-update upd)))))))

(defun codebuddy-emash--prepare-chat-buffer (session-id cwd &optional title)
  "Return a fresh initialized `codebuddy-emash-mode' chat buffer."
  (let ((buf (generate-new-buffer (codebuddy-emash--buffer-name session-id title))))
    (with-current-buffer buf
      (setq default-directory (file-name-as-directory (expand-file-name cwd)))
      (codebuddy-emash-mode))
    buf))

;;; Chat actions

(defun codebuddy-emash--finish-session-load (buf conn sid load-ok res)
  "Finish `session/load' in BUF for SID on CONN with LOAD-OK and RES.
CodeBuddy v2.190.0 does not replay transcript chunks over ACP during
`session/load', so when no ACP replay events arrived, hydrate from the
on-disk `.jsonl' transcript."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (when (and load-ok (null codebuddy-emash--replay-events))
        (dolist (ev (codebuddy-emash-session-read-replay-events sid))
          (push ev codebuddy-emash--replay-events)))
      (codebuddy-emash-render-finish-replay)
      (if load-ok
          (progn
            (codebuddy-emash--apply-session-meta res)
            (codebuddy-emash--apply-default-config buf conn sid)
            (goto-char (point-max)))
        (emash-transcript-error (codebuddy-emash-acp-error-message res))))))

(defun codebuddy-emash-reload-session (&optional load-all)
  "Clear transcript and reload it via ACP `session/load' (or disk `.jsonl')."
  (interactive "P")
  (unless (and codebuddy-emash--session-id
               (codebuddy-emash-acp-live-p codebuddy-emash--conn))
    (user-error "No active ACP session in this buffer"))
  (let ((buf (current-buffer))
        (conn codebuddy-emash--conn)
        (sid codebuddy-emash--session-id)
        (dir default-directory))
    (let ((inhibit-read-only t)
          (buffer-undo-list t))
      (erase-buffer))
    (emash-transcript-reset-state)
    (emash-composer-setup)
    (codebuddy-emash-render-begin-replay load-all)
    (codebuddy-emash-acp-session-load
     conn sid dir
     (lambda (ok res)
       (codebuddy-emash--finish-session-load buf conn sid ok res)))))

(defun codebuddy-emash-send-or-cancel (&optional _arg)
  "Submit composer input, or cancel if busy with empty input."
  (interactive)
  (unless (and codebuddy-emash--session-id
               (codebuddy-emash-acp-live-p codebuddy-emash--conn))
    (user-error "No active ACP session in this buffer"))
  (let* ((raw (emash-composer-text))
         (text (string-trim raw)))
    (cond
     ((and emash-transcript--busy (string-empty-p text))
      (codebuddy-emash-cancel))
     ((string-empty-p text)
      (message "Please enter a message"))
     (emash-transcript--busy
      (user-error "A turn is currently running; press C-c C-b to cancel"))
     (t
      (let ((buf (current-buffer))
            (payload-text (emash-topics-prepare-prompt text)))
        (emash-composer-record-history text)
        (emash-composer-clear)
        (setq emash-transcript--busy t
              emash-transcript--last-user-text text
              codebuddy-emash--turn-usage-by-msg (make-hash-table :test 'equal))
        (emash-transcript-user-message text)
        (force-mode-line-update)
        (codebuddy-emash-acp-session-prompt
         codebuddy-emash--conn codebuddy-emash--session-id payload-text
         (lambda (ok res)
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (if ok
                   (let* ((u (codebuddy-emash--non-null
                              (emash-hash-get res "usage")))
                          (turn-u (codebuddy-emash--sum-turn-usage))
                          (tot (or (and (hash-table-p u)
                                        (codebuddy-emash--non-null
                                         (emash-hash-get u "totalTokens")))
                                   (car turn-u)))
                          (out (or (and (hash-table-p u)
                                        (codebuddy-emash--non-null
                                         (emash-hash-get u "outputTokens")))
                                   (cdr turn-u))))
                     (setq codebuddy-emash--turn-usage-by-msg
                           (make-hash-table :test 'equal))
                     (emash-transcript-finish-turn
                      tot out (codebuddy-emash--non-null
                               (emash-hash-get res "stopReason"))
                      '("end_turn")))
                 (setq codebuddy-emash--turn-usage-by-msg
                       (make-hash-table :test 'equal))
                 (emash-transcript-error (codebuddy-emash-acp-error-message res))
                 (when (string-empty-p (string-trim (emash-composer-text)))
                   (emash-composer-replace raw))))))))))))

(defun codebuddy-emash-cancel ()
  "Cancel the running turn in the current ACP session."
  (interactive)
  (unless (and codebuddy-emash--session-id
               (codebuddy-emash-acp-live-p codebuddy-emash--conn))
    (user-error "No active ACP session in this buffer"))
  (codebuddy-emash-acp-session-cancel
   codebuddy-emash--conn codebuddy-emash--session-id)
  (message "Cancellation requested"))

(defun codebuddy-emash--find-config-option (config-id)
  "Return the ACP `configOptions' hash-table matching CONFIG-ID, or nil."
  (let ((found nil))
    (when codebuddy-emash--config-options
      (seq-doseq (opt codebuddy-emash--config-options)
        (when (equal (emash-hash-get opt "id") config-id)
          (setq found opt))))
    found))

(defun codebuddy-emash--prompt-config-option (target)
  "Prompt user and apply a new value for ACP config option TARGET."
  (let* ((config-id (emash-hash-get target "id"))
         (opt-type (codebuddy-emash--non-null (emash-hash-get target "type")))
         (prompt-label (or (codebuddy-emash--non-null (emash-hash-get target "name"))
                           config-id))
         (current (codebuddy-emash--non-null (emash-hash-get target "currentValue")))
         (options (codebuddy-emash--non-null (emash-hash-get target "options")))
         (buf (current-buffer)))
    (cond
     ((equal opt-type "boolean")
      (let* ((cur-str (if (eq current t) "true" "false"))
             (picked (completing-read
                      (format "%s (current: %s): " prompt-label cur-str)
                      '("true" "false") nil t))
             (wire-val (if (equal picked "true") t :false)))
        (codebuddy-emash-acp-set-config-option
         codebuddy-emash--conn codebuddy-emash--session-id
         config-id wire-val
         (lambda (ok res)
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (if ok
                   (progn
                     (codebuddy-emash--apply-session-meta res)
                     (message "%s set to %s" prompt-label picked))
                 (message "Failed to update %s: %s"
                          prompt-label
                          (codebuddy-emash-acp-error-message res))))))
         "boolean")))
     ((sequencep options)
      (let ((choices nil))
        (seq-doseq (item options)
          (let* ((val (emash-hash-get item "value"))
                 (name (or (codebuddy-emash--non-null (emash-hash-get item "name"))
                           val))
                 (desc (codebuddy-emash--non-null (emash-hash-get item "description")))
                 (base (if (and (stringp name) (stringp val) (not (equal name val)))
                           (format "%s (%s)" name val)
                         (format "%s" name)))
                 (label (if (and (stringp desc) (not (string-empty-p desc)))
                            (format "%s — %s" base desc)
                          base)))
            (push (cons label val) choices)))
        (setq choices (nreverse choices))
        (let* ((picked (completing-read
                        (format "%s (current: %s): " prompt-label (or current "-"))
                        (mapcar #'car choices) nil t))
               (val (cdr (assoc picked choices))))
          (when val
            (codebuddy-emash-acp-set-config-option
             codebuddy-emash--conn codebuddy-emash--session-id config-id val
             (lambda (ok res)
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (if ok
                       (progn
                         (codebuddy-emash--apply-session-meta res)
                         (message "%s set to %s" prompt-label val))
                     (message "Failed to update %s: %s"
                              prompt-label
                              (codebuddy-emash-acp-error-message res)))))))))))
     (t
      (user-error "Config option `%s' has no selectable choices" config-id)))))

(defun codebuddy-emash--select-config (config-id prompt-label)
  "Prompt the user to pick a value for CONFIG-ID via `completing-read'."
  (unless (and codebuddy-emash--session-id
               (codebuddy-emash-acp-live-p codebuddy-emash--conn))
    (user-error "No active ACP session in this buffer"))
  (let ((target (codebuddy-emash--find-config-option config-id)))
    (unless target
      (user-error "Config option `%s' (%s) not available yet"
                  config-id prompt-label))
    (codebuddy-emash--prompt-config-option target)))

(defun codebuddy-emash-select-model ()
  "Switch the active model for this ACP session."
  (interactive)
  (codebuddy-emash--select-config "model" "Model"))

(defun codebuddy-emash-select-effort ()
  "Switch the thinking level for this ACP session."
  (interactive)
  (codebuddy-emash--select-config "thought_level" "Deep Thinking"))

(defun codebuddy-emash-select-mode ()
  "Switch the permission mode for this ACP session."
  (interactive)
  (codebuddy-emash--select-config "mode" "Permission Mode"))

(defun codebuddy-emash-select-config ()
  "Pick and update any ACP `configOptions' entry (e.g. sandbox, multitask)."
  (interactive)
  (unless (and codebuddy-emash--session-id
               (codebuddy-emash-acp-live-p codebuddy-emash--conn))
    (user-error "No active ACP session in this buffer"))
  (unless (and codebuddy-emash--config-options
               (> (length codebuddy-emash--config-options) 0))
    (user-error "No config options available yet"))
  (let ((choices nil))
    (seq-doseq (opt codebuddy-emash--config-options)
      (let* ((cid (emash-hash-get opt "id"))
             (name (or (codebuddy-emash--non-null (emash-hash-get opt "name"))
                       cid))
             (cur (codebuddy-emash--non-null (emash-hash-get opt "currentValue")))
             (cur-str (cond ((eq cur t) "true")
                            ((eq cur :false) "false")
                            (cur (format "%s" cur))
                            (t "-")))
             (label (format "%s [%s] (current: %s)" name cid cur-str)))
        (push (cons label opt) choices)))
    (setq choices (nreverse choices))
    (let* ((picked (completing-read "Config option: "
                                    (mapcar #'car choices) nil t))
           (target (cdr (assoc picked choices))))
      (when target
        (codebuddy-emash--prompt-config-option target)))))

;;;###autoload
(defun codebuddy-emash-answer-permission ()
  "Answer the next pending permission or elicitation (preferring current chat)."
  (interactive)
  (emash-composer-answer-pending
   (when (derived-mode-p 'codebuddy-emash-mode) (current-buffer))))

;;; Session list (`*codebuddy-emash-sessions*')

(defun codebuddy-emash-session-render (sessions)
  "Render normalized SESSIONS sequence into the current session list buffer."
  (let ((items nil))
    (when (sequencep sessions)
      (seq-doseq (s sessions)
        (push (list :id (or (codebuddy-emash--non-null
                             (emash-hash-get s "sessionId"))
                            "")
                    :cwd (codebuddy-emash--non-null (emash-hash-get s "cwd"))
                    :title (or (codebuddy-emash--non-null
                                (emash-hash-get s "title"))
                               "Untitled")
                    :updated (codebuddy-emash--non-null
                              (emash-hash-get s "updatedAt"))
                    :running nil)
              items)))
    (emash-session-render
     (nreverse items)
     :backend 'codebuddy
     :heading "codebuddy-emash Sessions"
     :help "   [RET: open  c: new  t: topic  g: refresh  q: quit]\n")))

(defun codebuddy-emash-session-refresh ()
  "Scan on-disk CodeBuddy transcripts and repaint `*codebuddy-emash-sessions*'."
  (interactive)
  (codebuddy-emash-session-clear-cache)
  (let* ((buf (get-buffer-create codebuddy-emash-session-buffer-name))
         (cwd (or (buffer-local-value 'emash-session--cwd buf)
                  default-directory))
         (sessions (codebuddy-emash-session-list)))
    (with-current-buffer buf
      (unless (derived-mode-p 'emash-session-list-mode)
        (emash-session-list-mode))
      (setq-local emash-session--cwd cwd
                  emash-session--backend 'codebuddy
                  emash-session--open-fn #'codebuddy-emash-open-session
                  emash-session--new-fn #'codebuddy-emash-new-session
                  emash-session--refresh-fn #'codebuddy-emash-session-refresh)
      (codebuddy-emash-session-render sessions))
    (pop-to-buffer buf)))

;;;###autoload
(defun codebuddy-emash ()
  "Open the codebuddy-emash session list."
  (interactive)
  (let ((cwd (emash-chat-default-cwd)))
    (with-current-buffer (get-buffer-create codebuddy-emash-session-buffer-name)
      (setq-local emash-session--cwd cwd))
    (codebuddy-emash-session-refresh)))

(defun codebuddy-emash--start-connection (cwd)
  "Start an ACP connection in CWD for one chat."
  ;; CodeBuddy 2.190.0 closes a session's event streams when switching away.
  (codebuddy-emash-acp-start
   :cwd cwd
   :permission-handler #'codebuddy-emash-input-handle-permission
   :elicitation-handler #'codebuddy-emash-input-handle-elicitation))

;;;###autoload
(defun codebuddy-emash-new-session (&optional cwd on-created)
  "Start a new CodeBuddy ACP session in CWD (defaults to project root).
When ON-CREATED is non-nil, calls (ON-CREATED SESSION-ID CWD TITLE)."
  (interactive)
  (let* ((dir (expand-file-name (or cwd (emash-chat-default-cwd))))
         (conn (codebuddy-emash--start-connection dir)))
    (message "Starting new codebuddy session in %s…" (abbreviate-file-name dir))
    (codebuddy-emash-acp-initialize
     conn
     (lambda (ok result)
       (if (not ok)
           (progn
             (codebuddy-emash-acp-stop conn)
             (message "codebuddy-emash connect failed: %s"
                      (codebuddy-emash-acp-error-message result)))
         (codebuddy-emash-acp-session-new
          conn dir
          (lambda (new-ok res)
            (if (not new-ok)
                (progn
                  (codebuddy-emash-acp-stop conn)
                  (message "session/new failed: %s"
                           (codebuddy-emash-acp-error-message res)))
              (let* ((sid (emash-hash-get res "sessionId"))
                     (buf (codebuddy-emash--prepare-chat-buffer
                           sid dir "New Session")))
                (when (functionp on-created)
                  (funcall on-created sid dir "New Session"))
                (codebuddy-emash--bind-session buf conn sid dir "New Session")
                (with-current-buffer buf
                  (codebuddy-emash--apply-session-meta res)
                  (codebuddy-emash--apply-default-config buf conn sid)
                  (goto-char (point-max)))
                (pop-to-buffer buf))))))))))

;;;###autoload
(defun codebuddy-emash-open-session (session-id &optional cwd title)
  "Open existing SESSION-ID in a chat buffer and replay its history."
  (interactive "sSession ID: ")
  (let ((existing (gethash session-id codebuddy-emash--chat-buffers)))
    (if (and (buffer-live-p existing)
             (with-current-buffer existing
               (codebuddy-emash-acp-live-p codebuddy-emash--conn)))
        (pop-to-buffer existing)
      (let* ((dir (expand-file-name (or cwd (emash-chat-default-cwd))))
             (conn (codebuddy-emash--start-connection dir))
             (buf (codebuddy-emash--prepare-chat-buffer session-id dir title)))
        (with-current-buffer buf
          (setq codebuddy-emash--conn conn))
        (puthash session-id buf codebuddy-emash--chat-buffers)
        (pop-to-buffer buf)
        (codebuddy-emash-acp-initialize
         conn
         (lambda (ok result)
           (if (not ok)
               (progn
                 (when (eq (gethash session-id codebuddy-emash--chat-buffers) buf)
                   (remhash session-id codebuddy-emash--chat-buffers))
                 (codebuddy-emash-acp-stop conn)
                 (when (buffer-live-p buf)
                   (with-current-buffer buf
                     (emash-transcript-error
                      (codebuddy-emash-acp-error-message result)))))
             (codebuddy-emash--bind-session buf conn session-id dir title)
             (with-current-buffer buf
               (codebuddy-emash-render-begin-replay))
             (codebuddy-emash-acp-session-load
              conn session-id dir
              (lambda (load-ok res)
                (codebuddy-emash--finish-session-load buf conn session-id load-ok res)
                (unless load-ok
                  (codebuddy-emash-acp-stop conn)))))))))))

;;;###autoload
(defun codebuddy-emash-disconnect (&optional all)
  "Stop this chat's ACP connection, or the current directory's connections.
With prefix argument ALL, stop all CodeBuddy ACP connections."
  (interactive "P")
  (let ((cwd (codebuddy-emash-acp--cwd-key default-directory))
        conns)
    (if (and (not all) (derived-mode-p 'codebuddy-emash-mode))
        (when (codebuddy-emash-acp-live-p codebuddy-emash--conn)
          (push codebuddy-emash--conn conns))
      (maphash (lambda (conn _)
                 (when (or all (equal cwd (codebuddy-emash-acp-conn-cwd conn)))
                   (push conn conns)))
               codebuddy-emash-acp--connections))
    (maphash (lambda (_sid buf)
               (when (and (buffer-live-p buf)
                          (memq (buffer-local-value 'codebuddy-emash--conn buf) conns))
                 (emash-composer-cancel-pending-for-buffer buf)))
             codebuddy-emash--chat-buffers)
    (mapc #'codebuddy-emash-acp-stop conns)
    (message "codebuddy-emash disconnected (%d connection%s)"
             (length conns) (if (= (length conns) 1) "" "s"))))

;;; Emash delegation backend (`emash-agent')

(defun codebuddy-emash--agent-apply-config (buf conn session-id job callback)
  "Apply JOB profile model, effort, and access mode on BUF/CONN/SESSION-ID.
Calls CALLBACK as (CALLBACK OK ERROR-CODE)."
  (let* ((profile (emash-agent-task-profile job))
         (access (or (plist-get profile :access) 'read-only))
         (model (or (plist-get profile :model) codebuddy-emash-default-model))
         (effort (or (plist-get profile :effort) codebuddy-emash-default-effort))
         (base-steps (delq nil
                           (list (when model (cons "model" model))
                                 (when effort (cons "thought_level" effort))))))
    (cl-labels
        ((finish-mode ()
           (if (not (buffer-live-p buf))
               (funcall callback nil "session_closed")
             (with-current-buffer buf
               (let ((cur (or (codebuddy-emash--config-current "mode")
                              codebuddy-emash--mode-fallback)))
                 (if (member cur codebuddy-emash--silent-allow-modes)
                     (funcall callback nil "unsupported_access")
                   (funcall callback t nil))))))
         (try-modes (candidates)
           (cond
            ((not (buffer-live-p buf))
             (funcall callback nil "session_closed"))
            ((not (codebuddy-emash-acp-live-p conn))
             (funcall callback nil "connection_closed"))
            ((null candidates)
             (finish-mode))
            (t
             (with-current-buffer buf
               (let* ((want (car candidates))
                      (cur (or (codebuddy-emash--config-current "mode")
                               codebuddy-emash--mode-fallback))
                      (opts codebuddy-emash--config-options))
                 (cond
                  ((not (codebuddy-emash--config-option-available-p opts "mode" want))
                   (try-modes (cdr candidates)))
                  ((equal cur want)
                   (finish-mode))
                  (t
                   (codebuddy-emash-acp-set-config-option
                    conn session-id "mode" want
                    (lambda (ok res)
                      (if (not (buffer-live-p buf))
                          (funcall callback nil "session_closed")
                        (if ok
                            (progn
                              (with-current-buffer buf
                                (codebuddy-emash--apply-session-meta res))
                              (let ((after (with-current-buffer buf
                                             (or (codebuddy-emash--config-current "mode")
                                                 codebuddy-emash--mode-fallback))))
                                (if (member after codebuddy-emash--silent-allow-modes)
                                    (if (eq access 'read-only)
                                        (try-modes (cdr candidates))
                                      (funcall callback nil "unsupported_access"))
                                  (funcall callback t nil))))
                          (if (eq access 'workspace-write)
                              (let ((after (with-current-buffer buf
                                             (or (codebuddy-emash--config-current "mode")
                                                 codebuddy-emash--mode-fallback))))
                                (if (member after codebuddy-emash--silent-allow-modes)
                                    (funcall callback nil "unsupported_access")
                                  (funcall callback t nil)))
                            (try-modes (cdr candidates))))))))))))))
         (step-base (rest)
           (cond
            ((not (buffer-live-p buf))
             (funcall callback nil "session_closed"))
            ((not (codebuddy-emash-acp-live-p conn))
             (funcall callback nil "connection_closed"))
            ((null rest)
             (try-modes (if (eq access 'read-only)
                            '("plan" "default")
                          '("default"))))
            (t
             (with-current-buffer buf
               (let* ((pair (car rest))
                      (cid (car pair))
                      (want (cdr pair))
                      (cur (codebuddy-emash--config-current cid))
                      (opts codebuddy-emash--config-options))
                 (if (and want
                          (not (equal cur want))
                          (codebuddy-emash--config-option-available-p opts cid want))
                     (codebuddy-emash-acp-set-config-option
                      conn session-id cid want
                      (lambda (ok res)
                        (when (and ok (buffer-live-p buf))
                          (with-current-buffer buf
                            (codebuddy-emash--apply-session-meta res)))
                        (step-base (cdr rest))))
                   (step-base (cdr rest)))))))))
      (step-base base-steps))))

(defun codebuddy-emash-agent-cancel (job n)
  "Cancel the active turn for delegated JOB round N."
  (let ((buf (emash-agent-task-buffer job)))
    (if (not (buffer-live-p buf))
        (emash-agent-update job n 'cancelled)
      (with-current-buffer buf
        (if (and codebuddy-emash--agent-round
                 (equal codebuddy-emash--agent-round n)
                 codebuddy-emash--session-id
                 (codebuddy-emash-acp-live-p codebuddy-emash--conn))
            (codebuddy-emash-acp-session-cancel
             codebuddy-emash--conn codebuddy-emash--session-id)
          (emash-agent-update job n 'cancelled))))))

(defun codebuddy-emash-agent-send (job n text)
  "Send prompt TEXT for delegated JOB round N on its dedicated ACP connection."
  (let ((buf (emash-agent-task-buffer job)))
    (if (not (buffer-live-p buf))
        (emash-agent-update job n 'error "session_closed")
      (with-current-buffer buf
        (cond
         ((not (emash-agent-active-p job n)) nil)
         ((or (null codebuddy-emash--session-id)
              (not (codebuddy-emash-acp-live-p codebuddy-emash--conn)))
          (emash-agent-update job n 'error "connection_closed"))
         ((eq (emash-agent-task-status job) 'cancelling)
          (codebuddy-emash-agent-cancel job n))
         (t
          (let ((conn codebuddy-emash--conn)
                (sid codebuddy-emash--session-id))
            (setq emash-transcript--busy t
                  emash-transcript--last-user-text (string-trim text)
                  codebuddy-emash--turn-usage-by-msg (make-hash-table :test 'equal)
                  codebuddy-emash--agent-round n
                  codebuddy-emash--agent-answer "")
            (emash-transcript-user-message text)
            (force-mode-line-update)
            (emash-agent-update job n 'progress)
            (codebuddy-emash-acp-session-prompt
             conn sid text
             (lambda (ok res)
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (when (equal n codebuddy-emash--agent-round)
                     (let ((answer (or codebuddy-emash--agent-answer ""))
                           (turn-u (codebuddy-emash--sum-turn-usage)))
                       (setq codebuddy-emash--turn-usage-by-msg
                             (make-hash-table :test 'equal)
                             codebuddy-emash--agent-round nil
                             codebuddy-emash--agent-answer "")
                       (if ok
                           (let* ((u (codebuddy-emash--non-null
                                      (emash-hash-get res "usage")))
                                  (tot (or (and (hash-table-p u)
                                                (codebuddy-emash--non-null
                                                 (emash-hash-get u "totalTokens")))
                                           (car turn-u)))
                                  (out (or (and (hash-table-p u)
                                                (codebuddy-emash--non-null
                                                 (emash-hash-get u "outputTokens")))
                                           (cdr turn-u)))
                                  (stop (codebuddy-emash--non-null
                                         (emash-hash-get res "stopReason"))))
                             (emash-transcript-finish-turn
                              tot out stop '("end_turn"))
                             (cond
                              ((equal stop "end_turn")
                               (emash-agent-update job n 'completed answer))
                              ((equal stop "cancelled")
                               (emash-agent-update job n 'cancelled))
                              (t
                               (emash-agent-update
                                job n 'error (or stop "unexpected_stop_reason")))))
                         (let ((msg (codebuddy-emash-acp-error-message res)))
                           (emash-transcript-error msg)
                           (emash-agent-update job n 'error msg))))))))))))))))

(defun codebuddy-emash-agent-start (job n text)
  "Start an isolated CodeBuddy ACP session for delegated JOB round N with TEXT."
  (let* ((dir (expand-file-name (emash-agent-task-cwd job)))
         (role (emash-agent-task-name job))
         (raw-title (emash-agent-task-title job))
         (title (if (and (stringp raw-title)
                         (not (string-empty-p raw-title))
                         (not (equal raw-title role)))
                    (format "[%s] %s" role raw-title)
                  role))
         (conn (codebuddy-emash--start-connection dir)))
    (codebuddy-emash-acp-initialize
     conn
     (lambda (ok result)
       (cond
        ((not (emash-agent-active-p job n))
         (codebuddy-emash-acp-stop conn)
         (when (eq (emash-agent-task-status job) 'cancelling)
           (emash-agent-update job n 'cancelled)))
        ((not ok)
         (codebuddy-emash-acp-stop conn)
         (emash-agent-update
          job n 'error (or (codebuddy-emash-acp-error-message result) "init_failed")))
        (t
         (codebuddy-emash-acp-session-new
          conn dir
          (lambda (new-ok res)
            (let ((sid (and new-ok (codebuddy-emash--non-null
                                    (emash-hash-get res "sessionId")))))
              (cond
               ((not (emash-agent-active-p job n))
                (codebuddy-emash-acp-stop conn)
                (when (eq (emash-agent-task-status job) 'cancelling)
                  (emash-agent-update job n 'cancelled)))
               ((not new-ok)
                (codebuddy-emash-acp-stop conn)
                (emash-agent-update
                 job n 'error (or (codebuddy-emash-acp-error-message res)
                                  "session_new_failed")))
               ((not (and (stringp sid) (not (string-empty-p sid))))
                (codebuddy-emash-acp-stop conn)
                (emash-agent-update job n 'error "missing_session_id"))
               (t
                (let ((buf (codebuddy-emash--prepare-chat-buffer sid dir title)))
                  (with-current-buffer buf
                    (emash-agent-bind job)
                    (setq-local emash-auto-approve-policy nil)
                    (setf (emash-agent-task-session job) sid))
                  (codebuddy-emash--bind-session buf conn sid dir title t)
                  (with-current-buffer buf
                    (codebuddy-emash--apply-session-meta res))
                  (codebuddy-emash--agent-apply-config
                   buf conn sid job
                   (lambda (cfg-ok cfg-err)
                     (cond
                      ((not (emash-agent-active-p job n))
                       (codebuddy-emash-acp-stop conn)
                       (when (eq (emash-agent-task-status job) 'cancelling)
                         (emash-agent-update job n 'cancelled)))
                      ((not cfg-ok)
                       (codebuddy-emash-acp-stop conn)
                       (when (buffer-live-p buf)
                         (with-current-buffer buf
                           (emash-transcript-error (or cfg-err "config_failed"))))
                       (emash-agent-update job n 'error (or cfg-err "config_failed")))
                      (t
                       (codebuddy-emash-agent-send job n text)))))))))))))))))

(emash-agent-register-backend
 'codebuddy
 :access-modes '(read-only workspace-write)
 :available (lambda () (and (executable-find codebuddy-emash-executable) t))
 :start #'codebuddy-emash-agent-start
 :send #'codebuddy-emash-agent-send
 :cancel #'codebuddy-emash-agent-cancel)

(emash-topics-register-backend 'codebuddy
                               :label "CodeBuddy"
                               :open #'codebuddy-emash-open-session
                               :new #'codebuddy-emash-new-session
                               :list-sessions-fn #'codebuddy-emash)

(provide 'codebuddy-emash)
;;; codebuddy-emash.el ends here
