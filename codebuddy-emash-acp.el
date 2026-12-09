;;; codebuddy-emash-acp.el --- ACP JSON-RPC stdio client for codebuddy-emash -*- lexical-binding: t; -*-

;; Author: codebuddy-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1") (emash-core "0.1.0"))
;; Keywords: tools, ai, acp

;;; Commentary:
;; Thin JSON-RPC 2.0 client over stdio for `codebuddy --acp'.
;; Owns subprocess lifecycle, NDJSON framing, request/response correlation,
;; `session/update' routing, `session/request_permission' and
;; `elicitation/create' dispatch.
;;
;; CodeBuddy-specific protocol facts (verified against v2.190.0):
;; - `session/list' does NOT exist (-32601); the session list is disk-backed.
;; - `initialize' returns `agentCapabilities' and `authMethods' but no `agentInfo'.
;; - `session/load' replays history via `session/update' notifications and its
;;   result carries no `sessionId'.
;; - Non-`session/update' notifications (`_codebuddy.ai/command',
;;   `_codebuddy.ai/modResidentInvalidate') must be ignored, not errors.
;; - Boolean config options require a `type: "boolean"' field on write.
;; - Errors may carry localized `data.displayMsg.{zh,en,zh-hant}'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emash-core)

(defcustom codebuddy-emash-executable "codebuddy"
  "Path or command name of the CodeBuddy Code CLI binary."
  :type 'string
  :group 'emash)

(defcustom codebuddy-emash-acp-args '("--acp")
  "Arguments passed to `codebuddy-emash-executable' when starting ACP."
  :type '(repeat string)
  :group 'emash)

(defcustom codebuddy-emash-extra-args nil
  "Extra flags appended to `codebuddy-emash-acp-args'.
For example (\"--permission-mode\" \"auto\") or (\"--model\" \"hy4std\")."
  :type '(repeat string)
  :group 'emash)

(defcustom codebuddy-emash-acp-environment nil
  "Extra environment variables for the ACP subprocess, as a list of strings.
Each entry is \"NAME=VALUE\".  Useful for auth variables such as
\"CODEBUDDY_API_KEY=...\"."
  :type '(repeat string)
  :group 'emash)

(defcustom codebuddy-emash-error-language 'zh
  "Preferred language for localized ACP error `displayMsg' text.
Falls back through `en' and `zh-hant' when the preferred key is absent."
  :type '(choice (const :tag "Chinese (simplified)" zh)
                 (const :tag "English" en)
                 (const :tag "Chinese (traditional)" zh-hant))
  :group 'emash)

(cl-defstruct (codebuddy-emash-acp-conn (:constructor codebuddy-emash-acp--make-conn))
  "Live or mocked connection to a `codebuddy --acp' server."
  cwd
  process
  (partial "")
  (next-id 0)
  (pending (make-hash-table :test 'equal))
  (initialized nil)
  (initializing nil)
  (init-waiters nil)
  capabilities
  agent-info
  auth-methods
  protocol-version
  (session-handlers (make-hash-table :test 'equal))
  permission-handler
  elicitation-handler
  notification-handler
  stderr-buffer
  (closed nil)
  send-fn)

(defvar codebuddy-emash-acp--connections (make-hash-table :test 'equal)
  "ACP connections keyed by normalized working directory.")

(defun codebuddy-emash-acp--cwd-key (cwd)
  "Return the canonical connection key for CWD."
  (file-name-as-directory (expand-file-name (or cwd default-directory))))

(defun codebuddy-emash-acp--forget-connection (conn)
  "Remove CONN from the per-directory connection registry."
  (when (codebuddy-emash-acp-conn-p conn)
    (let ((cwd (codebuddy-emash-acp-conn-cwd conn)))
      (when (and cwd
                 (eq conn (gethash cwd codebuddy-emash-acp--connections)))
        (remhash cwd codebuddy-emash-acp--connections)))))

(defun codebuddy-emash-acp-live-p (conn)
  "Return non-nil when CONN is open and able to accept requests."
  (and (codebuddy-emash-acp-conn-p conn)
       (not (codebuddy-emash-acp-conn-closed conn))
       (or (functionp (codebuddy-emash-acp-conn-send-fn conn))
           (let ((proc (codebuddy-emash-acp-conn-process conn)))
             (and (processp proc) (process-live-p proc))))))

(defun codebuddy-emash-acp--send-raw (conn obj)
  "Serialize OBJ as a single NDJSON line and write it to CONN."
  (unless (codebuddy-emash-acp-live-p conn)
    (error "ACP connection is not live"))
  (let ((line (concat (json-serialize obj) "\n"))
        (send-fn (codebuddy-emash-acp-conn-send-fn conn)))
    (if (functionp send-fn)
        (funcall send-fn line)
      (process-send-string (codebuddy-emash-acp-conn-process conn) line))))

(defun codebuddy-emash-acp-request (conn method params callback)
  "Send JSON-RPC request METHOD with PARAMS on CONN.
CALLBACK is called as (CALLBACK OK RESULT-OR-ERROR)."
  (if (not (codebuddy-emash-acp-live-p conn))
      (progn
        (when (functionp callback)
          (funcall callback nil '((message . "ACP connection is closed"))))
        nil)
    (let* ((id (cl-incf (codebuddy-emash-acp-conn-next-id conn)))
           (payload `((jsonrpc . "2.0")
                      (id . ,id)
                      (method . ,method)
                      (params . ,(or params (make-hash-table :test 'equal))))))
      (when (functionp callback)
        (puthash id callback (codebuddy-emash-acp-conn-pending conn)))
      (codebuddy-emash-acp--send-raw conn payload)
      id)))

(defun codebuddy-emash-acp-notify (conn method params)
  "Send JSON-RPC notification METHOD with PARAMS on CONN."
  (when (codebuddy-emash-acp-live-p conn)
    (codebuddy-emash-acp--send-raw
     conn `((jsonrpc . "2.0")
            (method . ,method)
            (params . ,(or params (make-hash-table :test 'equal)))))))

(defun codebuddy-emash-acp-respond (conn id result &optional error-obj)
  "Reply to a server-initiated request ID on CONN."
  (when (codebuddy-emash-acp-live-p conn)
    (codebuddy-emash-acp--send-raw
     conn (if error-obj
              `((jsonrpc . "2.0") (id . ,id) (error . ,error-obj))
            `((jsonrpc . "2.0") (id . ,id) (result . ,result))))))

(defun codebuddy-emash-acp-register-session (conn session-id handler)
  "Route `session/update' notifications for SESSION-ID on CONN to HANDLER."
  (when (and (codebuddy-emash-acp-conn-p conn) session-id)
    (if handler
        (puthash session-id handler (codebuddy-emash-acp-conn-session-handlers conn))
      (remhash session-id (codebuddy-emash-acp-conn-session-handlers conn)))))

(defun codebuddy-emash-acp--fail-pending (conn reason)
  "Fail all pending requests and init waiters on CONN with REASON."
  (let ((pending (codebuddy-emash-acp-conn-pending conn))
        (waiters (codebuddy-emash-acp-conn-init-waiters conn))
        (err (emash-ht "message" reason)))
    (setf (codebuddy-emash-acp-conn-init-waiters conn) nil
          (codebuddy-emash-acp-conn-initializing conn) nil)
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

(defun codebuddy-emash-acp--handle-notification (conn method params)
  "Route a non-`session/update' notification METHOD on CONN.
CodeBuddy emits vendor notifications such as `_codebuddy.ai/command' and
`_codebuddy.ai/modResidentInvalidate'.  Unknown `_meta' and unknown methods
must be ignored rather than treated as protocol errors, so with no handler
installed this is a silent no-op."
  (let ((handler (codebuddy-emash-acp-conn-notification-handler conn)))
    (when (functionp handler)
      (condition-case handler-err
          (funcall handler method params)
        (error
         (message "codebuddy-emash: notification handler error: %s"
                  (error-message-string handler-err)))))))

(defun codebuddy-emash-acp--handle-server-request (conn id method params)
  "Dispatch a server-initiated request METHOD on CONN, replying to ID."
  (cond
   ((equal method "session/request_permission")
    (let ((handler (codebuddy-emash-acp-conn-permission-handler conn)))
      (if (functionp handler)
          (condition-case handler-err
              (funcall handler conn id params)
            (error
             (message "codebuddy-emash: permission handler error: %s"
                      (error-message-string handler-err))
             (codebuddy-emash-acp-reply-permission-cancelled conn id)))
        (codebuddy-emash-acp-reply-permission-cancelled conn id))))
   ((equal method "elicitation/create")
    (let ((handler (codebuddy-emash-acp-conn-elicitation-handler conn)))
      (if (functionp handler)
          (condition-case handler-err
              (funcall handler conn id params)
            (error
             (message "codebuddy-emash: elicitation handler error: %s"
                      (error-message-string handler-err))
             (codebuddy-emash-acp-reply-elicitation-decline conn id)))
        (codebuddy-emash-acp-reply-elicitation-decline conn id))))
   (t
    (codebuddy-emash-acp-respond
     conn id nil
     `((code . -32601)
       (message . ,(format "Method %s not implemented" method)))))))

(defun codebuddy-emash-acp--handle-message (conn msg)
  "Dispatch a single decoded JSON-RPC hash-table MSG on CONN."
  (let* ((raw-id (gethash "id" msg))
         (id (unless (eq raw-id :null) raw-id))
         (raw-method (gethash "method" msg))
         (method (unless (eq raw-method :null) raw-method))
         (raw-result (gethash "result" msg))
         (result (unless (eq raw-result :null) raw-result))
         (raw-err (gethash "error" msg))
         (err (unless (eq raw-err :null) raw-err))
         (raw-params (gethash "params" msg))
         (params (unless (eq raw-params :null) raw-params)))
    (cond
     ((and method (null id))
      (if (equal method "session/update")
          (let* ((sid (emash-hash-get params "sessionId"))
                 (upd (emash-hash-get params "update"))
                 (handler (and sid
                               (gethash sid (codebuddy-emash-acp-conn-session-handlers conn)))))
            (when (functionp handler)
              (condition-case handler-err
                  (funcall handler upd params)
                (error
                 (message "codebuddy-emash: session handler error: %s"
                          (error-message-string handler-err))))))
        (codebuddy-emash-acp--handle-notification conn method params)))
     ((and method id)
      (codebuddy-emash-acp--handle-server-request conn id method params))
     (id
      (let* ((pending (codebuddy-emash-acp-conn-pending conn))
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
             (message "codebuddy-emash: RPC callback error: %s"
                      (error-message-string cb-err))))))))))

(defun codebuddy-emash-acp--handle-line (conn line)
  "Parse and dispatch one NDJSON LINE for CONN."
  (let ((trimmed (string-trim line)))
    (unless (string-empty-p trimmed)
      (condition-case err
          (let ((msg (json-parse-string trimmed :object-type 'hash-table)))
            (when (hash-table-p msg)
              (codebuddy-emash-acp--handle-message conn msg)))
        (error
         (message "codebuddy-emash: malformed ACP JSON: %s"
                  (error-message-string err)))))))

(defun codebuddy-emash-acp--process-filter (conn _proc chunk)
  "Accumulate CHUNK into CONN's line buffer and dispatch complete lines."
  (let ((buf (concat (codebuddy-emash-acp-conn-partial conn) chunk))
        (start 0))
    (while (string-match "\n" buf start)
      (let ((line (substring buf start (match-beginning 0))))
        (setq start (match-end 0))
        (codebuddy-emash-acp--handle-line conn line)))
    (setf (codebuddy-emash-acp-conn-partial conn) (substring buf start))))

(defun codebuddy-emash-acp--process-sentinel (conn _proc event)
  "Handle ACP subprocess termination EVENT on CONN."
  (unless (codebuddy-emash-acp-conn-closed conn)
    (setf (codebuddy-emash-acp-conn-closed conn) t
          (codebuddy-emash-acp-conn-initialized conn) nil)
    (codebuddy-emash-acp--fail-pending
     conn (format "ACP process exited: %s" (string-trim event)))
    (codebuddy-emash-acp--forget-connection conn)))

(cl-defun codebuddy-emash-acp-start (&key cwd permission-handler elicitation-handler)
  "Start a new `codebuddy --acp' process in CWD and return its connection."
  (unless (executable-find codebuddy-emash-executable)
    (user-error "Cannot find `%s' in PATH" codebuddy-emash-executable))
  (let* ((dir (codebuddy-emash-acp--cwd-key cwd))
         (stderr-buf (generate-new-buffer " *codebuddy-emash-acp-stderr*"))
         (conn (codebuddy-emash-acp--make-conn
                :cwd dir
                :permission-handler permission-handler
                :elicitation-handler elicitation-handler
                :stderr-buffer stderr-buf))
         (cmd (append (list codebuddy-emash-executable)
                      codebuddy-emash-acp-args
                      codebuddy-emash-extra-args))
         (proc (let ((default-directory dir)
                     (process-environment
                      (if codebuddy-emash-acp-environment
                          (append codebuddy-emash-acp-environment
                                  process-environment)
                        process-environment)))
                 (make-process
                  :name "codebuddy-emash-acp"
                  :command cmd
                  :connection-type 'pipe
                  :coding 'utf-8-unix
                  :noquery t
                  :stderr stderr-buf
                  :filter (lambda (p chunk)
                            (codebuddy-emash-acp--process-filter conn p chunk))
                  :sentinel (lambda (p ev)
                              (codebuddy-emash-acp--process-sentinel conn p ev))))))
    (setf (codebuddy-emash-acp-conn-process conn) proc)
    conn))

(defun codebuddy-emash-acp-stop (conn)
  "Gracefully close CONN and terminate its subprocess if live."
  (when (codebuddy-emash-acp-conn-p conn)
    (setf (codebuddy-emash-acp-conn-closed conn) t
          (codebuddy-emash-acp-conn-initialized conn) nil)
    (codebuddy-emash-acp--fail-pending conn "ACP connection stopped")
    (let ((proc (codebuddy-emash-acp-conn-process conn)))
      (when (and (processp proc) (process-live-p proc))
        (delete-process proc)))
    (let ((sbuf (codebuddy-emash-acp-conn-stderr-buffer conn)))
      (when (buffer-live-p sbuf)
        (kill-buffer sbuf)))
    (codebuddy-emash-acp--forget-connection conn)))

(defun codebuddy-emash-acp-initialize (conn callback)
  "Perform ACP `initialize' handshake on CONN and invoke CALLBACK."
  (cond
   ((codebuddy-emash-acp-conn-initialized conn)
    (when (functionp callback)
      (funcall callback t conn)))
   ((codebuddy-emash-acp-conn-initializing conn)
    (when (functionp callback)
      (push callback (codebuddy-emash-acp-conn-init-waiters conn))))
   (t
    (setf (codebuddy-emash-acp-conn-initializing conn) t)
    (when (functionp callback)
      (push callback (codebuddy-emash-acp-conn-init-waiters conn)))
    (codebuddy-emash-acp-request
     conn "initialize"
     `((protocolVersion . 1)
       (clientInfo . ((name . "codebuddy-emash") (version . "0.1.0")))
       (clientCapabilities . ((fs . ((readTextFile . :false)
                                     (writeTextFile . :false))))))
     (lambda (ok res)
       (let ((waiters (nreverse (codebuddy-emash-acp-conn-init-waiters conn))))
         (setf (codebuddy-emash-acp-conn-initializing conn) nil
               (codebuddy-emash-acp-conn-init-waiters conn) nil)
         (if ok
             (progn
               (setf (codebuddy-emash-acp-conn-initialized conn) t
                     (codebuddy-emash-acp-conn-capabilities conn)
                     (emash-hash-get res "agentCapabilities")
                     ;; CodeBuddy sends no `agentInfo'; this stays nil.
                     (codebuddy-emash-acp-conn-agent-info conn)
                     (emash-hash-get res "agentInfo")
                     (codebuddy-emash-acp-conn-auth-methods conn)
                     (emash-hash-get res "authMethods")
                     (codebuddy-emash-acp-conn-protocol-version conn)
                     (emash-hash-get res "protocolVersion"))
               (dolist (cb waiters)
                 (funcall cb t conn)))
           (dolist (cb waiters)
             (funcall cb nil res)))))))))

(cl-defun codebuddy-emash-acp-ensure (callback &key cwd permission-handler elicitation-handler)
  "Ensure the ACP connection for CWD is started and initialized.
Connections are reused per normalized working directory.  CALLBACK receives
`(OK CONN-OR-ERROR)' as with other ACP requests."
  (let* ((dir (codebuddy-emash-acp--cwd-key cwd))
         (conn (gethash dir codebuddy-emash-acp--connections)))
    (unless (codebuddy-emash-acp-live-p conn)
      (when conn
        (codebuddy-emash-acp--forget-connection conn))
      (setq conn (codebuddy-emash-acp-start
                  :cwd dir
                  :permission-handler permission-handler
                  :elicitation-handler elicitation-handler))
      (puthash dir conn codebuddy-emash-acp--connections))
    (when (and permission-handler
               (null (codebuddy-emash-acp-conn-permission-handler conn)))
      (setf (codebuddy-emash-acp-conn-permission-handler conn)
            permission-handler))
    (when (and elicitation-handler
               (null (codebuddy-emash-acp-conn-elicitation-handler conn)))
      (setf (codebuddy-emash-acp-conn-elicitation-handler conn)
            elicitation-handler))
    (codebuddy-emash-acp-initialize conn callback)))

;;; Error formatting

(defun codebuddy-emash-acp--display-msg (data)
  "Return localized user-facing text from error DATA, or nil.
Prefers `codebuddy-emash-error-language', then `en' and `zh-hant', then any
string value present in the `displayMsg' hash."
  (let ((dm (and data (emash-hash-get data "displayMsg"))))
    (when (or (hash-table-p dm) (and (consp dm) (not (stringp dm))))
      (let* ((pref (symbol-name codebuddy-emash-error-language))
             (keys (delete-dups (append (list pref) '("zh" "en" "zh-hant")))))
        (or (cl-loop for k in keys
                     for v = (emash-hash-get dm k)
                     when (and (stringp v) (not (string-empty-p v)))
                     return v)
            (cl-loop for (_k v) in (if (hash-table-p dm)
                                       (let (acc)
                                         (maphash (lambda (k vv) (push (cons k vv) acc)) dm)
                                         acc)
                                     dm)
                     when (and (stringp v) (not (string-empty-p v)))
                     return v))))))

(defun codebuddy-emash-acp--details (data)
  "Return business-rejection detail text from error DATA, or nil."
  (let ((details (and data (emash-hash-get data "details"))))
    (cond
     ((stringp details) details)
     ((and (sequencep details) (> (length details) 0))
      (mapconcat (lambda (d) (if (stringp d) d (format "%S" d)))
                 details "; "))
     (t nil))))

(defun codebuddy-emash-acp-error-message (err)
  "Format an ACP JSON-RPC error object ERR as a readable string.
Prefers CodeBuddy's localized `data.displayMsg' over the generic `message',
which is often just \"Internal error\"."
  (cond
   ((hash-table-p err)
    (let ((data (gethash "data" err)))
      (or (codebuddy-emash-acp--display-msg data)
          (codebuddy-emash-acp--details data)
          (gethash "message" err)
          (format "code %s" (gethash "code" err "unknown")))))
   ((listp err)
    (or (codebuddy-emash-acp--display-msg (alist-get 'data err))
        (codebuddy-emash-acp--details (alist-get 'data err))
        (alist-get 'message err)
        (format "%S" err)))
   ((stringp err) err)
   (t (format "%S" err))))

;;; High-level ACP methods

(defun codebuddy-emash-acp-session-new (conn cwd callback)
  "Create a new session in CWD on CONN."
  (codebuddy-emash-acp-request
   conn "session/new"
   `((cwd . ,(expand-file-name cwd))
     (mcpServers . []))
   callback))

(defun codebuddy-emash-acp-session-load (conn session-id cwd callback)
  "Load SESSION-ID in CWD on CONN, replaying history via `session/update'.
CodeBuddy's `session/load' result carries no `sessionId'."
  (codebuddy-emash-acp-request
   conn "session/load"
   `((sessionId . ,session-id)
     (cwd . ,(expand-file-name cwd))
     (mcpServers . []))
   callback))

(defun codebuddy-emash-acp-session-resume (conn session-id cwd callback)
  "Resume SESSION-ID in CWD on CONN via `session/resume'."
  (codebuddy-emash-acp-request
   conn "session/resume"
   `((sessionId . ,session-id)
     (cwd . ,(expand-file-name cwd))
     (mcpServers . []))
   callback))

(defun codebuddy-emash-acp-session-prompt (conn session-id text callback)
  "Send TEXT prompt to SESSION-ID on CONN."
  (codebuddy-emash-acp-request
   conn "session/prompt"
   `((sessionId . ,session-id)
     (prompt . [((type . "text") (text . ,text))]))
   callback))

(defun codebuddy-emash-acp-session-cancel (conn session-id)
  "Cancel the currently running turn for SESSION-ID on CONN."
  (codebuddy-emash-acp-notify
   conn "session/cancel"
   `((sessionId . ,session-id))))

(defun codebuddy-emash-acp-set-config-option
    (conn session-id config-id value callback &optional option-type)
  "Set CONFIG-ID to VALUE for SESSION-ID on CONN.
OPTION-TYPE, when non-nil, is sent as the wire `type' field; CodeBuddy
requires it for boolean options and rejects string or numeric booleans."
  (codebuddy-emash-acp-request
   conn "session/set_config_option"
   (append `((sessionId . ,session-id)
             (configId . ,config-id)
             (value . ,value))
           (when option-type `((type . ,option-type))))
   callback))

(defun codebuddy-emash-acp-set-mode (conn session-id mode-id callback)
  "Set session permission MODE-ID for SESSION-ID on CONN."
  (codebuddy-emash-acp-request
   conn "session/set_mode"
   `((sessionId . ,session-id)
     (modeId . ,mode-id))
   callback))

(defun codebuddy-emash-acp-set-model (conn session-id model-id callback)
  "Set MODEL-ID for SESSION-ID on CONN."
  (codebuddy-emash-acp-request
   conn "session/set_model"
   `((sessionId . ,session-id)
     (modelId . ,model-id))
   callback))

(defun codebuddy-emash-acp-authenticate (conn method-id callback)
  "Run ACP `authenticate' with METHOD-ID on CONN."
  (codebuddy-emash-acp-request
   conn "authenticate"
   `((methodId . ,method-id))
   callback))

(defun codebuddy-emash-acp-reply-permission (conn request-id option-id)
  "Reply to `session/request_permission' REQUEST-ID with selected OPTION-ID."
  (codebuddy-emash-acp-respond
   conn request-id
   `((outcome . ((outcome . "selected")
                 (optionId . ,option-id))))))

(defun codebuddy-emash-acp-reply-permission-cancelled (conn request-id)
  "Reply to `session/request_permission' REQUEST-ID with cancelled outcome."
  (codebuddy-emash-acp-respond
   conn request-id
   '((outcome . ((outcome . "cancelled"))))))

(defun codebuddy-emash-acp-reply-elicitation (conn request-id result)
  "Reply to `elicitation/create' REQUEST-ID with RESULT on CONN."
  (codebuddy-emash-acp-respond conn request-id result))

(defun codebuddy-emash-acp-reply-elicitation-decline (conn request-id)
  "Reply to `elicitation/create' REQUEST-ID as declined.
Declining (rather than a -32601 error) keeps the running turn from stalling
when no elicitation UI is available."
  (codebuddy-emash-acp-respond
   conn request-id
   '((outcome . ((outcome . "decline"))))))

(provide 'codebuddy-emash-acp)
;;; codebuddy-emash-acp.el ends here
