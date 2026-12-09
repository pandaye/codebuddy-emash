;;; codebuddy-emash-session.el --- Disk session scanner for codebuddy-emash -*- lexical-binding: t; -*-

;; Author: codebuddy-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1") (emash-core "0.1.0"))
;; Keywords: tools, ai, acp

;;; Commentary:
;; CodeBuddy's ACP server has no `session/list' method (verified -32601), so
;; the session list is built by scanning on-disk transcripts under
;; `~/.codebuddy/projects/<slugified-cwd>/<sessionId>.jsonl'.
;;
;; This module is pure I/O with no ACP coupling, so the session list works even
;; when `codebuddy' is not installed or not authenticated.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emash-core)

(defcustom codebuddy-emash-sessions-root "~/.codebuddy/projects"
  "Root directory holding CodeBuddy project transcript directories."
  :type 'directory
  :group 'emash)

(defcustom codebuddy-emash-session-scan-limit 200
  "Maximum number of newest transcript files to parse per scan."
  :type 'integer
  :group 'emash)

(defcustom codebuddy-emash-session-hide-empty t
  "When non-nil, hide transcripts containing only `session-meta' lines."
  :type 'boolean
  :group 'emash)

(defcustom codebuddy-emash-session-title-width 56
  "Column width for first-user-message title previews."
  :type 'integer
  :group 'emash)

(defvar codebuddy-emash-session--cache nil
  "Alist of (ABS-PATH . (MTIME SIZE . META)) for parsed transcripts.")

(defun codebuddy-emash-session-clear-cache ()
  "Drop the transcript metadata cache."
  (setq codebuddy-emash-session--cache nil))

(defun codebuddy-emash-session--hash-get (obj key &optional default)
  "Fetch string KEY from hash-table or alist OBJ, or return DEFAULT."
  (emash-hash-get obj key default))

(defun codebuddy-emash-session--collapse (text)
  "Collapse whitespace in TEXT and trim it."
  (let ((s (replace-regexp-in-string "\\s-+" " " (or text ""))))
    (string-trim s)))

(defun codebuddy-emash-session--divider-p (text)
  "Return non-nil when TEXT is only box-drawing or rule characters."
  (and (stringp text)
       (not (string-empty-p (string-trim text)))
       (string-match-p "\\`[─-╿[:space:]]+\\'" text)))

(defun codebuddy-emash-session--first-user-preview (content)
  "Return a short preview of the first user message CONTENT, or nil.
CONTENT is the `content' array of a `message' line; only text-bearing
blocks are considered."
  (let (parts)
    (when (sequencep content)
      (seq-doseq (item content)
        (let ((type (codebuddy-emash-session--hash-get item "type"))
              (txt (codebuddy-emash-session--hash-get item "text")))
          (when (and (stringp txt)
                     (member type '("input_text" "text"))
                     (not (string-empty-p (string-trim txt))))
            (push txt parts)))))
    (let ((joined (codebuddy-emash-session--collapse
                   (mapconcat #'identity (nreverse parts) " "))))
      (unless (string-empty-p joined)
        (truncate-string-to-width joined codebuddy-emash-session-title-width
                                  nil nil "…")))))

(defun codebuddy-emash-session--inspect-file (path)
  "Return a metadata hash-table for transcript PATH, or nil when unusable.
The transcript is one JSON object per line.  A malformed line is skipped
rather than aborting the scan.

Metadata keys: \"sessionId\" \"sessionFile\" \"cwd\" \"title\"
\"updatedAt\" (epoch ms) \"_mtime\" \"_empty\"."
  (when (and (file-regular-p path) (file-readable-p path))
    (let* ((attrs (file-attributes path))
           (size (and attrs (file-attribute-size attrs)))
           (mtime (if attrs
                      (float-time (file-attribute-modification-time attrs))
                    0.0))
           (sid (file-name-base path))
           (cwd nil)
           (title nil)
           (first-prompt nil)
           (summary nil)
           (first-ts nil)
           (saw-content nil))
      (when (and size (> size 0))
        (with-temp-buffer
          (insert-file-contents path)
          (goto-char (point-min))
          (while (not (eobp))
            (let* ((bol (point))
                   (eol (line-end-position))
                   (line (string-trim
                          (buffer-substring-no-properties bol eol))))
              (unless (string-empty-p line)
                (condition-case nil
                    (let* ((entry (json-parse-string
                                   line
                                   :object-type 'hash-table
                                   :null-object :null
                                   :false-object :false))
                           (etype (codebuddy-emash-session--hash-get
                                   entry "type"))
                           (ts (codebuddy-emash-session--hash-get
                                entry "timestamp"))
                           (c (codebuddy-emash-session--hash-get
                               entry "cwd")))
                      (when (and (numberp ts) (null first-ts))
                        (setq first-ts ts))
                      (when (and (null cwd)
                                 (stringp c)
                                 (not (string-empty-p c)))
                        (setq cwd c))
                      (cond
                       ((equal etype "ai-title")
                        (setq saw-content t)
                        ;; Last `ai-title' wins: long sessions carry several.
                        (let ((t1 (codebuddy-emash-session--hash-get
                                   entry "aiTitle")))
                          (when (and (stringp t1)
                                     (not (string-empty-p (string-trim t1))))
                            (setq title (string-trim t1)))))
                       ((equal etype "summary")
                        (setq saw-content t)
                        (let ((s (codebuddy-emash-session--hash-get
                                  entry "summary")))
                          (when (and (stringp s)
                                     (not (string-empty-p (string-trim s)))
                                     (not (codebuddy-emash-session--divider-p s)))
                            (setq summary (string-trim s)))))
                       ((equal etype "message")
                        (setq saw-content t)
                        (when (and (null first-prompt)
                                   (equal (codebuddy-emash-session--hash-get
                                           entry "role")
                                          "user"))
                          (setq first-prompt
                                (codebuddy-emash-session--first-user-preview
                                 (codebuddy-emash-session--hash-get
                                  entry "content")))))
                       ((member etype '("function_call"
                                        "function_call_result"
                                        "reasoning"))
                        (setq saw-content t))))
                  (error nil))))
              (forward-line 1))))
        ;; Subagent transcripts live in <sessionId>/subagents/ and are already
        ;; excluded by not recursing; guard defensively anyway.
        (unless (string-prefix-p "agent-" sid)
          (let ((ht (make-hash-table :test 'equal)))
            (puthash "sessionId" sid ht)
            (puthash "sessionFile" (expand-file-name path) ht)
            ;; Unknown cwd must stay nil, not "": `emash-session-render' groups
            ;; by (or cwd "(unknown)") and "" is truthy in Elisp.
            (puthash "cwd" cwd ht)
            (puthash "title" (or title first-prompt summary "Untitled") ht)
            (puthash "updatedAt"
                     (if (> mtime 0.0) (* 1000.0 mtime) (or first-ts 0)) ht)
            (puthash "_mtime" mtime ht)
            (puthash "_empty" (not saw-content) ht)
            ht)))))

(defun codebuddy-emash-session--cached (path mtime size)
  "Return cached metadata for PATH when MTIME and SIZE still match."
  (let ((cell (assoc path codebuddy-emash-session--cache)))
    (when (and cell
               (equal (cadr cell) mtime)
               (equal (caddr cell) size))
      (cdddr cell))))

(defun codebuddy-emash-session--cache-put (path mtime size meta)
  "Store META for PATH keyed on MTIME and SIZE."
  (setq codebuddy-emash-session--cache
        (cons (list path mtime size meta)
              (cl-remove-if (lambda (c) (equal (car c) path))
                            codebuddy-emash-session--cache))))

(defun codebuddy-emash-session-list (&optional root)
  "Scan ROOT for CodeBuddy transcripts, newest first.
ROOT defaults to `codebuddy-emash-sessions-root'.  Returns a list of metadata
hash-tables as produced by `codebuddy-emash-session--inspect-file'.

Subdirectories are deliberately NOT recursed into: CodeBuddy stores
`<sessionId>/subagents/agent-*.jsonl' and `<sessionId>/tool-results/*.txt'
alongside session transcripts, and those must never be listed as sessions."
  (let* ((dir (expand-file-name (or root codebuddy-emash-sessions-root)))
         (cands nil)
         (out nil))
    (when (file-directory-p dir)
      (dolist (proj (directory-files dir t "\\`[^.]"))
        (when (file-directory-p proj)
          (dolist (f (directory-files proj t "\\.jsonl\\'"))
            (when (and (file-regular-p f)
                       (not (file-symlink-p f))
                       (file-readable-p f))
              (let* ((attrs (file-attributes f))
                     (size (and attrs (file-attribute-size attrs)))
                     (mtime (if attrs
                                (float-time
                                 (file-attribute-modification-time attrs))
                              0.0)))
                (when (and size (> size 0))
                  (push (list f mtime size) cands))))))))
    (setq cands
          (seq-take (sort cands (lambda (a b) (> (cadr a) (cadr b))))
                    (max 1 codebuddy-emash-session-scan-limit)))
    (dolist (c cands)
      (let* ((path (nth 0 c))
             (mtime (nth 1 c))
             (size (nth 2 c))
             (meta (or (codebuddy-emash-session--cached path mtime size)
                       (let ((m (codebuddy-emash-session--inspect-file path)))
                         (when m
                           (codebuddy-emash-session--cache-put path mtime size m))
                         m))))
        (when (and meta
                   (or (not codebuddy-emash-session-hide-empty)
                       (not (codebuddy-emash-session--hash-get meta "_empty"))))
          (push meta out))))
    (nreverse out)))

;;; Disk transcript lookup & replay conversion

(defun codebuddy-emash-session-find-file (session-id &optional root)
  "Locate the `.jsonl' transcript file for SESSION-ID under ROOT, or nil."
  (when (and (stringp session-id) (not (string-empty-p session-id)))
    (let ((dir (expand-file-name (or root codebuddy-emash-sessions-root)))
          (target (concat session-id ".jsonl"))
          (found nil))
      (when (file-directory-p dir)
        (cl-block nil
          (dolist (proj (directory-files dir t "\\`[^.]"))
            (when (file-directory-p proj)
              (let ((candidate (expand-file-name target proj)))
                (when (and (file-regular-p candidate)
                           (not (file-symlink-p candidate))
                           (file-readable-p candidate))
                  (setq found candidate)
                  (cl-return)))))))
      found)))

(defun codebuddy-emash-session--blocks-text (blocks types)
  "Concatenate text fields from BLOCKS whose `type' is in TYPES."
  (let (parts)
    (when (sequencep blocks)
      (seq-doseq (item blocks)
        (let ((type (emash-hash-get item "type"))
              (txt (emash-hash-get item "text")))
          (when (and (stringp txt)
                     (member type types)
                     (not (string-empty-p txt)))
            (push txt parts)))))
    (when parts
      (mapconcat #'identity (nreverse parts) "\n"))))

(defun codebuddy-emash-session--infer-tool-kind (name)
  "Infer normalized ACP tool kind from CodeBuddy tool NAME."
  (pcase (and (stringp name) (downcase name))
    ((or "bash" "shell" "powershell" "exec" "execute") "execute")
    ((or "read" "readfile" "read_file" "view" "view_file") "read")
    ((or "edit" "multiedit" "write" "writefile" "write_file" "replace") "edit")
    ((or "grep" "glob" "search" "find_by_name") "search")
    ((or "webfetch" "web_fetch" "websearch" "web_search" "fetch") "fetch")
    (_ "other")))

(defun codebuddy-emash-session--parse-args (raw-args)
  "Parse JSON string or hash-table RAW-ARGS into a hash-table, or nil."
  (cond
   ((hash-table-p raw-args) raw-args)
   ((and (stringp raw-args) (not (string-empty-p (string-trim raw-args))))
    (let ((parsed (ignore-errors
                    (json-parse-string raw-args
                                       :object-type 'hash-table
                                       :null-object :null
                                       :false-object :false))))
      (when (hash-table-p parsed) parsed)))
   (t nil)))

(defun codebuddy-emash-session-read-replay-events (session-id &optional root)
  "Read persisted `.jsonl' for SESSION-ID under ROOT as ACP replay updates.
Returns a chronological list of normalized `session/update' hash-tables."
  (when-let* ((path (codebuddy-emash-session-find-file session-id root)))
    (let ((events nil))
      (with-temp-buffer
        (insert-file-contents path)
        (goto-char (point-min))
        (while (not (eobp))
          (let ((line (string-trim
                       (buffer-substring-no-properties
                        (point) (line-end-position)))))
            (unless (string-empty-p line)
              (condition-case nil
                  (let* ((entry (json-parse-string line
                                                   :object-type 'hash-table
                                                   :null-object :null
                                                   :false-object :false))
                         (etype (emash-hash-get entry "type")))
                    (pcase etype
                      ("message"
                       (let ((role (emash-hash-get entry "role"))
                             (content (emash-hash-get entry "content")))
                         (cond
                          ((equal role "user")
                           (when-let* ((txt (codebuddy-emash-session--blocks-text
                                             content '("input_text" "text")))
                                       ((not (string-empty-p (string-trim txt)))))
                             (push (emash-ht
                                    "sessionUpdate" "user_message_chunk"
                                    "content" (emash-ht "type" "text" "text" txt))
                                   events)))
                          ((equal role "assistant")
                           (when-let* ((txt (codebuddy-emash-session--blocks-text
                                             content '("output_text" "text")))
                                       ((not (string-empty-p (string-trim txt)))))
                             (push (emash-ht
                                    "sessionUpdate" "agent_message_chunk"
                                    "content" (emash-ht "type" "text" "text" txt))
                                   events))))))
                      ("reasoning"
                       (when-let* ((txt (or (codebuddy-emash-session--blocks-text
                                             (emash-hash-get entry "rawContent")
                                             '("reasoning_text" "text"))
                                            (codebuddy-emash-session--blocks-text
                                             (emash-hash-get entry "content")
                                             '("reasoning_text" "text"))))
                                   ((not (string-empty-p (string-trim txt)))))
                         (push (emash-ht
                                "sessionUpdate" "agent_thought_chunk"
                                "content" (emash-ht "type" "text" "text" txt))
                               events)))
                      ("function_call"
                       (let* ((cid (or (emash-hash-get entry "callId")
                                       (emash-hash-get entry "id")
                                       "tool"))
                              (name (or (emash-hash-get entry "name") "tool"))
                              (raw-in (codebuddy-emash-session--parse-args
                                       (emash-hash-get entry "arguments")))
                              (kind (codebuddy-emash-session--infer-tool-kind name))
                              (fpath (and raw-in
                                          (or (emash-hash-get raw-in "file_path")
                                              (emash-hash-get raw-in "path")
                                              (emash-hash-get raw-in "TargetFile"))))
                              (cmd (and raw-in
                                        (or (emash-hash-get raw-in "command")
                                            (emash-hash-get raw-in "CommandLine"))))
                              (title
                               (cond
                                ((and (equal kind "execute")
                                      (stringp cmd)
                                      (not (string-empty-p cmd)))
                                 (format "`%s`"
                                         (truncate-string-to-width cmd 60 nil nil "…")))
                                ((and (stringp fpath)
                                      (not (string-empty-p fpath)))
                                 (format "%s %s" name fpath))
                                (t name)))
                              (ev (emash-ht
                                   "sessionUpdate" "tool_call"
                                   "toolCallId" cid
                                   "name" name
                                   "title" title
                                   "kind" kind
                                   "status" "in_progress")))
                         (when raw-in
                           (puthash "rawInput" raw-in ev))
                         (when (and (stringp fpath) (not (string-empty-p fpath)))
                           (puthash "locations"
                                    (vector (emash-ht "path" fpath))
                                    ev))
                         (push ev events)))
                      ("function_call_result"
                       (let* ((cid (or (emash-hash-get entry "callId")
                                       (emash-hash-get entry "id")
                                       "tool"))
                              (raw-st (emash-hash-get entry "status"))
                              (status (pcase raw-st
                                        ("completed" "completed")
                                        ("incomplete" "failed")
                                        ("cancelled" "cancelled")
                                        (_ "completed")))
                              (ev (emash-ht
                                   "sessionUpdate" "tool_call_update"
                                   "toolCallId" cid
                                   "status" status)))
                         (when-let* ((out (emash-hash-get entry "output"))
                                     ((not (eq out :null))))
                           (puthash "rawOutput" out ev))
                         (push ev events)))
                      ("ai-title"
                       (let ((t1 (emash-hash-get entry "aiTitle")))
                         (when (and (stringp t1)
                                    (not (string-empty-p (string-trim t1))))
                           (push (emash-ht
                                  "sessionUpdate" "session_info_update"
                                  "title" (string-trim t1))
                                 events))))))
                (error nil))))
          (forward-line 1)))
      (nreverse events))))

(provide 'codebuddy-emash-session)
;;; codebuddy-emash-session.el ends here
