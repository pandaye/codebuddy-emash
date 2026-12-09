# codebuddy-emash

A thin, **TUI-first** Emacs client for Tencent [CodeBuddy Code CLI](https://www.codebuddy.ai) (`codebuddy`) over the **Agent Client Protocol** (`codebuddy --acp`), built on [`emash-core`](https://github.com/pandaye/emash-core).

Requires **Emacs 28.1+** and **`emash-core`**.

## Design Goals

- **Terminal Emacs (`emacs -nw`) first**: no SVG, image, posframe, or Nerd Font PUA dependencies; shared UI, Markdown, collapsible cards, composer, and session views live in `emash-core`.
- **Thin ACP client**: talks to the local `codebuddy` binary via `codebuddy --acp` (NDJSON over stdio). All authentication, tool execution, and session persistence stay inside `codebuddy`.
- **Disk session list & replay fallback**: `codebuddy --acp` does not implement `session/list` and does not replay conversation history on `session/load`, so `codebuddy-emash-session` scans `~/.codebuddy/projects/<slug>/<sessionId>.jsonl` for the session list and hydrates replayed transcripts when opening/reloading a session.
- **Shared `emash-mode` UX**: derives `codebuddy-emash-mode` from `emash-mode`, giving consistent keybindings, input-scoped Undo, smart viewport following, waterfall permission/elicitation handling, and `M-,` xref navigation.

## Quick Start

1. Make sure `codebuddy` is installed and authenticated (`codebuddy --version`).
2. Install `emash-core` and `codebuddy-emash` with `use-package` + `:vc` (Emacs 29+):

```elisp
(use-package emash-core
  :vc (:url "https://github.com/pandaye/emash-core.git" :branch "main" :rev "main"))

(use-package codebuddy-emash
  :vc (:url "https://github.com/pandaye/codebuddy-emash.git" :branch "main" :rev "main")
  :after emash-core
  :commands (codebuddy-emash codebuddy-emash-new-session codebuddy-emash-answer-permission))
```

Or clone both manually and add to `load-path`:

```elisp
(add-to-list 'load-path "~/path/to/emash-core")
(add-to-list 'load-path "~/path/to/codebuddy-emash")
(require 'codebuddy-emash)
```

3. Run `M-x codebuddy-emash` to open the session list, or `M-x codebuddy-emash-new-session` to start chatting immediately.

## Keybindings

### Session List (`*codebuddy-emash-sessions*`)

| Key | Action |
|---|---|
| `RET` | Open / replay session (`session/load` + disk JSONL replay) |
| `c` | Create new session in the directory at point |
| `g` | Rescan `~/.codebuddy/projects` and refresh list |
| `q` | Quit window |

### Chat Buffer (`codebuddy-emash-mode`, derived from `emash-mode`)

| Key | Action |
|---|---|
| `C-c C-c` | Send prompt (or cancel when busy with empty input) |
| `C-c C-b` | Cancel running turn (`session/cancel`) |
| `C-c C-a` | Review & answer queued permission/elicitation (`M-x codebuddy-emash-answer-permission` globally) |
| `C-c C-t` | Toggle per-chat auto-approve (`off` ↔ `all-safe`; `C-u C-c C-t` picks `off`/`rules`/`all-safe`/`all`) |
| `C-c C-m` | Switch model (`configId: "model"`) |
| `C-c C-e` | Switch thinking effort (`configId: "thought_level"`) |
| `C-c C-p` | Switch permission mode (`configId: "mode"`) |
| `C-c C-o` | Pick & update any config option (`sandbox`, `multitask`, etc.) |
| `C-c C-l` | Open session list |
| `C-c C-r` | Reload current session (`C-u C-c C-r` loads full history without trimming) |
| `C-c >` | Jump to composer bottom |
| `M-p` / `M-n` | Recall previous / next prompt |
| `TAB` | Complete `/` commands or `@` workspace files (or toggle fold on card header) |
| `RET` | Toggle fold on card header, or open `file://` link (`M-,` returns) |
| `o` | On a tool card header with a file location, open the file (`M-,` returns) |

## Architecture

```text
codebuddy-emash/
├── codebuddy-emash-acp.el       # JSON-RPC 2.0 stdio transport (`codebuddy --acp')
├── codebuddy-emash-session.el   # Disk session scanner & JSONL replay parser
├── codebuddy-emash.el           # Entrypoint, `codebuddy-emash-mode' (`emash-mode'), ACP mapping
├── test/codebuddy-emash-test.el # Offline ERT unit tests against `emash-core' (mocked ACP)
└── scripts/verify.sh            # Byte-compile, clean-load, and ERT test gate
```

## Verification (Offline)

```sh
bash scripts/verify.sh
```
