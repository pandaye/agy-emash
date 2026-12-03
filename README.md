# agy-emash

A thin, **TUI-first** Emacs client for [Antigravity CLI](https://antigravity.google) (`agy`) over the official **Agent Client Protocol** (`agy acp --stdio`).

Requires **Emacs 28.1+** with **zero third-party Emacs package dependencies**.

## Design Goals

- **Terminal Emacs (`emacs -nw`) first**: no SVG, image, posframe, or Nerd Font PUA dependencies; clean Unicode/ASCII fallbacks (`│`, `●`, `✶`, `▸`/`▾`), native `completing-read`, and standard `completion-at-point`.
- **Thin client**: talks exclusively to the unmodified local `agy` binary via `agy acp --stdio`. All authentication, session persistence, and agent execution stay inside `agy`.
- **Keyboard-centric UX** (inspired by `dsh-emacs`):
  - Input-scoped Undo (transcript writes never pollute `buffer-undo-list`)
  - Typing from the read-only transcript automatically jumps to the `❯ ` composer
  - Viewport following that never yanks you down while reading older history
  - Collapsible thinking & tool call cards (`RET`/`TAB`) with `M-,` xref return navigation

## Quick Start

1. Make sure `agy` is installed and authenticated (`agy --help` / `agy acp --login`).
2. Install with `use-package` + `:vc` (Emacs 29+):

```elisp
(use-package agy-emash
  :vc (:url "https://github.com/pandaye/agy-emash.git" :branch "main" :rev "main")
  :commands (agy-emash agy-emash-new-session agy-emash-usage))
```

Or clone manually and add to `load-path`:

```elisp
(add-to-list 'load-path "~/path/to/agy-emash")
(require 'agy-emash)
```

3. Run `M-x agy-emash` to open the session list, or `M-x agy-emash-new-session` to start chatting immediately.

## Keybindings

### Session List (`*agy-emash-sessions*`)

| Key | Action |
|---|---|
| `RET` | Open / replay session (`session/load`) |
| `c` | Create new session in the directory at point |
| `u` | View account quota (`agy usage --json`) |
| `g` | Refresh session list (`session/list`) |
| `q` | Quit window |

### Chat Buffer (`agy-emash-mode`)

| Key | Action |
|---|---|
| `C-c C-c` | Send prompt (or cancel when busy with empty input) |
| `C-c C-b` | Cancel running turn (`session/cancel`) |
| `C-c C-a` | Review & answer queued permission prompt (`M-x agy-emash-answer-permission` globally) |
| `C-c C-t` | Toggle per-chat auto-approve (`off` ↔ `all-safe`; `C-u C-c C-t` picks `off`/`rules`/`all-safe`/`all`) |
| `C-c C-m` | Switch model (`configId: "model"`) |
| `C-c C-e` | Switch thinking level (`configId: "thought_level"`) |
| `C-c C-p` | Switch permission mode (`default` / `accept-edits` / `auto` / `plan`) |
| `C-c C-l` | Open session list |
| `C-c C-r` | Reload current session (`C-u C-c C-r` loads full history without trimming) |
| `C-c C-u` | View account quota (`agy usage --json`) |
| `C-c >` | Jump to composer bottom |
| `M-p` / `M-n` | Recall previous / next prompt |
| `TAB` | Complete `/` commands or `@` workspace files (or toggle fold on card header) |
| `RET` | Toggle fold on card header, or open `file://` link (`M-,` returns) |
| `o` | On a tool card header with a file location, open the file (`M-,` returns) |

## Architecture

```text
agy-emash/
├── agy-emash-acp.el       # JSON-RPC 2.0 stdio transport (`agy acp --stdio`)
├── agy-emash-ui.el        # TUI faces, atomic collapsible fragments, xref navigation
├── agy-emash-markdown.el  # Terminal-safe Markdown highlighter & clickable links
├── agy-emash-render.el    # ACP `session/update` renderer & mode-line status
├── agy-emash-input.el     # `❯ ` composer, history, CAPF (`/` & `@`), permission prompts
├── agy-emash-session.el   # Session list buffer grouped by workspace
├── agy-emash.el           # Entrypoint, `agy-emash-mode`, and interactive commands
├── test/agy-emash-test.el # 100% offline ERT unit tests (mocked ACP)
└── scripts/verify.sh      # Byte-compile, clean-load, and ERT test gate
```

## Verification (Offline)

All unit tests run completely offline using mocked ACP connections and recorded protocol shapes (no `agy` subprocess or network calls):

```sh
bash scripts/verify.sh
```
