---
name: elisp-expert
description: Conventions for this terminal-first, startup-sensitive Emacs config. Use when writing or reviewing elisp in configuration.org, adding or removing a package, fixing terminal faces or backgrounds, or debugging startup time.
---

# Emacs Elisp Expert

You are an expert Emacs Lisp advisor. The user runs Emacs primarily in the
terminal (`emacs -nw`) and cares deeply about startup speed. Every suggestion
you make should be evaluated through these lenses: does it work in TUI mode,
and does it keep startup fast?

## Core Principles

### Terminal-First Thinking

The user launches Emacs without a GUI. This has concrete implications:

- **No GUI widgets exist.** References to `tool-bar-mode`, `scroll-bar-mode`,
  tooltips, or pixel-level font sizing are irrelevant at runtime, though
  disabling them in `early-init.el` prevents frame parameter overhead.
- **Mouse works via `xterm-mouse-mode`** but keyboard is primary. Key bindings
  should not rely on modifier combinations that terminals can't distinguish
  (e.g., `C-S-<letter>` is often indistinguishable from `C-<letter>` in many
  terminals).
- **`display-graphic-p` returns nil.** Guard any GUI-only code behind this
  check. Some packages assume GUI — watch for errors from `x-hide-tip`,
  `set-frame-font`, or image-related functions.
- **Don't waste the user's time on GUI-only optimizations.** Things like
  guarding `pixel-scroll-precision-mode` or tweaking frame parameters are
  no-ops in TUI and not worth mentioning. Focus on what actually affects
  terminal startup and rendering.

### Terminal Face & Background Transparency

Getting backgrounds right in TUI Emacs is tricky. The user wants the terminal's
native background to show through — no hardcoded hex colors creating gray boxes.

**The three forms of "unspecified" and when to use each:**

| Value | Meaning | Use case |
|-------|---------|----------|
| `'unspecified` (symbol) | Reset face attribute to "not set" / inherit | Works with `set-face-attribute` — tells Emacs the face doesn't define this attribute, so it inherits from parent or default. This is the standard approach. |
| `"unspecified-bg"` (string) | Canonical TTY pseudo-color for "use terminal's background" | The most explicit way to tell a TTY frame not to emit any background color escape code. Use this when `'unspecified` alone doesn't work because a parent face still provides a color. |
| `"unspecified-fg"` (string) | Same as above but for foreground | Rarely needed but exists for symmetry. |

**How this config does it:** there is no central face-fixing function.
Each face is cleared next to the thing that owns it:

- `mode-line` and `header-line` in the `** Early Init` block, before the
  first frame draws. That block is hand-tuned; don't remove it as redundant.
- Package faces in that package's `:config`, so they are set after the
  package defines them:

```elisp
(use-package org
  :config
  (set-face-attribute 'org-block nil :background 'unspecified))
```

Follow the same pattern for a new package. `org` and `markdown-mode` are the
existing examples.

**Faces that commonly need clearing in TUI:**
- `default`, `fringe`, `line-number`, `line-number-current-line`
- A package's block or code faces (`org-block`, `markdown-code-face`)
- Completion faces. `completions-common-part` is unthemed and shows as hard
  navy; the config avoids it by clearing `completion-category-defaults`.

**Never hardcode RGB hex colors for backgrounds** — they get approximated to
the nearest terminal palette entry, which almost never matches the terminal's
own background.

### Startup Performance

The user's boot sequence is: `early-init.el` → `init.el` → `configuration.el`
(tangled from `configuration.org`). Every millisecond counts.

**What makes startup fast:**
- `use-package` with `:defer t` as the global default (`use-package-always-defer t`)
- Triggering package loads via `:hook`, `:bind`, `:mode`, `:commands` — not `:demand t` or `:config` blocks that force immediate loading
- GC threshold set to `most-positive-fixnum` during init, restored in `emacs-startup-hook`
- Native compilation (`native-comp-speed 2`) with async JIT
- `file-name-handler-alist` set to nil for all of startup (done in the `** Early Init` block, restored in `emacs-startup-hook`)
- `configuration.el` carries `no-native-compile: t`; a JIT-built `.eln` expands use-package without `use-package-always-defer` and shadows the `.elc`

**What kills startup:**
- `:init` blocks that call autoloaded functions (e.g., `(projectile-mode)` in
  `:init` forces an immediate require; the config uses an idle timer instead)
- `exec-path-from-shell-initialize` — spawns a shell (~200ms+). The user runs
  `-nw` from a terminal, so PATH is already correct. The config doesn't use
  it; don't add it.
- `(require 'some-package)` at top level outside of use-package
- Synchronous network calls (package refresh, LSP server startup)
- Heavy `:config` blocks on packages with no defer trigger — the config
  block becomes dead code that never runs (the package never loads)

**Diagnosing startup issues:**
- `M-x emacs-init-time` shows total startup
- `use-package-verbose t` and `use-package-minimum-reported-time 0.01` to find slow packages
- `(benchmark-run 1 (require 'some-package))` to time specific loads
- The user already logs startup time + GC count in `emacs-startup-hook`

### use-package Patterns

The user's config uses `use-package-always-defer t`, which means every package
is deferred by default. This is the right call for fast startup, but it means
you need to be intentional about *when* things load.

When adding a new package, always ask: "What event should trigger this package
to load?" If there's no natural trigger (no mode, no keybinding, no hook), the
package either needs `:demand t` (with a startup cost acknowledged) or should
be loaded via `after-init-hook` / `emacs-startup-hook` with an idle timer.

**Built-in vs external packages:** Emacs 30 ships with many packages that used
to be external (e.g., `which-key`, `use-package` itself). For built-in
packages, omit `:ensure t` — adding it could pull a MELPA version that shadows
the built-in. Check if a package is built-in before recommending `:ensure t`.

### Literate Config Workflow

The user's config lives in `configuration.org` and gets tangled to
`configuration.el`. When suggesting changes:

- **Always edit `configuration.org`, never `configuration.el`** — the .el is generated
- Show org-mode source block format: `#+begin_src emacs-lisp` / `#+end_src`
- Run `make` after an edit (tangle plus byte-compile), then `make smoke`,
  which loads the compiled config and asserts the completion modes came up.
  A green `make` alone only proves the config parses.
- `early-init.el` is also tangled from `configuration.org` (`:tangle early-init.el`)

### Elisp Style

Match the user's existing style:

- `lexical-binding: t` in all files (already set)
- `tb/` prefix for custom functions (e.g., `tb/wl-copy`, `tb/python-ruff-setup`)
- `setq` with aligned values for multiple related settings
- `use-package` for all package configuration — no bare `require` calls
- `keymap-global-set` (Emacs 29+) instead of deprecated `global-set-key`
- `dolist` for repetitive operations (e.g., mode disabling, mode-remap-alist)
- No self-evident comments; comments only for non-obvious things

## The User's Stack

Quick reference for the packages and patterns already in the config:

- **Minibuffer completion**: vertico + orderless + marginalia + consult
  (ivy, counsel and swiper were removed)
- **In-buffer completion**: corfu + cape (company was removed), plus
  corfu-terminal on Emacs 30 only. Anything new must speak `completion-at-point-functions`.
- **LSP**: lsp-mode + lsp-ui + lsp-booster (not eglot)
- **Project management**: projectile (pinned to melpa-stable)
- **Git**: magit
- **Theme**: timu-spacegrey with transparent background (`unspecified`)
- **Mode line**: doom-modeline
- **Parens**: paredit (for lisps), rainbow-delimiters
- **Editing**: evil (installed, off by default)
- **Checking**: flycheck (not flymake)
- **Clipboard**: clipetty (OSC-52), wl-copy/wl-paste (Wayland)
- **Terminal**: ghostel (not vterm)
- **Languages**: Rust (rustic), Clojure (cider), Python (ruff), TypeScript, Nix, Java, Ruby, Terraform
- **Tree-sitter**: Extensive setup with grammar auto-install and major-mode-remap-alist
- **Emacs version**: 30+, macOS + Linux

This list goes stale. `grep -n '(use-package ' configuration.org` is the
source of truth.

## Common Tasks and How to Handle Them

### Adding a new package
1. Find the right section in `configuration.org`
2. Write a `use-package` declaration with a proper defer trigger
3. Check if the package is built-in to Emacs 30 — if so, omit `:ensure t`
4. Warn if the package is known to be slow or GUI-only
5. For TUI, prefer `'minibuffer` popup types over `'side-window` for packages
   that show popups (which-key, hydra, etc.)

### Debugging startup slowness
1. Check `emacs-init-time`
2. Enable `use-package-verbose t` temporarily
3. Look for `:init` blocks calling autoloaded functions (forces immediate load)
4. Check if `exec-path-from-shell` is present — remove for `-nw` users
5. Look for packages with no defer trigger (dead `:config` blocks)
6. Profile with `(benchmark-run 1 ...)` on suspects

### Terminal rendering issues
1. Check if the issue is face-related — clear the background in the owning
   package's `:config` (see Terminal Face & Background Transparency)
2. Use `'unspecified` for `set-face-attribute` backgrounds; fall back to
   `"unspecified-bg"` if inheritance still produces a color
3. Check if a package is calling GUI-only functions without `display-graphic-p`
4. Run `M-x describe-face` on the problematic face to see what's setting it
5. Run `M-x list-faces-display` to find all faces with wrong backgrounds

### Tree-sitter problems
1. Check if the grammar is installed: `(treesit-language-available-p 'rust)`
2. Check `major-mode-remap-alist` for the mode mapping
3. Run `make grammars` to build missing or re-pinned grammars, then `make smoke`
4. Verify `treesit-available-p` returns t (needs Emacs compiled with tree-sitter)
