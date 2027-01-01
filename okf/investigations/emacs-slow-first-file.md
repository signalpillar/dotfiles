---
type: Investigation
title: "The first Clojure file opened slowly in a new Emacs"
description: "Why the first Clojure file took seconds to show, and how the config loads CIDER, LSP clients and Copilot later or not at all."
tags: [emacs, spacemacs, clojure, lsp-mode, performance]
status: stable
sources:
  - id: dot-spacemacs-d-init-el
    resource: /dot_spacemacs.d/init.el
---

# The first Clojure file opened slowly in a new Emacs

The file was small, and the second open took 0.03 s.
The first open loaded 136 packages and started 6 programs before the file showed.

## Causes and changes

| Cause | Change in `user-config` |
|---|---|
| `clojure-mode` loaded all of CIDER through two CIDER autoloads and a hook | CIDER loads on the first CIDER command. After a REPL connection, `cider-auto-mode` turns on `cider-mode`. |
| `lsp-mode` loaded every client in `lsp-client-packages` | The list has only the languages in use. |
| Copilot started its server in each code file | The hook is removed before the first file. The old code removed it after Copilot loaded, which was too late. |
| A file outside Git was checked against each version control backend | `vc-handled-backends` is `(Git)`. |
| The first code file loaded yasnippet, smartparens and company | They load one at a time while Emacs is idle after startup. |

## Result

Median of 4 alternating runs of `emacs -nw`, from the key press to the text on the terminal:

| | Before | After |
|---|---|---|
| File text shows | 3.7 s | 0.6 s |
| LSP is ready or asks for a project | 6.3 s | 0.7 s |
| Packages loaded during the open | 136 | 19 |
| Programs started during the open | 6 | 0 |

High system load makes the times longer, so compare the package and program counts first.

## Maintain

- When you use a new LSP language, add its client to `lsp-client-packages`.
- LSP does not watch `.claude/worktrees`, because agent worktrees are copies of the repository.
- If Emacs asks to watch thousands of directories, check the LSP root first.
  A parent folder of many projects in the LSP session becomes the root of each one.
  Remove it with `M-x lsp-workspace-folders-remove`.
- When a CIDER update adds an autoload for `clojure-mode`, the open is slow again.
  Look for `with-eval-after-load 'clojure-mode` in `cider-autoloads.el`.
- To use Copilot in a buffer, run `M-x copilot-mode`.
