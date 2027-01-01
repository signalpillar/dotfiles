---
type: Architecture
title: "The sp-agentic layer"
description: "How the sp-agentic Spacemacs layer runs Claude, Codex and OpenCode, and why it is a vendored subset."
tags: [emacs, spacemacs, agents, acp]
status: stable
sources:
  - id: dot-emacs-d-private-sp-agentic-packages-el
    resource: /dot_emacs.d/private/sp-agentic/packages.el
  - id: dot-emacs-d-private-sp-agentic-funcs-el
    resource: /dot_emacs.d/private/sp-agentic/funcs.el
  - id: dot-emacs-d-private-sp-agentic-config-el
    resource: /dot_emacs.d/private/sp-agentic/config.el
  - id: dot-spacemacs-d-init-el
    resource: /dot_spacemacs.d/init.el
  - id: mise
    resource: /dot_config/mise/config.toml
---

# The `sp-agentic` layer

`SPC $ A s s` opens a picker with Claude, Codex and OpenCode.
The selected agent runs in a native Emacs buffer through `agent-shell`.
The layer `README.org` lists the install steps and all keys.

## Decisions

| Decision | Reason |
|---|---|
| Vendor a subset of `vv111y/spacemacs-agentic` | The upstream layer is thin and young. The packages hold most of the value, and they still update from MELPA. |
| Install only `agent-shell` and `acp` | `ai-code` adds a second menu system. `agent-review` has no recent work. Add `agent-recall` when you need transcript search. |
| Install the adapters with mise | A global npm install belongs to one Node version, so a Node update can remove it. |
| Keep data in `~/.local/state/agent-shell/` | Transcripts can contain private text. The `agent-shell` default writes them into each project. |
| Add a path hash to the project directory | Two projects can have the same directory name. |
