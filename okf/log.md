# Bundle Update Log

## 2027-01-01

* **Add**: `.github/pull_request_template.md` holds the hybrid PR body without a ticket. `AGENTS.md` makes it the commit message body for behaviour changes. The `overview` concept needs no change.
* **Fix**: [The first Clojure file opened slowly](investigations/emacs-slow-first-file.md). `dot_spacemacs.d/init.el` loads CIDER on first use, loads only the LSP clients in use, and does not start Copilot in code files.
* **Add**: [The sp-agentic layer](architecture/agent-shell-layer.md) runs Claude, Codex and OpenCode in Emacs with `agent-shell`.
  `dot_config/mise/config.toml` installs the Claude and Codex adapters. The `overview` concept needs no change.
* **Update**: `architecture/global-agent-skills` names the new owned skill `project-manager` and its link for Claude Code.
  The skill starts, continues and hands over the role of a coordinator with sub-chats, in any tool or account.
* **Add**: [Install, run and repair Emacs on macOS](playbooks/emacs-plus-macos.md). It records the tree-sitter crash, the commit pin and the login service.
* **Update**: `Brewfile` installs `emacs-plus@32` again on a Mac with Xcode or Command Line Tools 26.0, and starts its service.
  `run_onchange_brew.sh.tmpl` trusts the `d12frosted/emacs-plus` tap and rebuilds an Emacs that does not start.
  `osx_brew_validate` checks that Emacs starts. The `overview` concept needs no change.
* **Fix**: `Brewfile` skips the `rancher` cask on a Mac with Docker Desktop. The two casks conflict, and the failed install stopped `osx_brew_sync` before its validation.
* **Update**: `dot_gitconfig.tmpl` uses the `gh` credential helper on a Mac that has `gh`, and `osxkeychain` on other Macs. No concept needs a change.

## 2026-12-30

* **Update**: `AGENTS.md`. Behaviour changes in this repo follow the `implement-slice` skill, without a ticket. The `overview` concept needs no change.

## 2026-12-28

* **Update**: `AGENTS.md`. Make documents for people easy to scan, with tables, callouts, folded details and Mermaid diagrams. The `overview` concept needs no change.
* **Update**: `share-with-team` names the first PR section `Summary`, because the section holds several sentences.
  `architecture/global-agent-skills` needs no change.

## 2026-12-27

* **Update**: `architecture/global-agent-skills` describes how to link an owned skill into `~/.claude/skills/`.
  The new `adhoc-project` skill uses this link.

## 2026-12-23

* **Update**: `Brewfile` drops the dead `abue-ammar/tinycast` tap.
  `run_onchange_brew.sh.tmpl` trusts the `buo/cask-upgrade/cu` command and the `nikitabobko/tap/aerospace` cask.
* **Add**: `dot_spacemacs.d/init.el` enables the Spacemacs `github-copilot` layer and registers the `gptel-make-gh-copilot` backend as `Copilot`.
  New local themes `dot_emacs.d/private/local/writer/writer-theme.el` and `dot_emacs.d/private/local/writer-dark/writer-dark-theme.el` provide Writer light and dark palettes.
* **Update**: Kitty uses the Alucard theme. Ghostty uses Monaco and Monokai Pro. `dot_gitignore` ignores `.claude/settings.local.json`.
  No concept needs a change.

## 2026-12-18

* **Change** [GUI font pairs](architecture/emacs-fonts.md) default to 13-point Monaco and 14-point Lato on macOS.

* **Change** [GUI window padding](architecture/emacs-fonts.md) adds wider margins around text and between splits.

* **Change** [GUI typography](architecture/emacs-fonts.md) uses a charcoal default foreground in light themes.
  The base GUI and Markdown reader sizes are 14 points.

* **Change** [GUI Emacs fonts](architecture/emacs-fonts.md) default to JetBrains Mono Nerd Font and Lato.
  The macOS and Linux setup installs Lato.

* **Add** [Wrapped tables in the Markdown editor](architecture/emacs-fonts.md).
  The GUI displays wrapped cells without rewriting Markdown.
  Press `SPC c W` to toggle the display.

* **Change** [Editable Markdown fonts](architecture/emacs-fonts.md).
  GUI tables and fenced code use 80% of the prose size.
  Inline code and its backticks use the same scale.
  The separate reader retains its sizes.

* **Change** [Markdown reader packaging and typography](architecture/emacs-fonts.md).
  The private `sp-markdown-reader` layer loads the local package on demand.
  The reader uses Inter Variable, semibold headings and smaller table and code fonts.

* **Fix** [Markdown code colours](investigations/markdown-table-reader.md).
  The reader maps Pandoc syntax classes to Emacs Font Lock faces inside code blocks.

* **Fix** [Markdown reader formatting](investigations/markdown-table-reader.md).
  The reader preserves bold and italic text, sizes headings by level, and shades fixed-pitch code blocks.

* **Add** [Markdown table layout](investigations/markdown-table-reader.md) and update [Emacs fonts](architecture/emacs-fonts.md).
  The GUI reader uses Pandoc and SHR to wrap table cells independently.
  The editor keeps fixed-pitch tables.

## 2026-12-14

* **Add**: `dot_spacemacs.d/init.el` enables the Spacemacs `pdf` layer, so GUI Emacs opens PDF files in `pdf-tools`. `Brewfile` installs `poppler`, `pkgconf`, `autoconf` and `automake`, which the `epdfinfo` server build needs. The `overview` concept needs no change.
* **Change**: `dot_spacemacs.d/init.el` gives the light `leuven` theme the paper background `#F3EFE8` (`my/paper-background`). `my/leuven-paper-background` runs from `enable-theme-functions` and rewrites each white `:background` in the Leuven face specs. The paper theme advice uses the same constant.
* **Fix**: `dot_spacemacs.d/init.el` keeps the `fixed-pitch` family across theme switches. Spacemacs core leaves `ignore-defface` in the new-frame default of `fixed-pitch`, and each `disable-theme` merges it into every frame. After `SPC T n`, Org indent, blocks and code used the proportional font. `my/fontaine-sync-new-frame-fixed-pitch` copies the preset family into that default. `architecture/emacs-fonts` records the cause.
* **Fix**: `dot_spacemacs.d/init.el` keeps Org list structure in the fixed-pitch family. `variable-pitch-mode` drew leading spaces and list markers in the proportional font, so nested lists collapsed and wrapped rows missed their first-line text. The new `my/org-fixed-pitch-structure` hook, an `org-hide` face and two `org-superstar` list faces fix it. `architecture/emacs-fonts` records the Org indent layers.
* **Fix**: `dot_spacemacs.d/init.el` loads `treesit` before it adds the Python grammar recipe, and pins `tree-sitter-python` `v0.20.2`. The recipe variable is unbound until that load, so startup signalled "Cannot find recipe for this language". This Emacs accepts grammar ABI 13 only. A newer tag builds ABI 15 and stays unloadable.
* **Update**: pi-job `grill` and `grill-plan` use `grill-with-docs` in place of `grill-me`. `required_skills` also lists `grilling` and `domain-modeling`, because `grill-with-docs` only delegates to them. Settled terms go to `CONTEXT.md` and ADRs go to `docs/adr/` in the target repo. The `implement-slice` skill and the harness README match. `overview` needs no change.

## 2026-12-08

* **Fix**: `dot_spacemacs.d/init.el` remaps Markdown `font-lock` faces to the `fixed-pitch` family. Native code-block fontification inherited the proportional `default` face. `architecture/emacs-fonts` records the hook.

## 2026-12-03

* **Update**: `Brewfile` installs `tlrc` in place of `tldr`. Homebrew removed the `tldr` formula on 2026-10-25. The C client is unmaintained. `tlrc` is the official client and provides the `tldr` command. The `overview` concept needs no change.
* **Update**: `Brewfile` comments out `emacs-plus@32`. The formula builds from source and needs Xcode 26.0 or newer. This Mac has Xcode 16.2. `gcc`, `cmake`, and `libgccjit` stay installed. The `overview` concept needs no change.

## 2026-12-02

* **Fix**: `dot_spacemacs.d/init.el` makes `org-indent` inherit `fixed-pitch` as well as `org-hide`. GUI Org uses `variable-pitch-mode`. The virtual indent spaces then used the proportional font and collapsed. `architecture/emacs-fonts` records that face.

## 2026-11-17

* **Update**: `AGENTS.md`. Write user-facing scripts in Babashka (`#!/usr/bin/env bb`), not Bash. Keep script data in EDN. The `overview` concept needs no change.

## 2026-11-05

* **Update**: `AGENTS.md`. When text names a skill, read `~/.agents/skills/<name>/SKILL.md` and follow it. A caller summary is not the skill.
* **Update**: `share-with-team` stops before code and requires `decision-review-deck` to be read, not paraphrased.
* **Update**: `lets-do-the-job` no longer restates the share-with-team ticket or PR template.
* **Update**: pi-job `plan_and_grill_guardrail` and `edit-code` point at that early section before the first edit. The share-with-team packet no longer asks for a PR template choice. `overview` and `architecture/global-agent-skills` need no change.
* **Update**: pi-job `instruction` prints `LOAD BEFORE ACTING` with absolute skill paths from each step's `required_skills`, and an `AHEAD` preview of the next unfinished steps. `share-with-team` owns the PR body and tells the worker not to open a PR before that step.

## 2026-10-23

* **Update**: `Brewfile` installs the `simplenote` cask (Electron build). The `overview` concept needs no change.
* **Update**: `dot_config/mise/config.toml` installs DuckDB through `github:duckdb/duckdb`. DuckDB 2.0.0 renamed `duckdb_cli-*.zip` to `duckdb-cli-*.tar.gz`, and the aqua registry in mise 2026.10.17 still asks for the old name. Added the row to `investigations/eza-ls-mise-registry` Part 2.

## 2026-10-16

* **Update**: `Brewfile` installs `git-lfs`. `dot_gitconfig.tmpl` already sets the `lfs` filter, so a new host without the binary fails on LFS checkouts. The `overview` concept needs no change.
* **Fix**: `dot_spacemacs.d/init.el` auto-installs the built-in treesit Python grammar when missing.
  `python-pytest` takes the treesit path on Emacs 29+, then fails without the grammar in `~/.emacs.d/tree-sitter/`.
  Chezmoi does not track that `.dylib` because `~/.emacs.d` is a Spacemacs clone, so `user-config` runs `treesit-install-language-grammar`.

## 2026-10-09

* **Update**: `overview`. Removed Starship from the terminal stack. The zsh prompt is now the zsh default.

## 2026-10-06

* **Update**: `architecture/global-agent-skills`. `skills-global install` no longer feeds the manifest to the skills CLI on stdin. It skips a skill chezmoi already manages.
* **Update**: `skills-global` is a Babashka script. The install and update commands stay the same.

## 2026-10-05

* **Add**: `architecture/global-agent-skills`. Third-party skills are listed in `dot_config/agent-skills/global.txt`. `npx skills add -g` installs them. `skills-global update` refreshes them.

## 2026-10-03

* **Add**: Registered `proj/audio-transcribe` as `architecture/audio-transcribe` with sources for all modules.
* **Add**: Logged the diarization debug chain as `investigations/audio-transcribe-diarization-failures` (six failures: native lib, torch pins, hub flag, weights-only globals, mkv input, gated models).

## 2026-10-02

* **Add**: `investigations/counsel-rg-pipe-stdin.md`. Post-mortem: the macOS `start-process` pipe advice made `counsel-rg` hang because `rg` read stdin. Fix appends `.` to `counsel-rg-base-command` in `dot_spacemacs.d/init.el`.
* **Add**: `investigations/tsgo-inline-completion-null.md`. Post-mortem: lsp-mode sends `inlineCompletion` as JSON null, and tsgo rejects `initialize`. Fix advises `lsp--client-capabilities` in `dot_spacemacs.d/init.el`.

## 2026-09-30

* **Creation**: Established OKF v0.2 bundle at `okf/` with overview, architecture, playbooks and investigations sections.
* **Move**: Moved 6 notes from `docs/` and 9 notes from `dot_spacemacs.d/docs/` into `okf/`. Added frontmatter and `sources` to each.
* **Move**: Notes that describe a managed component went to `architecture/`. Post-mortems and research notes went to `investigations/`. The Parallels guide went to `playbooks/`.
* **Tooling**: `okf-validate` (Babashka, `dot_local/bin/executable_okf-validate`) checks frontmatter, `sources` paths, links and index reachability.
* **Note**: `dot_spacemacs.d/docs/` no longer exists in the source tree. Chezmoi no longer deploys the notes to `~/.spacemacs.d/docs/`.
