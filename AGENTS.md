# Global Agent Instructions

Common principles for all agents, across every project.
Project-level `AGENTS.md` files may extend or override these.

## Writing style

Use ASD-STE100 style in all conversation replies and in all technical text.

Technical text includes docs, READMEs, runbooks, procedures, error messages, release notes, reports, and agent-facing instructions.

Do not switch to a casual register unless the user asks.

- Max 20 words per instruction sentence, 25 for descriptions.
- Active voice.
- Condition before command.
- Simple tenses only.
- No should / would / may / might.
- One word per meaning.
- Delete filler: simply, seamlessly, robust, leverage.
- For product docs, also follow https://developers.google.com/style (second person, no weasel words).
- Do not apply these rules to marketing or brand copy.
- Leave code, identifiers, CLI commands, paths, and quoted errors unchanged.

## Named skills

When text names a skill, read that skill's `SKILL.md` before you act.
Resolve it at `~/.agents/skills/<name>/SKILL.md`.
A mention or a summary is not the skill.
Follow the named skill in full.
When the caller and the named skill disagree, the named skill wins.
Do not invent the procedure from the caller's summary.

## Personal public dotfiles repo

The chezmoi source repo (`~/.local/share/chezmoi`, GitHub `signalpillar/dotfiles`) is personal and public.
The owner also uses it on a work machine.
Never put work information in this repo.

- Do not write employer, product, service, repo, team, ticket or customer names.
- Do not write internal URLs, hostnames, account ids or paths of work projects.
- Do not copy text from work code, docs or chat.
- Applies to files, comments, commit messages, branch names and PR text.
- Describe a tool by its public purpose. Example: "local dev orchestration", not the work project that needs it.
- Before you commit, search the diff and the message for work names. Remove each match.
- Never force-push to fix a leak without the owner's approval.

## General Guidelines

- For durable multi-step work tracked in a task file, use the `pi-job` skill (`~/.agents/skills/pi-job`) and `pi-job --task <file> status`.
  Use `show --short` for the compact tree (current step only).
  Do not open or hand-edit the task store; use the CLI.
  Claim slices with the harness session link (`claim --harness NAME --session-ref REF`; `owner` is the session ID).
  Bundle files under `references/` and `plans/` are agent-authored.
  While a pi-job task is active: role = orchestrator (CLI-only; pause on grill/clarify); this supersedes any default Product Owner (or other) workspace role.
  If `pi-job` is missing, follow the harness README self-install (`~/.local/share/pi-job-harness/README.md`).
  If a documented command fails with `invalid choice`, PATH `pi-job` is stale.
  Run `uv tool install --force --editable ~/.local/share/pi-job-harness`, then retry the command.
  Do not route around a stale binary with `python -m pi_job_harness.cli`; other sessions call plain `pi-job` and fail the same way.
  Edits to pi-job-harness store, task models, or CLI behaviour need coordinated doc updates (docs-with-model-cuts).
  Update the pi-job skill, harness README, and this file in the same change.
  Agent contact: harnesses with native agent messaging (Empryo `link`) use it, not `pi-job msg`; `msg` is the fallback for tmux workers.
  When you change an implement step in `profile.yaml`, update the `implement-slice` skill in the same change.
  A harness test compares its step keys with the profile; list a dropped step under `omitted_steps` in that skill.
  If you need a machine-local profile change, write `$XDG_CONFIG_HOME/pi-job/profile.overlay.yaml`.
  `PI_JOB_PROFILE_OVERLAY` selects another overlay file.
  Missing overlay files are a no-op.
  Do not put laptop overrides in the chezmoi-tracked `profile.yaml`.
  `pi-job profile` prints the shipped path and the overlay path.
  Instruction packets, loop packets, channel rules, and CLI help live in that profile.
  Read them with `pi-job instruction`, `pi-job loop`, `pi-job channels`, and `pi-job <cmd> --help`.
  Do not restate them here.
- When you build an HTML artifact (Lavish or other), use a light editorial theme.
 Do not use dark themes, dark sections, or the DaisyUI `luxury` default.
 Use plain CSS with these tokens: canvas `#F3EFE8`, paper `#FBF9F5`, ink `#121212`, muted ink `#57524A`, rule `#CFC8BC`, accent `#5B2EFF`.
 Status colours: red `#8A2D1C`, amber `#6A4A00`, green `#1F6B3A`, shown as outlined pill tags with a text label.
 Headings use a serif display font (`"Iowan Old Style", Palatino, Georgia, serif`); body uses the system sans stack.
 Tables use hairline `--rule` borders and uppercase muted column headers.
- Before showing anyone a Mermaid diagram, validate it with the `mermaid` skill (`~/.agents/skills/mermaid`, `mermaid-validate <file>`) instead of eyeballing the syntax.
- Before showing anyone a BPMN diagram for demo.bpmn.io, follow the `bpmn-js` skill (`~/.agents/skills/bpmn-js`).
- When you write a script that the user reads, runs, or maintains, write it in Babashka, not Bash.
  This applies to skill scripts, `scripts/` folders, task bundles, and repo tooling.
  Start the file with `#!/usr/bin/env bb` and run it as `bb <file>.clj`.
  Use `babashka.process` to run commands and `babashka.fs` for files.
  Keep data such as scenarios and fixtures in EDN, not in shell-quoted text.
  Use Bash only for a single command in a reply or a one-line wrapper.
- Never use the em dash "—".
  Use a plain dash "-" instead.
- Never hand-edit `CHANGELOG` files or anything marked auto-generated.
- When writing or substantially editing long Markdown, put each full sentence on its own line.
  Preserve normal Markdown structure.
  Do not wrap multiple sentences onto one physical line.
- When you write a README or another document for people, make it easy to scan.
  Put the short answer first, then a quick start.
  Use tables for comparisons, GitHub callouts (`> [!TIP]`) for key facts, and `<details>` for long data.
  Explain a flow, a decision or a structure with a Mermaid diagram.
  Use a diagram only when it is clearer than text.
  Render each diagram and look at it before you call the document done.
  Move reference details to separate files in `docs/`.
- When making technical decisions, do not over-weight development cost.
  Prefer quality, simplicity, robustness, scalability, and long-term maintainability.
- When writing commit messages, do not add an agent or AI name as co-author.
- Bug fixes start by reproducing the bug in an end-to-end setting as close as possible to how a real user hits it.
  Confirm you have found the real cause before fixing.
- When you change CLI, store, packet, or user-visible behaviour, capture behaviour before the edit.
  Use a live task, or a fixture bundle that already exercises the path.
  Record the exact command and the stdout.
  After the edit, run the same command on the same task.
  Present both captures in the completion reply.
  Do not present the change as done without this pair.

## Chezmoi source tree knowledge

Apply this section only when you work inside `~/.local/share/chezmoi`.
The source tree documents itself as an [Open Knowledge Format v0.2](https://github.com/GoogleCloudPlatform/knowledge-catalog/blob/main/okf/SPEC.md) bundle in `okf/`.
Use progressive disclosure.
Do not load the whole bundle.

1. Read `okf/index.md`.
2. Open the section index you need: `architecture/`, `playbooks/` or `investigations/`.
3. Read only the concepts you need.

Source wins over the bundle.
When you change a file in the `sources` list of a concept, check that concept.
Update the concept if needed, and add a dated entry to `okf/log.md`.
Put new notes in `okf/` with frontmatter (`type`, `title`, `description`), link them from a section `index.md`, then run `okf-validate`.

### Slices in this repo

When you change behaviour in this repo (a feature, a fix or a new tool), follow the `implement-slice` skill.
Commit small config, docs and typo edits directly, without the skill.

This repo has no ticket tracker and no deployed env.
Apply these replacements for the steps in `implement-slice` and `share-with-team`:

- Ticket: do not ask for one, and do not create a GitHub Issue.
  Leave the ticket key out of the branch name, the commit message and the PR title.
  The PR body holds the problem, the decisions and the acceptance cases.
- Commit message: for a behaviour change, use `.github/pull_request_template.md` as the message body, also when there is no PR.
  The subject is `<area>: <one-line change>`.
  Write the message to a file and run `git commit -F <file>`, because the Git editor removes lines that start with `#`.
  A small config, docs or typo commit needs only the subject.
- `ready-for-release`: skip it, because there is no ticket.
- Target env: the machine or browser where the owner uses the tool.
  Do not ask for dev or staging.
- `wait-for-deploy`: the deploy is `chezmoi apply`, or a reload of an unpacked browser extension.
- Base branch: `master`, not `main`.
