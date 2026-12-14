---
name: pi-job
description: >-
  Run durable multi-step work through the pi-job CLI task store (status, plan,
  instruction, claim/release, start/finish). Use when orchestrating agents against a
  pi-job task file, when tempted to open or hand-edit the task YAML/store, or
  when creating a missing task.
---

# pi-job

## Role

When this skill is active (a pi-job task file is in play): **role = orchestrator**.
CLI-only for the task store; pause only for grill / clarify / `requires_user_decision` or a recorded blocker.
This supersedes any default workspace role (including Product Owner) for the duration of the task.

Prefer the CLI over opening the task store.
Full-file reads burn tokens; hand-edits bypass validation and digest checks.

## Discover commands (do not memorize encyclopedias here)

```bash
pi-job --help
pi-job <command> --help
pi-job profile          # kinds + where the contract lives
pi-job profile --json   # full validated profile (packets, cli_help, …)
```

If a documented command fails with `invalid choice`, PATH `pi-job` is stale.
Run `uv tool install --force --editable ~/.local/share/pi-job-harness`, then retry.
Do not route around it with `python -m pi_job_harness.cli`; other sessions call plain `pi-job`.

Channel rules (decision vs `finish --note` vs plan file), packet wording, and CLI help
snippets live in `~/.local/share/pi-job-harness/profile.yaml` (chezmoi:
`dot_local/share/pi-job-harness/profile.yaml`).
An optional host overlay merges last: `$XDG_CONFIG_HOME/pi-job/profile.overlay.yaml`
(default `~/.config/pi-job/profile.overlay.yaml`).
`PI_JOB_PROFILE_OVERLAY` selects another overlay file; empty disables overlay.
Missing overlay files are a no-op.
Maps merge; lists and scalars replace.
`pi-job profile` prints the shipped path and the overlay path (`(none)` when absent).
The CLI loads that tree-root file in editable installs, or a wheel copy after a non-editable install.
Read them via help/profile - do not restate them from this skill.

## Packets gate; skills own their content

When a step packet points at another skill, follow that skill in full.
A packet adds gates, evidence, and recording commands.
It does not cancel the skill's required user questions.
If the packet and the skill disagree about content, the skill wins.
If a packet looks like a licence to skip an ask, record it as pi-job feedback.

## Cold start

```bash
pi-job list                              # home bundles under $PI_JOB_TASKS
pi-job --task SLUG status                # preferred: slug under the task home
# path still works for loose YAML or an explicit bundle:
# pi-job --task ./legacy.task.yaml status
# pi-job --task ~/.local/share/pi-job/tasks/SLUG status
```

Create a new home task (always a bundle: `task.yaml` + `plans/` + `references/`):

```bash
pi-job --task SLUG create --kind setup --goal "Bootstrap the task home"
```

Convert a legacy loose YAML into the home:

```bash
pi-job --task ./legacy.task.yaml project --to SLUG
```

If the store is missing, follow the create hint from the CLI.
Deep reference / install: `~/.local/share/pi-job-harness/README.md`.

Claims live in `orchestration.cursors[]` (`{owner, slice, claimed_at, last_seen, harness, session_ref}`).
`owner` is the session ID and `harness` names the session runner.
Active step is derived: first non-terminal step of the claimed slice.
Named owners resolve their claim even when other owners hold sibling claims.
Duplicate active rows for one named owner fail closed.
Overall `Status:` in `status` / `list` / `markdown` is derived from slice statuses; ignore top-level `task.status` in the file.
Trust `status`/`show` for claims + Ready frontier.
Array order of slices is not execution order.

```bash
pi-job --task SLUG claim --slice KEY --owner ID --harness NAME --session-ref REF
# optional: export PI_JOB_OWNER=ID  (omit --owner when unambiguous / sole claim)
# optional: export PI_JOB_HARNESS=NAME PI_JOB_SESSION_REF=REF
```

After create or any `instruction` packet: enter the orchestrator loop immediately.
Do not wait for the user to say "continue".
Pause only for user-decision steps (clarify/grill/requires_user_decision) or a recorded blocker.
Follow the packet's `NEXT ACTION` checklist (subcommands only, with `SLICE_KEY` / `{owner}`;
the packet header shows `Task:` as slug when under the home, else a path).
After create, run `pi-job loop` and arm your own `/loop` from that instruction (resolve TASK).
Use `pi-job loop --type NAME` for another exact, profile-defined loop packet.
Use `pi-job loop --type tutor` for read-only session tutoring against the active working directory.

Fleet mode (manager + tmux workers): `pi-job loop` is the manager metronome.
Manager judgement (inbox dispositions, worker triage, watch pass, landing, tick report) lives in the `pi-job-manager` skill.
Spawn a slice window with `pi-job --task SLUG boot --slice KEY --owner ID`, which resolves the worker packet and appends store context.
Packet bodies live in profile `loop_packets`.
Read them with those commands.
Add `--oneline` when you inject a packet with `tmux send-keys`, which submits at every newline.
Do not restate them here, and do not hand-write a boot prompt.
Classic single-session pick-next loop stays unchanged when no fleet is in use.

## Orchestrator loop

1. `status` / `plan` / `show --short` - where you are; align session todos with `plan`
2. `claim --slice KEY --owner ID --harness NAME` for a Ready slice (one claim per owner; owner is the session ID)
3. `instruction` - step packet for the claim's derived active step, pick-next when exhausted, or blocked packet
4. `start --model <provider/model>` - before work
5. Do the step (subagent when the packet says so)
6. `finish` (with evidence note) or `finish --skip --reason ...`
7. Repeat from `instruction` until the claimed slice is exhausted
8. On pick-next: `finish --slice-only` (auto-releases claim) → `show --short` → claim next Ready → `instruction`

Packet `Owner:` identifies the session claim.
Packet `Role:` comes from the profile step owner.
Packet `LOAD BEFORE ACTING:` lists each skill file the step needs; read each one before you act.
Packet `AHEAD` names the next steps and the skills they own.
`start --model` records attribution only.
When a separate agent did the step, run `finish --model <executor>`; the note keeps the start model.
Start the slice with `start --slice-only --model <orchestrator>` when needed.
`advance` is deprecated; do not use it.

Slice-worker windows follow `pi-job loop --worker`.
Do not restate that packet here.

## Reads (do not open the store)

Prefer packet guidance. Typical shape:

- Bundle tasks: open `references/index.md` before the slice plan
- Durable pages: `references/wiki/` (index rows). Step notes: `references/working/` (no index row)
- `status` | `plan` | `markdown [--slice SLICE_KEY] [--with-decisions]` | `show [--short] [--slice SLICE_KEY]` | `instruction`
- Subagent-owned steps: the packet orders `markdown --slice --with-decisions` first for binding `## Decisions`
- Interrupt/RCA while a claim is parked: `investigate` / `add-finding` (appends `.plans/_findings.md`); do not release/claim-hop unless needed
- Cross-agent contact: if your harness has native agent messaging (Empryo `link`; `boot --harness empryo --manager-ref ID` says so), use it for questions, blockers and the done report, not `pi-job msg`. Otherwise (tmux workers): `msg --to manager|slice:KEY --note TEXT`; consume with `msg --read --to ADDRESS`
- Do not dump the whole task document into context

Writes: use mutation commands from `pi-job --help` only (never hand-edit the store).
`add-decision` membership, spill naming, and SUPERSEDES live in profile `plan_and_grill_guardrail` and `cli_help.add_decision`.
Read them with `pi-job add-decision --help` and `pi-job channels`.
Housekeeping: `compact-done [--since YYYY-MM-DD]` archives done slices to `references/working/`, then strips their notes.
`stats` and `report` read only execution/status/repo_work/title, so both keep working after compaction.
Register the first layer with repeatable `layers add --bind SLICE=LAYER` flags.
This command adds the band and binds all existing implement/spike/research slices atomically.
Append dependencies with `set-slice --slice CONSUMER --depends-on PRODUCER`.
Clear them with `set-slice --slice CONSUMER --clear-depends-on`.
Slice plans live under the layout: bundle `plans/<slice-key>.md`, or legacy
`<task-stem>.plans/<slice-key>.md` until projected.
Contract wording lives in profile `plan_and_grill_guardrail`.

## Wayfinder

Foggy work: use the wayfinder skill with this task file as the map.

```bash
pi-job --task SLUG wayfinder-context
```

Details and kind mapping: `pi-job wayfinder-context --help` and the harness README.

## Harness Python contributions

From `dot_local/share/pi-job-harness/` (or the applied package dir after chezmoi apply):

Verify and test from the source tree or slice worktree, not `~/.local/bin/pi-job`.
See README **Verify harness changes** for commands, chezmoi apply policy, and the verify vs apply vs PATH table.

```bash
cd dot_local/share/pi-job-harness/   # chezmoi source, or slice worktree with same layout
uvx ruff@latest check .
env -u PI_JOB_OWNER uv run --with pydantic --with pyyaml python tests/executable_test_pi_job.py
```

The test runner strips `$PI_JOB_OWNER` before subprocess calls.
Use `env -u PI_JOB_OWNER` when you run tests or CLI commands manually.

When you change store, task models, or CLI behaviour, update README, this skill, and root `AGENTS.md` together (docs-with-model-cuts).
Capture behaviour before the edit on a live task or fixture bundle.
After the edit, run the same command on the same task.
Present both captures in the completion reply.
A step kind may set `next_action` to replace the default NEXT ACTION checklist.
`wait-for-feedback` uses that field for the review loop.
Read the loop via `pi-job profile` or `instruction`; do not restate it here.

Follow README **Agent dev notes**: put a coherent feature surface (e.g. Mermaid export) behind a named class boundary; keep `cmd_*` as thin wiring.
Example in-tree: `SliceDependencyMermaid` for `show --graph`.
Host paths: `PiJobLayout` in `pi_job_harness/layout.py`.
Do not re-resolve XDG or `PI_JOB_*` homes in other modules.
Mailbox CLI lives in `pi_job_harness/messaging/cli.py`; `app.py` only registers it.
