# pi-job-harness

Portable deterministic job harness for machine-owned YAML task files.

`pi-job` keeps durable task state in exactly one `TaskStore` backend, with YAML as the default.
It validates task state and tree-root `profile.yaml` through documented Pydantic models, walks unfinished steps within the current slice (or jumps with an explicit cursor), and emits deterministic instruction packets.

pi-job started with CUE task files.
The main pain was updating CUE from pi-job through fragile regex rewrites, so it now uses YAML, an optional directory store, and Pydantic.

## Contents

```text
pi_job_harness/         installable package (`cli:main`, task, profile, store, stats, report, app, messaging)
bin/pi-job              thin shim that imports the package (tests / PATH copies)
profile.yaml            execution contract (tree-root file; wheel builds copy it into the package)
                        optional host overlay: $XDG_CONFIG_HOME/pi-job/profile.overlay.yaml
setup.py                copies profile.yaml into the wheel at build
pyproject.toml          package metadata, uvx entry, ruff
tests/                  regression tests
```

## Dependencies

- Python 3.12+
- `uv` / `uvx`

Install with `uvx --from <this-directory> pi-job`.
Dependencies are pydantic and PyYAML from `pyproject.toml`.

Recommended: use [`uv`](https://docs.astral.sh/uv/) to install and pin the Python version.
`uv` also keeps a working Python available across machines without fighting system Python.

```bash
# install uv: https://docs.astral.sh/uv/getting-started/installation/
uv python install 3.12
uv python pin 3.12   # optional, in a project directory
```

## What pi-job does

`pi-job` is a small CLI that answers orchestration questions from durable state.
It does **not** run the agent session and does **not** spawn subagents.

Given a YAML task file and `profile.yaml`, it can:

- `list` - show readable, activity-sorted task blocks from the central task home (slug, title, status, updated time, active claims); no `--task` needed
- `archive` - move a home task bundle into the archive home (`$PI_JOB_ARCHIVE` or sibling `archive/`); frees the slug for a fresh `create`
- `create` - create and initialize a task file (`--from` intent YAML, or `--kind`/`--empty-plan` skeleton; also finishes init on an existing uninitialized file)
- `add-slice` / `remove-slice` - add or remove ordered slices with steps from the profile template
- `add-step` - append a step to a slice
- `set-project` / `set-context` / `set-plan-note` / `add-decision` / `set-slice` / `block-slice` / `unblock-slice` / `set-step-note` / `set-slice-note` / `set-source` / `acknowledge-edit` - write task metadata and product/scope decisions without hand-editing the store
- `status` / `plan [--slice KEY] [--show-done]` / `show` - report where the work is, the Ready frontier, and slice detail
  (`plan` lists slices only, hiding done/skipped slices and all steps unless `--slice` or `--show-done`; `status` also reports `Structure: ok` or a non-fatal `Structure: invalid` line from slice template lint; warns on oversized notes / large files)
- `msg --to manager|slice:KEY --note TEXT` - fallback for harnesses without native agent messaging (tmux workers); send a durable task-scoped message; `msg --read --to ADDRESS` prints and acknowledges it
- `show` / `show --slice KEY` / `show --full` / `show --short` / `show --work-first` / `show --graph` - tree view (compact by default), optional models, collapsed consecutive done names, current step only, work-first reorder (open on top newest-touched first; done/skipped last newest-completed first), Mermaid depends_on graph for termaid stdin, or a slice-local detail view (goal, notes, steps, repo_work)
- `markdown` / `markdown --chronological` / `markdown --summary` / `markdown --slice KEY` - read-only Markdown preview on stdout (works without orchestration init; never mutates the store)
- `stats` / `report --since YYYY-MM-DD` - read-only markdown (or `--json`) from store execution / repo_work; optional `-o PATH` writes without printing
- `loop` - print a named `loop_packets` entry with its profile sections, without `--task`
  `loop` selects `manager`; `loop --worker` selects `worker`; `loop --type NAME` selects any exact profile key.
  `loop --oneline` collapses the packet to one physical line for terminal injectors that replay a newline as a prompt submit (`tmux send-keys`).
- `boot --slice KEY --owner ID` - print the ready-to-inject worker prompt: the `worker` packet with `TASK` / `SLICE` / `OWNER` resolved, plus slice title, plan path, claimed step, and recorded worktrees. `--harness NAME` (default: claim harness, then `$PI_JOB_HARNESS`) and `--manager-ref ID` add a Messaging line: for harnesses with native agent messaging (`empryo`) the worker uses it, not `msg`, for manager contact. Refuses an unknown or terminal slice. Use it instead of a hand-written boot file.
- `instruction` - emit a deterministic packet for the claim's derived active step (pick-next when exhausted; blocked slice is not pick-next)
- `claim` / `release` - take or drop an owned claim on a Ready slice (`orchestration.cursors[]`).
- `claim --harness NAME --session-ref REF` links the slice to the owning harness session for later review.
- `start` / `finish` - record the executing model and UTC timestamps while transitioning slice/step status (`finish --note` appends by default; `--replace` overwrites; `finish --slice-only` auto-releases when the slice is terminal)
- `advance` - **deprecated**; always fails with claim/instruction guidance (position is claim + derived step)
- `profile` / `schema` / `kinds` - inspect the active execution profile, task document schema, and slice kinds
- `toolbelt` - list or register planning aids
- `maintain` - list or register surfaces the orchestrator must keep current (`uri` + `note`)
- `sync` - print last-recorded slices to re-verify; orchestrator must run live checks (sync never calls gh/Jira)
- `set-worktree` / `add-pr` - manage worktree paths and pull request records
- YAML writes store a semantic `orchestration.content_digest`; hand-edits produce a loud warning until `acknowledge-edit --reason`

Same task state should yield the same instruction for the same claim/owner, independent of which model is orchestrating.

## Orchestrator loop

Assumption: a smart orchestrator model keeps calling `pi-job` instead of freelancing from chat memory.

**Role:** while a task file is active, the agent is the **orchestrator** (CLI-only for the store; pause on grill/clarify).
This supersedes any default workspace role such as Product Owner.

### Classic single-session loop

1. `pi-job --task <slug> status` (and usually `plan` / `show`)
2. `pi-job --task <slug> claim --slice KEY --owner ID --harness NAME` (Ready slice; one claim per owner; owner is the session ID)
3. `pi-job --task <slug> instruction` (derived active step, pick-next when exhausted, or blocked packet)
4. `pi-job --task <slug> start --model <provider/model>`
5. Do that step in the orchestrator session, or launch a subagent when the packet says so
6. Record evidence / decisions / blockers, then run `finish [--note ...]`
7. Repeat from `instruction`; on pick-next: `finish --slice-only` → `show` → claim next Ready → `instruction`

### Fleet mode (manager + slice workers)

Named loop packets live in `profile.yaml`; the harness contains no scheduler or tmux spawn code.

- **Manager:** run `pi-job loop` and arm `/loop` from that text. Watch Ready slices, keep a tmux session of worker windows, spawn/recover windows, inject worker boot. Do not execute slice steps in the manager session.
  Cadence, preflight, and window lifecycle live in `loop_packets.manager`.
  The packet points at the `pi-job-manager` skill, which owns inbox dispositions, worker triage, the watch pass, landing, and the tick report.
  Read them with `pi-job loop`. Do not restate them here.
- **Slice worker:** each window starts from `pi-job --task <slug> boot --slice KEY --owner ID`, which resolves the packet placeholders and appends store context. Bound to one owner and one slice.
  Exhaustion, messaging, and recording rules live in `loop_packets.worker`.
  Read them with `pi-job loop --worker`. Do not restate them here.
  Do not hand-write a boot prompt: a copied slice goal or worktree drifts from the store, and per-slice constraints belong in the slice plan must-not.
- **Tutor:** run `pi-job loop --type tutor` through the host loop every ten minutes during the active session.
  Packet body lives in `loop_packets.tutor`.

Classic `instruction` → pick-next stays valid when no fleet is in use.
Execution packets print `Owner:` from the resolved claim.
Pick-next packets print `Claim:` for the exhausted owner.
The profile step owner controls only the `Role:` line.

Messages use one Markdown file under `plans/_inbox/<address>/new/`.
Loose YAML tasks use `<stem>.plans/_inbox/`.
`status` reports every unread mailbox without acknowledging messages.
Use `manager` or `slice:KEY` only.
Never route messages through owner identities or terminal panes.

During every step, capture discovered future work, revisitable issues, technical debt, and unresolved doubts as explicit bounded slices with the appropriate kind and dependencies.
Do not leave actionable follow-up work only in notes.

`pi-job` answers "who holds which claim?" and "how should this step run?" when asked.
Across slices it lists Ready candidates; agents claim independently (parallel owners allowed).
The orchestrator owns model choice, tool use, and whether to keep consulting the harness.

## Picture

```text
  human / capture
        |
        v
  YAML task file <----------------------------- claim/release/finish (atomic rewrite)
  (concrete work: slices, steps, status, evidence, cursors[{owner,slice,harness,session_ref,…}])
        |
        | strict Pydantic validation
        v
     pi-job  ---- loads ----> profile.yaml (+ optional host overlay)
        |                     (step_kinds, slice_kinds, toolbelt, artifact_rules)
        |
        +-- status / plan / show
        |
        +-- instruction ----> orchestrator agent
                                   |
                                   +-- session todos (track slice/step plan)
                                   |
                                   +-- maybe subagent (lower-cost model)
                                   |
                                   +-- evidence back into task file
```

## Concepts: task file vs contract catalogs

The task file stores **concrete work**: slice keys, titles, goals, per-step status and notes, decisions, artifacts, repo work, and owned claims.
The contract file stores **reusable live meaning**: step owners, guidance, validators, artifact gates, slice-kind policies, and default step templates for new slices.
Old tasks pick up contract updates without rewriting step bodies because metadata is looked up by step key at runtime.

```text
TASK FILE (durable state)                    CONTRACT (profile.yaml)
═════════════════════════                    ═════════════════════════════════

task.plan.slices[]                             slice_kinds: setup | implement | closing
  key, title, goal, status, note, execution      | research | spike
  kind  ───────────────────────────────►         policies, step_template (for add-slice / create)
  depends_on[]  ◄── guard: skip until deps done
  steps[] + final_steps[]                      step_kinds: keyed catalog
    key, title, status, note, execution           owner, guidance, validators,
    key ───────────────────────────────►         artifact_gates, skip_rule
  repo_work, decisions, artifacts

task.orchestration.cursors[]                   toolbelt: aids keyed by suits: [slice kinds]
  owner, slice, claimed_at, last_seen, harness, session_ref
  (active step = first non-terminal in slice; owner is the session ID)

WALK ORDER
══════════
Within a claimed slice: derived active step is first non-terminal in steps[] then final_steps[].
Across slices: agents claim among Ready slices (depends_on satisfied, unfinished, not blocked)
via `pi-job show` then `claim --slice/--owner`. Array order of plan.slices is not execution order.
When the claimed slice has no unfinished steps, instruction injects a pick-next packet;
`finish --slice-only` auto-releases the claim.
A blocked claimed slice is not exhausted; instruction names unblock-slice and forbids pick-next.
NEXT ACTION names subcommands only.
Closing work is a closing slice in the plan, not a post-slice phase tail.
When every slice is done/skipped, pick-next reports done.
```

Typical slice layout for an end-to-end implementation task:

```text
1. task-setup          [kind: setup]     explore → clarify → grill → wayfinder → select-toolbelt → plan-slices
2. wire-api            [kind: implement] map-current-state → create-plan → grill-plan → plan-acceptance → edit-code → verify → vulnerability-scan → … → pi-job-feedback → wait-for-feedback → e2e-evidence-publish → ready-for-release → wait-for-deploy → e2e-evidence-deploy
3. fix-follow-up       [kind: implement] …
4. task-closing        [kind: closing]   update-test-plan → update-docs → capture-metrics → update-task-file
```

Claim example: `{owner: "agent-a", slice: "wire-api", …}` with derived step `grill-plan`.

### Custom step keys

Steps may use keys not listed in `step_kinds`.
They remain valid in the task file and in cursor walks.
`instruction` defaults owner to `orchestrator` and omits step-kind guidance, validators, and artifact gates.
Add a contract entry when a step key should carry shared enforcement text.

### Guards vs validators

**Guards** are code paths that can refuse a command:

1. Claim eligibility (`is_actionable` + non-stale occupancy) - `claim` refuses non-Ready or fresh-foreign claims
2. `dependency_satisfied()` / `is_actionable()` - Ready frontier skips slices whose `depends_on` are not done/skipped
3. `enforce_owner_policy()` - dies when owner is subagent but slice-kind coding policy forbids it without a recorded exception
4. `blocking_execution_policy()` - enforces user-decision and distinct-model policies declared by the current step kind

**Validators** are descriptive strings on a `#StepKind`.
They appear in `instruction` and `plan` for orchestrator self-check.
`pi-job` does not parse or verify validator strings except where step-order blocking already applies.

## Principles

- Task state lives in exactly one `TaskStore` backend (YAML by default) - no parallel cursor and no agent memory as state.
- Slice kinds and step kinds are configuration in `profile.yaml`, not hardcoded Python.
- Named loop packets are configuration in `profile.yaml`, not hardcoded Python.
  The profile requires non-empty `manager` and `worker` packets and accepts additional exact names.
- YAML task files are machine-owned documents.
  Prefer `pi-job` mutation commands over manual edits.
  pi-job stores `orchestration.content_digest` on writes and warns on read when semantic content no longer matches; run `acknowledge-edit --reason` after a legitimate hand-edit.
  `validate` does not fail on a stale digest.
- The harness is deterministic and fail-closed: missing or uninitialized task → `create`; then `plan` / `instruction` / `advance`.
- `pi-job` emits instruction packets.
  It does not spawn agents.
  The orchestrator chooses models and launches subagents.
- Session todos should track the slice/step plan from `plan`, not a separate profile phase list.
- Prefer small context: `status` / `show --slice` / `markdown --slice` / `instruction` over loading the whole task file.
  Token smell: if a step needs a huge dump, shrink the contract or the slice.
- Sibling slice plans, grill, and `add-decision` membership live in profile `plan_and_grill_guardrail`.
  Do not restate that contract here.
- Developer experience and agent experience share the same constructs: clear names, modular boundaries, and machine-readable contracts help both.

## Channels

Authoritative channel rules live in `profile.yaml`
(`record_channels.catalog` and `instruction_packets.task_record_discipline`).
CLI help for `add-decision` / `finish --note` lives in `profile.yaml` `cli_help`
(loaded into `--help`; do not hardcode those strings in Python).
Read them with `pi-job channels` and `pi-job add-decision --help`.
Do not restate those bodies here.

Short examples:

**Good `add-decision` (names its reader slice)**

- UK ConfirmMedication assets resolve via ProgrammeDefinition.defaultPartnerId; no static Graphius maps. Reader: graphius-pathways-reader slice.
- Ship with temporary US CDN assets; UK-native assets blocked on uk-treatment-assets-commission before prod. Reader: deploy slice.
- Spill a long rationale with `--slug pmos-careplan-eager-construct` so the file is `_decision-YYYY-MM-DD-pmos-careplan-eager-construct.md`.

**Bad `add-decision` (use the slice plan, wiki, code, `finish --note`, or `add-pr`)**

- URL-only e2e harness on graphius-full-e2e-devuk-run.
- Grill survived for graphius-pathways-reader.
- Pin overlay to @emed-labs/weight-loss-programme-definitions-lib@9.25.0-next.1.
- resolveHostProgrammeDefinition lives in src/pmos.
- PR #3420 MERGED + deployed to dev-uk.

**Good `finish --note`**

- Ran graphius e2e on dev-uk; ConfirmMedication assetUrl returns CDN path; PI hold path verified.
- `gh pr view` shows #3420 merged; advanced past wait-for-feedback.

## How an agent should know about it

1. Global hint: chezmoi [`AGENTS.md`](../../../AGENTS.md) points agents at `pi-job` for durable task orchestration.
2. On PATH after chezmoi apply: `pi-job` -> `~/.local/bin/pi-job`.
3. When a user names a task (slug or path), run `pi-job --task <slug-or-path> status` first.
   Prefer `pi-job list` to discover home slugs.
4. If the file is missing (or uninitialized), use `create` (`--from` intent YAML, or `--kind setup`).
   In either case, use task mutation commands (`set-project`, `set-context`, `add-decision`, `set-plan-note`, `remove-slice`) to shape the task.
5. Use `plan` to create session todos, `instruction` before acting, and `advance` only after evidence or a recorded blocker.
6. Prefer this package README over inventing a parallel workflow.

## Agent self-install (no full repo clone)

If `pi-job` is missing, run it from the public git tree with `uvx`.
Do not curl individual files.

```bash
#   curl -LsSf https://astral.sh/uv/install.sh | sh
#   uv python install 3.12

uvx --from git+https://github.com/signalpillar/dotfiles.git#subdirectory=dot_local/share/pi-job-harness pi-job --help
```

Local install after chezmoi apply:

```bash
uv tool install --force --editable ~/.local/share/pi-job-harness
```

## Install (chezmoi / local copy)

Copy this directory anywhere, for example into chezmoi:

```bash
~/.local/share/chezmoi/dot_local/share/pi-job-harness/
```

`chezmoi apply` then installs the CLI through `run_onchange_install-pi-job.sh`, which runs the editable
`uv tool install` above.
That script is the single owner of `~/.local/bin/pi-job`.
Do not add a second writer for that path.
Run the command by hand when PATH `pi-job` is missing or stale.

Editable mode matters for more than convenience.
`chezmoi apply` of `profile.yaml` or any `.py` file takes effect at once, with no reinstall.
The CLI loads tree-root `profile.yaml` in source and editable installs.
A host overlay then merges last, if the overlay file exists:
`$XDG_CONFIG_HOME/pi-job/profile.overlay.yaml` (default `~/.config/pi-job/profile.overlay.yaml`).
`PI_JOB_PROFILE_OVERLAY` selects another overlay file.
An empty `PI_JOB_PROFILE_OVERLAY` disables overlay.
A missing overlay file is a no-op.
Maps merge; lists and scalars replace.
The merged document must pass `ProfileDocument`.
Keep laptop overrides out of the chezmoi-tracked `profile.yaml`.
A non-editable wheel install loads the copy `setup.py` writes into the package.
Reinstall only after `pyproject.toml` changes entry points or dependencies.

When kept inside a product repo, a thin wrapper such as `scripts/pi-job` can point at the global install.

### Stale PATH CLI

Symptom: a documented command fails with `invalid choice: '<command>'`, but its module exists under
`~/.local/share/pi-job-harness/pi_job_harness/`.
The `msg` command hit this, because `pi_job_harness/messaging/` was added after the install.

Cause: PATH `pi-job` served a frozen copy of the package.
A non-editable `uv tool install` copies the package into a tool venv.
`uvx --from <directory>` caches a built wheel.
Neither one sees a module added later.

Fix: reinstall editable, then retry the command.

```bash
uv tool install --force --editable ~/.local/share/pi-job-harness
pi-job --help
```

Do not work around a stale binary with `python -m pi_job_harness.cli` in normal sessions.
Slice workers and later manager sessions call plain `pi-job`, so they fail the same way.
`python -m` stays correct for pre-apply verify only (see **Verify harness changes**).

## Usage

Run from the repository that owns the task file.
The current working directory is reported as the repository root in instruction packets.

```bash
# From an intent document (create + initialize in one transaction)
pi-job --task projects/example/tasks/task.yaml create --from task.intent.yaml

# Seed a kind and initialize in one shot
pi-job --task projects/example/tasks/task.yaml create --kind setup

# Empty plan only (add slices, then re-run create to initialize)
pi-job --task projects/example/tasks/task.yaml create --empty-plan
# ... edit plan.slices ...
pi-job --task projects/example/tasks/task.yaml create

pi-job --task projects/example/tasks/task.yaml status
pi-job --task projects/example/tasks/task.yaml validate
pi-job --task projects/example/tasks/task.yaml plan
pi-job --task projects/example/tasks/task.yaml show
pi-job --task projects/example/tasks/task.yaml instruction
pi-job --task projects/example/tasks/task.yaml start --model openai/gpt-5.6-sol
pi-job --task projects/example/tasks/task.yaml finish --note "Verification evidence recorded."
pi-job --task projects/example/tasks/task.yaml advance
```

Every command that reads a task needs `--task`.
Without it, the command fails closed and prints the invocation to repeat.
Only `list`, `kinds`, `schema`, `profile`, `channels`, `loop`, and the deprecated `advance` run without `--task`.
If `--task` points at a missing file, commands fail closed and tell the agent how to `create` one.
A task without `task.orchestration` is not initialized; run `create` (with `--kind` if needed) before `plan`, `show`, `advance`, or `instruction`.

### validate

- `pi-job --task <t> validate` is the canonical way to check a task file.
- `pi-job --task <t> validate --slice KEY` checks only that slice against the active profile (kind plus required/template steps).
  On success, if other slices still have structure issues, pi-job prints a non-fatal note (`full-task: N legacy structure issue(s); use validate without --slice`) and still exits 0.
  Unknown slice keys fail closed with the known slice keys listed.
- YAML syntax is loaded with duplicate-key detection.
- Task and profile fields are checked through strict Pydantic models that reject unknown fields.
- Slice structure and live profile-template requirements are checked after document validation.
- `validate` and `status` warn (non-fatal) when slice or step notes exceed ~2000 characters or the task file exceeds ~100KB; keep long prose in slice plan files.

### create

`create` is the only way to bring a task file into existence and/or initialize orchestration.
Slice kinds come from the active profile (`pi-job profile`); Python does not hardcode the kind list.
When `create` seeds slices (`--kind` or the default implement scaffold), `--goal` is required and must be a real outcome (boilerplate seeded text is rejected).
When `project.route` is set (`create --from` or `set-project --route`), the path must exist relative to the repository root (`cwd`); missing paths fail closed with a nearest-existing hint under `projects/`.
When the route is under `projects/<key>/`, `project.key` must match that segment.

```bash
# Intent document
pi-job --task projects/example/tasks/task.yaml create --from task.intent.yaml
pi-job --task projects/example/tasks/task.yaml create --from task.intent.yaml --dry-run
pi-job --task projects/example/tasks/task.yaml create --from task.intent.yaml --force

# Skeleton + initialize in one shot
pi-job --task projects/example/tasks/task.yaml create --kind setup --goal "Prepare the environment"
pi-job --task projects/example/tasks/task.yaml create --goal "Ship the bounded change"   # default implement example

# Empty plan (no orchestration yet)
pi-job --task projects/example/tasks/task.yaml create --empty-plan
# ... add-slice ...
pi-job --task projects/example/tasks/task.yaml create

# Existing uninitialized file: finish init in place
pi-job --task projects/example/tasks/task.yaml create --kind setup --goal "Prepare the environment"
```

Intent document shape (`--from`):

```yaml
title: Add GCSE roadmap support resources
goal: Prepare repository scaffolding before implement slices
initial_slice_kind: setup
source:
  discovered: "2026-07-27"
  context: Why this task exists.
project:
  key: gcse-science-f1-roadmap
  name: GCSE Science F1 Roadmap
  route: projects/gcse-science-f1-roadmap/workflow.md
context: Background required before acting.
decisions:
  - date: "2026-07-27"
    source: chat:2026-07-27
    note: Keep the existing published HTML URL.
slices:
  - key: support-foundation
    kind: implement
    title: Build the support foundation
    goal: Add the resource schema, loader, UI and validation.
    depends_on:
      - task-setup
```

Route validation (`create --from` with non-empty `project.route`, and `set-project` only when `--route` or `--key` is supplied):

- Resolves `route` relative to `cwd` (the owning product repository root).
- Does not create missing paths or scaffold project folders.
- When the route is missing, stderr includes a nearest-existing hint when candidates exist under `projects/` (files and directories).
- When `route` is `projects/acme/...`, non-empty `project.key` must be `acme`; routes outside `projects/` skip the key segment rule.
- Empty `project.route` skips filesystem validation.
- `set-project --title`, `--name`, or `--context` alone does not re-check a stored route (cwd-independent title/name/context updates).

Safety guarantees:

- Refuses accidental overwrites (pass `--force` to replace).
- Validates the prospective task before writing, including the Pydantic task contract.
- Expands steps only from the active profile's step templates.
- Verifies slice keys through `TaskDocument` and checks that all dependency references resolve.
- `--dry-run` prints the would-be YAML (or a unified diff for `--from`) without writing.
- Writes through a temporary file and atomic rename.
- Reads back and revalidates the written result; aborts on semantic mismatch.
- Returns the initialized cursor and the full instruction packet for the orchestrator to act on.
- When the plan introduces implement or spike slices (kinds whose template includes `create-plan`), prints a trailing `SEED SLICE PLAN FILES NOW` reminder.

### add-slice

- `add-slice --kind K --key … --title … --goal …` is required for every new slice; steps are filled from the template.
- After a successful non-dry-run `add-slice` for a qualifying kind, prints the same seed reminder for that slice only.
- Decisions footer (stdout, not markdown): when no prior slice exists or every prior slice is kind `setup`, prints the full decision list; later adds print `N decisions unchanged` plus a pointer to `pi-job --task TASK_FILE markdown`. Each command invocation reads visible task state only; no hidden cross-run state.

### Grill before cursor

When scope is grilled before a task file exists:

1. Run grill-with-docs until scope survives.
2. Run `pi-job --task <slug> create --kind setup --goal "…"` (or `create --from` intent YAML).
3. Backfill setup steps already satisfied in chat with reconcile, one step at a time:

```bash
pi-job --task TASK claim --slice setup-slice --owner ID
pi-job --task TASK finish --reconcile --slice setup-slice --step explore-context \
  --model cursor/auto --note 'Mapped repo layout in chat before create.'
# repeat for map-current-state, clarify-scope, grill, …
```

Reconcile closes an `in_progress` step never started via pi-job; it refuses `planned`/`done`/`skipped`.
Record chat/grill evidence in `--note`, not a synthetic `start` timestamp.
Full packet text: `profile.yaml` `instruction_packets.grill_before_cursor`.

### Task mutation commands

These commands write task metadata and durable state without editing the YAML by hand:

- `pi-job --task <t> set-project --title T --key K --name N --route R --context C` - update `task.title` and/or merge into `task.project` (at least one flag required; `--title` must be non-empty; route/key checks run only when `--route` or `--key` is passed).
- `pi-job --task <t> set-context --context TEXT` or `--file PATH` - replace `task.context`.
- `pi-job --task <t> set-source [--jira J] [--discovered D] [--context C]` - merge into `task.source` (at least one flag required; omitted fields are preserved).
- `pi-job --task <t> add-decision --date YYYY-MM-DD --note RATIONALE --source ORIGIN [--slug TOPIC]` - append a decision row. Flags, spill naming, and SUPERSEDES live in `profile.yaml` `cli_help.add_decision` (`pi-job add-decision --help`).
- `pi-job --task <t> set-plan-note --note TEXT` - set `task.plan.note`.
- `pi-job --task <t> acknowledge-edit --reason R` - refresh `orchestration.content_digest` after a legitimate hand-edit and append the reason to the current cursor slice note (YAML only; not a decision).
- `pi-job --task <t> set-slice --slice K [--title T] [--goal G] [--depends-on D] [--clear-depends-on]` - update a YAML slice.
  Repeat `--depends-on D` to append missing dependencies in flag order.
  Set the consumer slice: if `B` waits on `A`, use `--slice B --depends-on A`.
  Use `--clear-depends-on` to clear all dependencies.
  Dependency flags combine with title, goal, and layer flags in one mutation.
  The command refuses `done` and `skipped` slices.
- `pi-job --task <t> set-slice-note --slice K --note TEXT [--replace]` - append or replace a slice note without changing slice status or execution (unlike `finish --slice-only` or `block-slice`).
- `pi-job --task <t> set-step-note --slice K --step S --note TEXT [--replace]` - append or replace a step note without changing step status or execution (mid-wait progress without `finish`).
- `pi-job --task <t> block-slice --slice K --reason R` - mark a slice `blocked` and append the reason to its note (YAML only; refuses `done`/`skipped`; re-block appends again).
- `pi-job --task <t> unblock-slice --slice K` - restore a `blocked` slice to `planned` without changing its note (YAML only).
- `pi-job --task <t> remove-slice --key K` - remove a slice from the plan. Refuses when:
  - another slice declares a `depends_on` reference to it
  - the orchestration cursor points at it (advance to another slice first)
- `pi-job --task <t> compact-done [--since YYYY-MM-DD] [--no-archive]` - archive done slices, then strip their notes.
  Writes the report markdown+json archive to `references/working/compact-done-<date>.md+json` first (skip with `--no-archive`, not recommended),
  then clears slice and step notes on done slices ended on or after `--since` (default: all done slices).
  Keeps key/kind/title/goal/status/execution/repo_work/depends_on, so `stats` and `report` keep working.

### Introspection

These commands do not require `--task`.

- `pi-job list` - one readable block per task bundle under `$PI_JOB_TASKS` (default `~/.local/share/pi-job/tasks`): slug, title, derived status, updated time, and active claim labels.
  Status groups are ordered `in_progress`, `blocked`, `planned`, `skipped`, then `done`.
  Within each group, newest activity appears first.
  Activity is the newest valid cursor `last_seen`, falling back to the `task.yaml` modification time when no cursor heartbeat is available.
  Exact ties use slug order.
  Ready frontier remains on `status` / `show`.
  Scans only immediate child bundle directories with a `task.yaml`; loose `*.yaml` files directly under the task home are never listed (`project` them into a bundle first).
  A bundle that fails to load is skipped with a stderr warning instead of aborting the whole listing.
- `pi-job --task <slug> archive [--to SLUG] [--dry-run]` - move a home bundle out of `$PI_JOB_TASKS` into the archive home.
  Archive home is `$PI_JOB_ARCHIVE` when set, otherwise `<parent of $PI_JOB_TASKS>/archive` (default `~/.local/share/pi-job/archive`).
  Only immediate children of the task home archive; loose YAML and path-opened bundles outside the home are refused.
  Destination keeps the slug unless `--to` renames it; existing destinations fail closed (no overwrite).
  After archive, `list` no longer shows the task and the slug is free for `create`.
- `pi-job profile [--json]` - show the active execution profile.
  Human output lists shipped path, overlay path (`(none)` when absent), and slice/step/toolbelt counts.
  `--json` dumps those two path fields plus the full validated merged profile.
- `pi-job schema [--json]` - show the task document and create-intent input schemas. Human output summarizes model counts; `--json` dumps a complete JSON Schema object with `task` and `create` keys.
- `pi-job kinds list [--json]` - list all slice kinds with their step templates. `--json` dumps the full slice_kinds catalog.
- `pi-job kinds show <kind> [--json]` - show one slice kind's details including expanded step entries (title, owner). `--json` adds resolved step metadata.

### claim / release

- `claim --slice KEY --owner ID` takes a Ready slice (deps satisfied, not terminal) with no active non-stale claim.
- `owner` holds the session ID.
- `claim --harness NAME --session-ref REF` records the harness session link on the claim.
- `harness` names the session runner (for example `cursor`).
- `session_ref` holds a URI, an absolute path, or a harness-native ID.
- Empty `harness` / `session_ref` means a legacy claim without a session link.
- `status` and `show` render `harness/owner` plus the ref.
- `stats` exposes owner, harness, and session ref per current claim.
- One claim per owner; stale foreign claims may be displaced (default TTL 24h via `orchestration_defaults.claim_stale_after_hours`).
- `release --owner ID` drops any claim (not self-only); mid-slice release leaves slice status unchanged.
- `finish --slice-only` to a terminal slice status auto-releases the claim on that slice.
- Owner may also come from `$PI_JOB_OWNER`; omit when there is exactly one active claim.
- Harness defaults from `$PI_JOB_HARNESS`.
- Session ref defaults from `$PI_JOB_SESSION_REF`.
- A named owner selects its claim when other owners hold sibling claims.
- Duplicate active rows for one named owner fail closed.

### advance (deprecated)

- Always fails with guidance to `claim` / `instruction` / `finish --slice-only`.
- Position is the owned claim plus the slice's first non-terminal step; there is no stored step cursor to move.

### Execution lifecycle

`start` and `finish` store provenance directly on the selected slice or step:

```yaml
execution:
  model: openai/gpt-5.6-sol
  started: "2026-07-21T10:00:00Z"
  ended: "2026-07-21T10:04:30Z"
```

- Model IDs should be fully qualified as `provider/model` so model-separation checks are meaningful.
- `start --model` records attribution.
  It does not route later reviews or debugging.
  The `edit-code` packet tells the coding subagent to load and follow volod-style before the first edit; that does not replace the later review pass.
  `instruction` prints `LOAD BEFORE ACTING:` with each step's `required_skills` resolved to `~/.agents/skills/<name>/SKILL.md`, and an `AHEAD` preview of the next unfinished steps (skills and what they own) so a later owner such as `share-with-team` is visible before the cursor reaches it.
  The `code-review` packet tells the orchestrator to launch a higher-reasoning reviewer than `edit-code` when a higher model exists.
  The same packet tells the worker to apply every review recommendation, including simplification advice, before finish.
  When the diff adds or changes tests, the same packet tells the reviewer to load the `test-audit` skill and run its authoring gate on each test.
  The `test-audit` skill is borrowed from [openclaw/openclaw](https://github.com/openclaw/openclaw/blob/main/.agents/skills/test-audit/SKILL.md).
- Timestamps are generated by `pi-job` as UTC ISO 8601 values.
- With no target flags, lifecycle commands operate on the claim's derived active step (`--owner` / `$PI_JOB_OWNER` / sole claim).
- `--slice-only` targets the claimed (or explicit `--slice`) slice; `--slice K` targets another slice; add `--step K` to target one of its steps.
- Start the slice with the orchestrator model, then start and finish each step with the model that directly performs it.
- `finish --skip --model <id> --reason '<why>'` records an atomic skip when no prior `start` exists.
- `finish --note '<evidence>'` appends completion evidence with a blank line when a note already exists; omitted preserves the existing note.
- `finish --replace --note '<evidence>'` overwrites the existing note instead of appending (`--replace` requires `--note` and cannot combine with `--skip`).
- `finish --reconcile --model <id> --note '<evidence>'` records completion for an `in_progress` target that was never started via pi-job; refuses `planned`/`done`/`skipped`.
- Bare `finish` targets the resolved claim's derived active step; claim-default finish never one-shots a never-started step.
- Explicit `--slice KEY --step KEY --model <id> --note '<evidence>'` may one-shot finish a never-started step in one write (non-empty note; same blocked/terminal guards as `start`).
- Policy-governed scan steps may `start` with the edit-code author model, then `finish --model <scanner>`; finish resets `execution.started` to scan time so provenance does not cover the decision wait.
- When a separate agent did the step, `finish --model <executor>` on a done step replaces the start model.
  Finish appends `Started by <start model>; finished by <executor>.` to the step note and keeps `execution.started`.
  Stats read only `execution.model`, so they attribute the whole interval, dispatch time included, to the executor.
  We took that tradeoff for simplicity. `finish --skip` and slice finishes still refuse a model change.
- `start` refuses `blocked` slices and blocked lifecycle targets; run `unblock-slice --slice K` first for slice-level blocks.
- Existing tasks without execution metadata remain readable; `validate` reports warnings instead of inventing historical data.
- Slice kinds may declare `required_steps` separately from `step_template`: persisted slices must satisfy the stable structural minimum, while later template additions produce migration warnings instead of invalidating old tasks.

### Independent vulnerability scan

Every new implement slice includes `vulnerability-scan` after verify and before sharing.
Every new implement slice includes `plan-acceptance` after `grill-plan` and before `edit-code`.
Capture-by-test runs e2e evidence at 3 checkpoints around an implement slice: before code
(`map-current-state`, when cases already exist or are cheap to write), right after publish
(`e2e-evidence-publish`), and after the real deploy (`e2e-evidence-deploy`, gated by
`wait-for-deploy`). `e2e-evidence-publish`, `wait-for-deploy`, and `e2e-evidence-deploy` are
skippable (`requires_user_decision` + a skip rule); `map-current-state`'s e2e run is a lighter,
in-step choice covered by its own general skip rule, not a separate gate. The former single
`e2e-evidence` step is kept, unreferenced, only so pre-existing task files that already
recorded that key keep resolving guidance - new implement slices never use it.
`e2e-evidence-publish` runs after `wait-for-feedback`, immediately before `ready-for-release`.
A red E2E run there blocks `ready-for-release` unless the gap note names the blocker.
`wait-for-deploy` then observes the rollout, and `e2e-evidence-deploy` runs the same-or-more
cases against the real target env; a red run there is a live incident, not a release gate - the
release already shipped.
`plan-acceptance` writes the plan file `## Acceptance` section: env candidates, use cases, affected users plus error symptoms.
`e2e-evidence-publish` asks the user for an env (dev, local, or CI) and runs the `## Acceptance` cases there right after the PR merges; `e2e-evidence-deploy` re-runs them against the actual target env (`dev` or `staging`) once `wait-for-deploy` confirms rollout.
When toolbelt `test-user-registry` is registered (`references/test-users.yaml`), all 3 checkpoints reuse its personas instead of inventing accounts per case.
`e2e-evidence-publish` and `e2e-evidence-deploy` each write a numbered QA evidence report to `references/working/<slice-key>-e2e-run<N>.md`, in the format of the FCD-189 QA evidence comments (`e2e-evidence-deploy` reuses the same template, not a duplicate); `map-current-state`'s e2e run records pass/fail in the step note instead, no separate report.
The report has a verdict, setup, blockers, per-surface scenario tables, unit tests, dependencies, and release verification notes.
After the user agrees, `e2e-evidence-publish` posts the report as a Jira ticket comment and mirrors the verdict in `finish --note`.

1. The orchestrator asks the user whether the scan is required for that slice.
2. If accepted, the orchestrator may `start` with the edit-code author model to record the decision point, then `finish --model <scanner>` when the scan completes.
   Finish stores the scanner model and resets `execution.started` to scan time (not the decision wait).
3. The scanner reviews changed/generated code for vulnerabilities and records findings in the step note.
4. The step finishes only after findings are resolved or the remaining risk is explicitly accepted (finish model must differ from `edit-code.execution.model` and prefer higher-reasoning capability).
5. If the user declines, the orchestrator records `finish --skip --model <id> --reason '<user decision>'`.

`finish --skip` with user-declined wording satisfies the scan without a distinct scanner model.
The CLI does not recognize `vulnerability-scan` by name; it applies the generic `requires_user_decision` and `different_model_from_step` fields declared on any step kind.

### Step NEXT ACTION override

A step kind may set `next_action`.
When set, `instruction` prints that checklist instead of `instruction_packets.next_action`.
`wait-for-feedback` uses this for the review loop: classify, act, stay on the step.
Finish only on merge or abandon.
Python must not special-case the `wait-for-feedback` key.

### Migrating from v1 profile/phase model

v1 stored `task.orchestration.profile`, `cursor.phase`, and walked post-slice profile phases.
v2 replaces profiles with slice kinds on each slice and a two-field cursor only.
Remove `profile` and `phase` from task files; add `kind` to each slice; express setup and closing work as setup/closing slices in `plan.slices`.
See `projects/pi-agent-job-harness/workflow.md` in the weight-loss repo for the decision summary.

## Toolbelt and visualization

- `pi-job --task <t> layers [show|add|set|remove|rename|reorder]` - manage ordered `task.layers` bands (`name`, `description`, `references`).
  When non-empty, implement/spike/research slices need exactly one `--layer`.
  Empty registries remain valid for single-band tasks.
  On the first add, repeat `--bind SLICE=LAYER` for every existing layered-kind slice.
  The command adds the registry row and all bindings in one validated mutation.
  Invalid, duplicate, conflicting, or incomplete bindings leave the task unchanged.
  `layers add` creates `references/bigpicture.txt` stub when missing (shape contract + fictional spine example + per-layer TODOs); later edits print a slice survival report (agent updates the bigpicture call spine).
  Setup selects layers for the complete current journey, including unchanged or idle systems that explain a handoff.
- `pi-job --task <t> toolbelt` - list planning aids whose `suits` includes a slice kind present on the task (or pass `--kind K` to filter).
- `pi-job --task <t> toolbelt add <key> [--path P] [--status S] [--note N]` - register/update a planning aid as an `#Artifact` under `task.orchestration.artifacts` (idempotent; validates `<key>` against the catalog).
  Artifact statuses are `planned`, `in_progress`, `blocked`, `done`, and `skipped`.
  Keep aid files, PR bodies, and Jira comments current via `maintain`, not artifact status.
- `pi-job --task <t> maintain [add|remove] [--uri U] [--note N]` - list or upsert `orchestration.maintain[]` (`{uri, note}`).
  `uri` is a path, PR URL, or ticket URL. `note` says what current means and when to update.
  Plan and instruction packets print this list on every step.
  Aid `bigpicture` is the cross-layer call stacktrace (distinct from `sequence-diagram`).
  Aid `domain-vocabulary` is the task glossary at `references/glossary.yaml` (machine-readable; grow from research and grill).
  Aid `test-user-registry` is the reusable e2e persona/account list at `references/test-users.yaml`, shared across map-current-state, e2e-evidence-publish, and e2e-evidence-deploy; never store an inline secret, link `credentials_ref` to a vault instead.
  Durable concept notes live in `references/wiki/` with YAML `type`, `title`, and `status`.
  Type is one of `position`, `gateway`, `concept`, `evidence`.
  Step notes live in `references/working/` and stay off the index.
  Open `references/index.md` first; `create` writes that stub once and makes `wiki/` plus `working/`.
  `status` and `validate` warn when the index is missing, a wiki page lacks a valid `type`, a wiki page is unlisted, or markdown sits outside `wiki/` and `working/`.
  Reserved names `index.md` and `log.md` skip `type`.
  Aid `decision-review-deck` is the async decision deck (skill `decision-review-deck`; dated project markdown).
- `pi-job --task <t> files [--relative]` - print artifact paths one per line (absolute by default): everything under `references/` and `plans/`, plus registered `orchestration.artifacts` paths (including files outside the bundle).
  With `--relative`, in-bundle paths are bundle-relative; out-of-bundle registered paths stay absolute.
  Pipe to `grep`, `fzf`, or `$EDITOR "$(...)"`.
- `pi-job --task <t> show [--all] [--started] [--full] [--short] [--status s1,s2] [--color auto|always|never]` - render the task as a cursor-focused slice/step tree with a toolbelt footer.
  `--short` collapses consecutive `done` slices onto one line (`✓ a, b, c`).
  Skipped slices break the run.
  Expanded slices list the current step only.
  Ignored with `--all`.
  By default only the current cursor slice expands.
  `done`/`skipped` slices are completely header-only (no deps, repo_work, or steps) and omit `[kind/n/m]` (footer still has totals), except with `--status`: set `repo_work.worktree` paths are printed so agents can inventory recorded worktrees without `--all`.
  Executor models are omitted unless `--full`.
  `--started` additionally expands `in_progress`/`blocked` slices.
  `--all` expands every slice including finished ones.
  `--status` filters which slices are listed (and surfaces set worktrees on done/skipped; see above).
  `--color` tints status glyphs for humans (`✓` green, `✗` red, `▸` cyan, `⊘` yellow, `○`/`·` dim); default `auto` (TTY only, respects `NO_COLOR`).
- `pi-job --task <t> show --graph [--by-layer] [--status s1,s2]` - emit a Mermaid `flowchart TD` of slice `depends_on` edges on stdout (no tree chrome).
  Intended for terminal viewers via stdin, e.g. `pi-job --task <t> show --graph | uvx termaid`.
  `classDef` colors: green `done`, blue `in_progress` (and the non-done cursor slice), gray `planned`, red `blocked`, yellow `skipped`; unknown dep keys are orange `missing`.
  `--by-layer` groups nodes into subgraphs by `task.layers` order; unlayered kinds sit outside.
  Mutually exclusive with `--slice`; tree flags are ignored.
- `pi-job --task <t> show --slice KEY` - render one slice in full: goal, slice note, every step (key, status, model, note), and repo_work.
  Does not dump task-level context, plan note, or decisions.
  Tree flags (`--all`, `--started`, `--status`, `--full`) are ignored when `--slice` is set.
- `pi-job --task <t> markdown [--chronological] [--summary | --slice KEY]` - render a portable Markdown preview to stdout.
  Loads through `TaskStore`, validates, and never writes back.
  Uninitialized tasks (no `orchestration`) preview when the document validates.
  Document order: title/status, project, prominent `## Decisions` (current rows only; spill bodies inline; `_none_` when empty), context and remaining metadata (empty sections omitted), a default `## Contents` table of slices (key + title, with `(current)` and status; links to slice anchors), then slices/steps.
  Prefer Markdown when recording notes and decisions (`finish --note`, `add-decision`, `set-context`, `set-plan-note`).
  Decisions and nested notes render as blockquotes; context and plan notes render as Markdown prose.
  Titles and headings are escaped.
  The saved cursor slice and step are marked inline with `(current)`; orchestration is not dumped as a separate appendix.
  Default is the full dump.
  `--summary` keeps Decisions and Contents, then only slice headers and goals (no context/source/artifacts/steps/notes).
  `--slice KEY` keeps the document header and Decisions, then one slice in full; unknown keys fail closed.
  `--summary` and `--slice` are mutually exclusive.
  Default slice order follows `plan.slices`.
  `--chronological` sorts slices by the earliest non-empty `execution.started` or `execution.ended` on the slice or any step/final_step (no-timestamp slices after; plan order tie-break).
- Subagent instruction packets treat the emitted packet as sufficient context; they do not order inspecting the task store directly or opening full `profile.yaml`.
  Subagents must run `pi-job --task <t> markdown --slice <key>` first to load binding `## Decisions` plus that slice.
  For sibling-step evidence after decisions are loaded, the subagent prompt points at `pi-job --task <t> show --slice <key>`.
  Orchestrators dispatch subagents with the markdown --slice command; they do not paste a decisions dump.

The setup slice builds understanding before it asks the user to clarify or grill scope:

1. `confirm-layers` lists all catalog bands and confirms the complete current-journey stack.
2. `select-toolbelt` recommends aids, separates current-state aids from planning-only aids, and confirms the selection with the user.
3. `map-current-state` always fills the AS-IS bigpicture when layers exist and produces the other selected understanding aids.
4. `clarify-scope` and `grill` ask decisions grounded in those aids, not factual questions that repository evidence can answer.
5. `plan-slices` produces planning-only aids and can add clearly labelled TO-BE content without replacing the AS-IS baseline.
   When a non-setup slice already exists in `plan.slices`, confirm layers + toolbelt only - do not treat primary `add-slice` as the main action. Setup-only tasks keep primary `add-slice` guidance.

The catalog lives in `profile.yaml` under `toolbelt`.
Catalog entries may include an `example` build instruction; follow it when writing the aid file.

## Planning before code changes: create-plan / grill-plan / grill

**Setup slice** maps current behaviour before step `grill` interrogates overall task scope.

**Implement and spike slices** must lead with `create-plan` then `grill-plan` before other work in that slice.
Full wording lives in `plan_and_grill_guardrail` and the create-plan / grill-plan step guidance in `profile.yaml`.
Do not restate that contract here.

## Charting foggy work: wayfinder

When a task is too big and foggy to plan in one setup pass, the `setup` slice's `wayfinder` step (and any `fog` slice) charts the way to the destination one decision at a time, instead of forcing implement slices up front.
The map is the task file itself: `decisions` and slices, readable by any later session.

- `pi-job --task <t> wayfinder-context` - print the map reconstructed from the task file at the slice level (no step noise): the `DESTINATION` (`plan.note`), recorded `DECISIONS`, `IN PROGRESS / DONE` slices, the `FRONTIER` (planned slices whose dependencies are satisfied), and the `FOG` (planned slices still blocked, with their unmet dependencies).
  Read-only; reuses the same `is_actionable` logic as the Ready frontier.
- The `wayfinder` step drives the wayfinder skill (installed separately), using this task file as its issue tracker; the pi-job skill's Wayfinder section holds the map-to-task-file mapping.
  It loads the map with `wayfinder-context`, spawns as many subagents as needed to resolve unknowns (research the world, prototype to see, grill the user), records task-goal resolutions with `add-decision` (membership in `plan_and_grill_guardrail`), and grows the plan with `add-slice`.
  It creates `fog` slices for areas still too foggy or decidable only after other work, and implement/research/spike slices for work now clear.
- A `fog` slice (`clarify-scope → wayfinder → plan-slices`) is a deferred decision-branch, scheduled by `depends_on` so it is charted only once its prerequisites land.
  Its `wayfinder` step recurses, so charting one area can spawn further fog slices for its sub-fog.
- `grill` sharpens what the user already knows; `wayfinder` charts what nobody knows yet and schedules a resolver for each unknown.
  Grill is one tool wayfinder dispatches, alongside research, prototype, and task.

## Syncing recorded state with reality: sync

- `pi-job --task <t> sync [--status s1,s2]` - print a structured pipeline of slices worth re-verifying: by default, any `in_progress`/`blocked` slice, or any slice carrying an open PR; `--status` overrides the selection.
- Slices whose only open step is `pi-job-feedback` are non-blocking leftovers: they may appear under `Feedback leftover (non-blocking, no live verification required)` and do not count toward the ACTION REQUIRED slice total. Slices with any open recorded PR stay blocking even when only `pi-job-feedback` remains open. When zero blocking slices match, leftovers still print for awareness.
- `sync` is a pure task-file read: it never calls GitHub or Jira.
  The printed list is last-recorded state, not live remote status.
  The orchestrator (or per-slice subagents) must immediately run the pipeline for each listed slice; do not treat the listing alone as current status:
  1. checklist - verify PR/merge state and whether the recorded step/slice status still matches reality
  2. verify - `gh pr view <url>` + optional `git merge-base --is-ancestor <sha> main`
  3. `add-pr --status merged|closed` if the PR state changed
  4. `finish --note '<append-style evidence>'` to record what was found
  5. `advance` to move past the verified step when the current step is complete
  6. Jira ticket status update if applicable
  Do not report the list to the user as current until step 2 has run for every open PR (and every listed in_progress/blocked slice has been checked).
  Authoritative wording lives in `profile.yaml` `sync_pipeline_instructions` (emitted at the top of `sync` output).
## Repo work: worktrees and PRs

- `pi-job --task <t> set-worktree --slice K --repo R --path P` - record/update the filesystem worktree path for a slice's repo work (upsert; not filesystem-validated).
- `pi-job --task <t> set-worktree --slice K --repo R --clear` - remove the recorded worktree path for an **existing** repo entry; PR records are unchanged; fails if the repo entry was never created.
- `--path` and `--clear` are mutually exclusive.
  Neither is strictly required by argparse: omitting both prints the recommended path (see below) and exits non-zero without writing anything; recording still requires an explicit `--path`.
- Worktree convention: `$PI_JOB_WORKTREES/<slug>/<slice>/<repo>` (default worktree home `~/.local/share/pi-job/worktrees`; `PI_JOB_WORKTREES` overrides).
  The slug segment is the task bundle's directory name; a loose (non-bundle) YAML task has no slug, so the recommendation omits that segment and adds a note about projecting the task into the central home first.
  Recommendations are advisory only - `pi-job` never creates the directory or a git worktree.
- `pi-job --task <t> add-pr --slice K --repo R --url U --status open|merged|closed [--note N]` - record a PR for a slice's repo work, upserting by URL.
- `pi-job --task <t> show [--all]` - also renders each slice's `repo_work`: worktree path (or "not set") and each PR's status/url.
- Agents listing recorded worktrees: `show --status done` (set paths only), or `show --all` / `show --slice KEY` for full `repo_work`.

## Task storage backends

`--task` accepts `.yaml`, `.yml`, or an existing directory.
`open_task_store()` selects the backend from that shape; no separate storage flag is needed.

- **`YamlTaskStore`** (default) - a strictly validated, deterministically serialized YAML document.
  Mutations hold an advisory lock across load, validation, mutation, and atomic replacement.
  The lock file lives under `$XDG_CACHE_HOME/pi-job/locks/` (default `~/.cache`), keyed by a hash of the resolved task path, so task directories stay free of sibling `.*.yaml.lock` sentinels.
  Atomic replacement preserves the task file's existing permission mode.
- **`FsTaskStore`** (experimental) - a directory-backed backend.
  `task.title`/`task.status`/etc become files; `task.plan.slices[]` become subdirectories; `depends_on` becomes a directory of symlinks.
  Ordered collections use gapped numeric-prefix directory names (`0010-`, `0020-`, …) so inserts never require renaming siblings.

All backends implement the same `TaskStore` protocol.
Task data from every backend passes through the documented Pydantic task contract.

`create` supports YAML task paths.

## Migrating loose YAML into a bundle: project

- `pi-job --task <loose-source> project --to <slug-or-bundle-path>` - converts an old loose YAML task (and its sibling `<stem>.plans/` and other artifacts) into a new task bundle.
- Source must be loose `YamlTaskLayout`; bundles and directory stores are refused (nothing to convert).
- `--to` is a task slug (resolved under `$PI_JOB_TASKS`), a bundle directory, or its `task.yaml`; the destination is always a fresh `BundleTaskLayout`, never a loose YAML file or the experimental directory store.
- The destination `task.yaml` must not already exist (no `--force`).
- Document state is copied and verified against the source's canonical Pydantic representation; `<stem>.plans/` merges into `plans/`, other sibling directories are copied to the bundle root under their own name, and sibling files land under `references/`.
- On success, only the source yaml and its `<stem>.plans/` are deleted; other copied sibling dirs/files remain at the old location for manual cleanup.
- Any failure rolls back the freshly scaffolded destination bundle and leaves the source untouched.

## Slice kinds (contract reference)

| Kind | Role |
|---|---|
| `setup` | Explore, clarify, grill scope, chart the fog, select toolbelt, plan implement slices - typically once, first |
| `implement` | One atomic repo-scoped change: plan, grill plan, build, verify, ship, wait for feedback |
| `closing` | Cross-slice bookkeeping once implement slices are done - typically once, last |
| `research` | Investigation without code changes |
| `spike` | Time-boxed prototype; create-plan/grill-plan apply like implement |
| `fog` | Deferred decision-branch charted later via `depends_on`; records decisions and spawns the slices to resolve a foggy sub-area (no code changes) |
| `follow-work` | Observe a peer's Jira item until landing; capture understanding; spawn or decline follow-ups (no code changes) |

Machine-readable templates and policies live under `slice_kinds` and `step_kinds` in `profile.yaml`.
Run `pi-job profile` or `pi-job kinds list` for the authoritative kind catalog (kinds can change without Python edits).

## Example task file shape

Illustrative only - types and structure, not a real work file:

```yaml
# Managed by pi-job. Prefer pi-job commands over manual edits.
title: Example bounded change
status: in_progress
source:
  jira: ""
  discovered: "2026-01-01"
  context: Short discovery note for why this task exists.
project:
  key: example
  name: Example Project
  route: projects/example/workflow.md
  context: Where this work lives in the repository.
context: Free-form background the agent should read before acting.
orchestration:
  cursor:
    slice: wire-api
    step: grill-plan
  policy:
    coding_execution:
      subagent_required: true
      lower_power_model_preferred: true
      orchestrator_reviews_subagent: true
      exceptions: []
  artifacts: {}
decisions: []
plan:
  note: High-level plan note.
  slices:
    - key: wire-api
      kind: implement
      title: Wire API endpoint
      goal: Return expiration in the status response.
      status: in_progress
      note: ""
      repos: [graphius]
      depends_on: []
      repo_work: {}
      steps:
        - key: create-plan
          title: Create plan
          status: done
          note: "Plan file: task.plans/wire-api.md"
        - key: grill-plan
          title: Grill the plan file
          status: in_progress
          note: ""
      final_steps: []
```

### Task field contract

Every field below has a corresponding Pydantic `Field` description in `bin/pi-job`.
Models use strict types and reject unknown fields.

| Path | Type | Meaning |
|---|---|---|
| `title` | string | Human-readable task title. |
| `status` | status enum | Persisted overall status (compat only). Display ignores it and derives from slice statuses. |
| `source` | object | Jira reference, discovery identifier, and discovery context. |
| `project` | object | Stable project key, name, workflow route, and project context. |
| `context` | string | Free-form background required before acting. |
| `orchestration` | object or null | Saved cursors, policy, artifacts, maintain list, and content digest. |
| `decisions[]` | decision | Date, product/scope rationale, and source for a binding decision (not step evidence). |
| `plan.note` | string | High-level plan context. |
| `plan.slices[]` | slice | Ordered atomic delivery units. |
| `slice.key` | string | Stable identity used by dependencies and the cursor. |
| `slice.kind` | string | Key looked up in `profile.yaml.slice_kinds`. |
| `slice.title` / `goal` | string | Human name and bounded completion outcome. |
| `slice.status` / `note` | status enum / string | Lifecycle state and recorded evidence. |
| `slice.execution` | execution or null | Slice-level executor model and UTC timestamps. |
| `slice.repos[]` | string list | Repositories changed by the slice. |
| `slice.depends_on[]` | string list | Slice keys that must finish first. |
| `slice.repo_work` | repository map | Worktree and pull-request state keyed by repository. |
| `slice.steps[]` | step list | Ordered primary work. |
| `slice.final_steps[]` | step list | Ordered terminal or cleanup work. |
| `step.key` / `title` | string | Stable step identity and human name. |
| `step.status` / `note` | status enum / string | Lifecycle state and evidence. |
| `step.execution` | execution or null | Executor model, start timestamp, and optional end timestamp. |

### Source vs context vs maintain

Three distinct homes for prose and metadata.
Do not store Jira keys only in `task.context` or `maintain`; use `set-source --jira`.

| Home | Path | Purpose | Mutation command |
|---|---|---|---|
| Discovery metadata | `task.source.{jira,discovered,context}` | Where/when/why the task was discovered | `set-source` (merge) |
| Task background | `task.context` | Free-form prose agents read before acting | `set-context` (replace) |
| Live surfaces | `orchestration.maintain[]` | URIs the orchestrator must keep current (PR bodies, Jira comments, aid files) | `maintain add/remove` |

Naming collision:

- `task.source.context` = brief discovery note ("why we opened this task").
- `task.context` = durable background for execution.
- `task.project.context` = where the work lives in the repo (set via `set-project --context`).

The status enum is `planned`, `in_progress`, `blocked`, `done`, or `skipped`.
`status` / `list` / `markdown` report overall task status derived from `plan.slices[].status` (blocked > in_progress > terminals > planned); the top-level `status` field is ignored.
Pull-request status is `open`, `merged`, or `closed`.
Profile models document artifact rules and gates, toolbelt aids, step kinds, slice policies, and slice kinds in the same way.

What `pi-job` cares about most:

- `orchestration` - must exist after `create`; holds cursors, policy, artifacts, and maintain
- `orchestration.cursors[]` - owned claims `{owner, slice, claimed_at, last_seen, harness, session_ref}` (hard cut; no single `cursor`).
- `owner` is the session ID and `harness` names the session runner.
- `plan.slices[].kind` - selects slice-kind policies and explains step templates
- `plan.slices[].status` - authority for overall task status in status/list/markdown
- `plan.slices[].steps` plus `final_steps` - sequential work; active step is derived as first non-terminal
- `decisions` and `orchestration.artifacts` - durable notes and artifact gates
- `orchestration.maintain[]` - `{uri, note}` surfaces the orchestrator must keep current

## Agent dev notes

Notes for agents (and humans) changing the harness Python, not for orchestrating tasks.

Prefer this shape when extending interrupt / sidecar / render behaviour.
Put side effects on the edge; keep the middle pure.

### Functional style

Write new `pi-job` Python in a functional style.

- Prefer pure functions that take data in and return new data out.
- Keep transforms immutable: build new mappings, lists, and dataclasses; do not mutate task dicts or slice objects in place outside the store write path.
- Put I/O, clocks, argparse, printing, and process exits only at the edge (`cmd_*`, store open/close, `atomic_write_*`).
- Prefer small named helpers over a static utility class when the surface is a set of transforms (example: layer registry helpers, not a `TaskLayers` class).
- Use a `@dataclass(frozen=True)` (or plain dataclass) for grouped return values when a tuple is unclear.
- Avoid hidden mutable module state for feature logic; cache only for loaders such as `load_profile_contract()`.

### Shape

Layouts and stores live in `pi_job_harness.store`.
Host and install paths live in `pi_job_harness.layout`.
Mailbox behavior lives in `pi_job_harness.messaging`.

| Layer | Owns | Does not |
|---|---|---|
| `PiJobLayout` | XDG config/cache, `PI_JOB_TASKS` / `PI_JOB_ARCHIVE` / `PI_JOB_WORKTREES`, shipped `profile.yaml`, overlay path, YAML lock path | Task YAML I/O, mailbox paths |
| `YamlTaskLayout` / `TaskLayout` | Plans root and store-managed sibling path arithmetic | `_inbox` paths, clock, I/O, profile text |
| `YamlTaskStore` (and other stores) | Task YAML and store-managed `.plans/` reads/writes under `exclusive()` | Mailbox I/O, hardcoded instruction/packet bodies |
| `messaging/` | Address, message, `_inbox` paths, mailbox I/O, formatting, service facade, and `msg` argparse/`cmd_msg` | Task YAML mutation |
| `render_*` / packet helpers | Pure strings from task mappings, injected plan bodies, and profile templates | Disk reads, mutations |
| `cmd_*` | Argparse, validate-at-edge, open store, load bytes for render, print | Business mutation logic duplicated outside the store |

### Sibling `.plans/` (YAML)

| Concern | Store / layout API | Notes |
|---|---|---|
| Slice plan stub | `ensure_slice_plan_stub` | Profile `slice_plan_stub`; create-plan kinds only; atomic write under lock |
| Findings log | `add_finding` → `layout.findings_file()` (`_findings.md`) | Append-only; header from `findings_file_header` |
| Decision spill | `add_decision(..., spill_body=, spill_path=)` | YAML `add-decision` always spills; YAML row is claim + `path`; `cmd_*` supplies `spill_path`; `--slug` or derived claim slug |
| Mailbox | `MessageService` → `MailboxPaths` (`_inbox`) | Unique files; no task advisory lock |
| Block + optional gate | `block_slice(..., gate=)` | One mutation (status/note + `depends_on`) |

CLI must not `write_text` these sidecars directly.
Clocks and path stamps live in their I/O edge (`messaging/`, store, or `cmd_*`), not in layout.

### Profile vs Python

Instruction and coaching bodies live in `profile.yaml` (`instruction_packets`, `loop_packets`, `cli_help`, `interrupt_park_steps`, and optional step-kind `next_action`).
Python loads and formats them; it must not hardcode parallel copy.
Examples: `status_interrupt_hint`, `investigate_interrupt`, `loop_packets.manager`, `loop_packets.worker`, `slice_plan_stub`, `findings_file_header`, `bigpicture_stub`, `references_index_stub`, `references_read_first`.

### Render

`markdown --slice` is lean by default (slice body + optional injected plan file).
Opt in with `--with-decisions` / `--with-preamble`.
`cmd_markdown` reads plan file bytes at the edge and passes `plan_bodies` / `plan_labels` into pure `render_task_markdown`.
It also constructs `DecisionIndex` (spill-body I/O + SUPERSEDES filter) and passes that in.

### Class boundaries

Default to pure free functions (see Functional style).
Use a named class only when one object owns a coherent feature surface (formatting, export, layout, policy) with shared construction state.
Keep free functions for thin wiring (`cmd_*`, argparse, store open/close) and for pure transforms.
Example: `SliceDependencyMermaid` owns all Mermaid `depends_on` graph formatting; `show --graph` only constructs it and prints `.render(task)`.
`ReferenceKnowledgeLint` owns bundle `references/` frontmatter lint and the index stub write.
`status`, `validate`, and `create` only construct it and print or call `ensure_index()`.
`DecisionIndex` owns SUPERSEDES filtering, spill-body resolve, the one-line claim, and `## Decisions`.
`markdown` and `add-decision` only construct it and print or write the thin YAML row.
`MessageService` owns send, list, and read operations.
`MailboxPaths` owns all `_inbox` path arithmetic.
`PiJobLayout` owns host and install path arithmetic (`pi_job_harness/layout.py`).
Do not re-resolve `XDG_*` or `PI_JOB_TASKS` / `PI_JOB_ARCHIVE` / `PI_JOB_WORKTREES` in other modules.
`messaging/cli.py` owns the `msg` parser and `cmd_msg`.
`app.py` registers that parser.
`cmd_msg` applies CLI policy through host process helpers, then invokes the service and prints.
Do not scatter matching helpers (`node_id`, `classDef`, edge assembly) beside unrelated `show` tree code.
Follow the same pattern when adding similar exporters or viewers.

### Residual (acceptable)

- `load_profile_contract()` inside packet/`render_*` helpers (cached; same pattern as the rest of the harness).
- Findings append is read-modify-write under the task lock (required for append-only markdown).
- Nested `exclusive()` reuses `_lock_depth` (spill write + YAML mutate in one outer lock).

### Verify harness changes

Contributors verify harness edits in the chezmoi source tree or a slice worktree.
Do not use `~/.local/bin/pi-job` until `chezmoi apply` lands the change.

| Target | Path | When |
|---|---|---|
| Verify (pre-apply) | `dot_local/share/pi-job-harness/` in chezmoi source, or slice `repo_work.worktree` when set | After Python, profile, or test edits |
| Apply (publish) | explicit `--source-path` for changed harness files only | After verify passes |
| PATH wrapper | `~/.local/bin/pi-job` → applied copy | Optional smoke after apply; not pre-apply verify |

From the harness package directory:

```bash
uvx ruff@latest check .
env -u PI_JOB_OWNER uv run --with pydantic --with pyyaml python tests/executable_test_pi_job.py
uvx --from . pi-job --help
```

Tests resolve `PI_JOB` to `bin/executable_pi-job` beside this package.
They never call `shutil.which("pi-job")` or `~/.local/bin/pi-job`.

The test runner `run()` strips `$PI_JOB_OWNER` before every subprocess.
When you invoke tests or CLI commands manually, prefix with `env -u PI_JOB_OWNER` for the same behaviour.

#### Chezmoi apply

After verify passes, apply only explicit source paths for files you changed.
Do not run unattended `chezmoi apply` on the whole dotfiles tree.
Run these commands from the chezmoi source root (the directory that contains `dot_local/`).

```bash
chezmoi apply --source-path dot_local/share/pi-job-harness/README.md
chezmoi apply --source-path dot_local/share/pi-job-harness/tests/executable_test_pi_job.py
chezmoi apply --source-path dot_agents/skills/pi-job/SKILL.md
chezmoi apply --source-path AGENTS.md
```

Expect TTY prompts when the applied destination is dirty.
`__pycache__` under `~/.local/share/pi-job-harness/` can block or pollute apply.
Clean those directories or apply explicit paths instead of a blind full apply.

#### Docs-with-model-cuts

When you change store code, task Pydantic models, or CLI behaviour, update these surfaces together (docs-with-model-cuts):

- README **Agent dev notes** and **Test** (this file)
- pi-job skill **Harness Python contributions** (`dot_agents/skills/pi-job/SKILL.md`)
- Root `AGENTS.md` pi-job harness note

### Check

Run the commands in **Verify harness changes** after Python edits (see Test below).

## Test

Behavior tests cover YAML task fixtures and the directory-backed store.

When contributing Python changes under this package, also run:

```bash
uvx ruff@latest check .
```

`pyproject.toml` configures ruff so extensionless chezmoi scripts (`bin/executable_pi-job`, `tests/executable_test_pi_job.py`) are included.

Do not use `~/.local/bin/pi-job` or PATH `pi-job` for pre-apply verify.
The test suite uses the package-local `bin/executable_pi-job` shim, not the applied wrapper.

```bash
# from this package directory (chezmoi source):
env -u PI_JOB_OWNER uv run --with pydantic --with pyyaml python tests/executable_test_pi_job.py
env -u PI_JOB_OWNER uv run --with pydantic --with pyyaml python tests/test_stats_report.py
# installed copy may name this tests/test_pi_job.py:
env -u PI_JOB_OWNER uv run --with pydantic --with pyyaml python tests/test_pi_job.py
uvx --from . pi-job --help
```
