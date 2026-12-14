"""Execution profile documents and the validated contract loader.

Separate from task.py: this module owns profile.yaml shape, not task YAML shape.
"""

from __future__ import annotations

import re
from collections.abc import Mapping
from functools import lru_cache
from pathlib import Path
from typing import Any

from pydantic import Field, RootModel, ValidationError, model_validator

from pi_job_harness.errors import die
from pi_job_harness.layout import PACKAGE_DIR, PiJobLayout
from pi_job_harness.task import (
    CodingExecutionPolicyDocument,
    ExecutionOwner,
    StrictDocument,
)


def resolve_profile_path(package_dir: Path) -> Path:
    """Return the execution-profile path for this install layout.

    Source and editable installs load the tree-root file.
    A wheel install loads the copy placed next to this module at build time.
    """
    return PiJobLayout.from_environ(package_dir=package_dir).profile_yaml


PROFILE = resolve_profile_path(PACKAGE_DIR)
PROFILE_OVERLAY_ENV = PiJobLayout.PROFILE_OVERLAY_ENV


def default_profile_overlay_path() -> Path:
    """Return the host overlay path when `PI_JOB_PROFILE_OVERLAY` is unset."""

    return PiJobLayout.from_environ().default_profile_overlay_yaml


def resolve_profile_overlay_path() -> Path | None:
    """Return the overlay file to merge, or None when overlay is off or absent."""

    return PiJobLayout.from_environ().profile_overlay_to_load()


def merge_profile_mappings(base: Mapping[str, Any], overlay: Mapping[str, Any]) -> dict[str, Any]:
    """Deep-merge profile mappings: maps merge; lists and scalars replace."""

    merged = dict(base)
    for key, value in overlay.items():
        existing = merged.get(key)
        if isinstance(existing, dict) and isinstance(value, dict):
            merged[key] = merge_profile_mappings(existing, value)
        else:
            merged[key] = value
    return merged


def _profile_cache_key(path: Path | None) -> tuple[str, int]:
    if path is None:
        return ("", 0)
    try:
        return (str(path), path.stat().st_mtime_ns)
    except OSError:
        return (str(path), 0)


class OrchestrationDefaultsDocument(StrictDocument):
    """Task-independent defaults for the owned-cursor claim layer."""

    claim_stale_after_hours: float = Field(
        default=24.0,
        description=(
            "Claim staleness TTL: a claim is stale when now - last_seen exceeds this many "
            "hours. No heartbeat daemon; mutating commands for an owner bump last_seen."
        ),
    )


class ArtifactGateDocument(StrictDocument):
    """Artifact that must exist before a governed step can complete."""

    key: str = Field(description="Artifact identifier recorded by the task.")
    required: bool = Field(description="Whether the gate is mandatory when its condition applies.")
    when: str = Field(description="Human-readable condition under which the gate applies.")
    source: str = Field(description="Task evidence used to decide whether the gate is satisfied.")
    output: str = Field(description="Expected durable output when the gate is satisfied.")


class ArtifactRuleDocument(StrictDocument):
    """Reusable rule for producing and validating an artifact."""

    key: str = Field(description="Stable artifact-rule identifier; must match its mapping key.")
    purpose: str = Field(description="Why the artifact exists.")
    trigger: str = Field(description="Condition that makes the artifact relevant.")
    inputs: list[str] = Field(description="Task or session inputs used to produce the artifact.")
    outputs: list[str] = Field(description="Expected files, links, or records.")
    guardrails: list[str] = Field(description="Constraints that govern artifact production.")
    validator: str = Field(description="Evidence required to consider the artifact complete or skipped.")


class ToolbeltAidDocument(StrictDocument):
    """Optional planning aid suggested for selected slice kinds."""

    key: str = Field(description="Stable aid identifier; must match its mapping key.")
    title: str = Field(description="Human-readable aid name.")
    purpose: str = Field(description="Planning question or risk the aid addresses.")
    suits: list[str] = Field(description="Slice kinds for which this aid is useful.")
    example: str | None = Field(default=None, description="Optional concise usage example.")


class RecordChannelsDocument(StrictDocument):
    """Channel catalog and packet blurbs. Channel ids are profile-owned; Python validates membership only."""

    catalog: str = Field(description="Full channel map printed by `pi-job channels`.")
    blurbs: dict[str, str] = Field(description="One-line blurbs keyed by channel id for RECORD RESULTS packets.")


class RequiredSkillDocument(StrictDocument):
    """Skill a step must load. The harness resolves the file; profile text does not."""

    key: str = Field(description="Skill directory name under ~/.agents/skills. Not a path.")
    owns: str = Field(description="What this skill owns. Printed on LOAD BEFORE ACTING and AHEAD.")
    when: str | None = Field(default=None, description="When to load it, printed after the resolved path.")
    hold: str | None = Field(
        default=None,
        description=(
            "Warning printed on AHEAD while this step is still later in the slice. "
            "Example: Do not open a PR before this step."
        ),
    )

    @model_validator(mode="after")
    def validate_skill(self) -> RequiredSkillDocument:
        if re.fullmatch(r"[a-z0-9]+(?:-[a-z0-9]+)*", self.key) is None:
            raise ValueError(
                f"required skill key must be a kebab-case skill name, not a path, got {self.key!r}"
            )
        if not self.owns.strip():
            raise ValueError(f"required skill {self.key!r} must say what it owns")
        if self.when is not None and not self.when.strip():
            raise ValueError(f"required skill {self.key!r} has an empty when")
        if self.hold is not None and not self.hold.strip():
            raise ValueError(f"required skill {self.key!r} has an empty hold")
        return self


class StepKindDocument(StrictDocument):
    """Live execution contract looked up by persisted step key."""

    key: str = Field(description="Stable step-kind identifier; must match its mapping key.")
    title: str = Field(description="Default title used when creating a step.")
    owner: ExecutionOwner = Field(description="Actor responsible for executing the step.")
    record_channels: list[str] = Field(
        description="Non-empty channel ids emitted in RECORD RESULTS for this step; each must exist in record_channels.blurbs.",
    )
    requires_user_decision: bool = Field(default=False, description="Whether execution requires an explicit user choice.")
    different_model_from_step: str | None = Field(
        default=None,
        description="Step key whose recorded executor model must differ from this step's model.",
    )
    validators: list[str] = Field(default_factory=list, description="Evidence checks shown to the orchestrator.")
    required_skills: list[RequiredSkillDocument] = Field(
        default_factory=list,
        description=(
            "Skills instruction prints under LOAD BEFORE ACTING. "
            "The harness resolves each key to ~/.agents/skills/<key>/SKILL.md. "
            "The same entries drive the AHEAD preview of later steps."
        ),
    )
    skip_rule: str | None = Field(default=None, description="Condition under which the step may be skipped.")
    guidance: str | None = Field(default=None, description="Deterministic execution guidance included in instructions.")
    next_action: str | None = Field(
        default=None,
        description=(
            "When set, instruction prints this NEXT ACTION checklist instead of "
            "instruction_packets.next_action. Supports the same placeholders as that packet."
        ),
    )
    artifact_gates: list[ArtifactGateDocument] = Field(default_factory=list, description="Artifacts required by this step.")

    @model_validator(mode="after")
    def validate_required_skills(self) -> StepKindDocument:
        seen: list[str] = []
        duplicates: list[str] = []
        for skill in self.required_skills:
            if skill.key in seen:
                duplicates.append(skill.key)
            else:
                seen.append(skill.key)
        if duplicates:
            raise ValueError(
                f"step kind {self.key!r} repeats required_skills: {', '.join(duplicates)}"
            )
        return self


class SlicePoliciesDocument(StrictDocument):
    """Policies applied to all slices of one kind."""

    coding_execution: CodingExecutionPolicyDocument | None = Field(
        default=None,
        description="Delegation policy for code-changing slices.",
    )
    no_code_changes: bool = Field(default=False, description="Whether the slice kind prohibits code changes.")


class SliceKindDocument(StrictDocument):
    """Live contract and creation template for one class of slice."""

    key: str = Field(description="Stable slice-kind identifier; must match its mapping key.")
    title: str = Field(description="Human-readable slice-kind name.")
    description: str = Field(description="Purpose and lifecycle role of the slice kind.")
    policies: SlicePoliciesDocument = Field(default_factory=SlicePoliciesDocument, description="Policies applied to this kind.")
    step_template: list[str] = Field(description="Ordered step keys created for new slices of this kind.")
    required_steps: list[str] | None = Field(
        default=None,
        description="Stable structural minimum for persisted slices; defaults to the creation template.",
    )


class CliHelpAddDecisionDocument(StrictDocument):
    """Argparse help for add-decision (profile is the only body)."""

    command: str = Field(description="Subparser help/description for add-decision.")
    note: str = Field(description="Help text for add-decision --note.")
    slug: str = Field(description="Help text for add-decision --slug.")
    plan_file: str = Field(description="Help text for add-decision --plan-file.")


class CliHelpFinishDocument(StrictDocument):
    """Argparse help for finish channel-related flags (profile is the only body)."""

    note: str = Field(description="Help text for finish --note.")


class CliHelpMutationDocument(StrictDocument):
    """Argparse help for a mutation subcommand (profile is the only body)."""

    command: str = Field(description="Subparser help/description.")
    note: str = Field(description="Extended help for flags or usage.")


class CliHelpDocument(StrictDocument):
    """CLI help snippets owned by the profile. Python must not hardcode these strings."""

    add_decision: CliHelpAddDecisionDocument = Field(description="Help for add-decision.")
    compact_done: CliHelpMutationDocument = Field(description="Help for compact-done.")
    set_step_note: CliHelpMutationDocument = Field(description="Help for set-step-note.")
    set_slice_note: CliHelpMutationDocument = Field(description="Help for set-slice-note.")
    set_source: CliHelpMutationDocument = Field(description="Help for set-source.")
    set_slice: CliHelpMutationDocument = Field(description="Help for set-slice.")
    layers: CliHelpMutationDocument = Field(description="Help for layers.")
    msg: CliHelpMutationDocument = Field(description="Help for the durable task message bus.")
    finish: CliHelpFinishDocument = Field(description="Help for finish channel-related flags.")


class InstructionPacketsDocument(StrictDocument):
    """Required instruction text blocks. Profile is the single source of truth; no Python fallbacks."""

    todo_tracking: str = Field(description="Todo-tracking lines in every instruction packet. Supports {cursor}.")
    future_work: str = Field(description="Future-work capture lines in every instruction packet.")
    record_results_intro: str = Field(
        description=(
            "Intro lines for RECORD RESULTS in execution instruction packets. "
            "Use literal TASK_FILE / SLICE_KEY command hints (not interpolated paths). Supports {cursor}."
        )
    )
    task_record_discipline: str = Field(
        description=(
            "Legacy full task-record discipline text kept in the profile for reference and CLI help. "
            "Execution packets use record_results_intro plus step-scoped channel blurbs instead."
        )
    )
    next_action: str = Field(
        description=(
            "Concrete next-action checklist at the top of every instruction packet. "
            "Name subcommands only (not a full pi-job --task command line). "
            "Supports {owner}."
        )
    )
    pick_next_slice: str = Field(
        description=(
            "Instruction packet body when the current slice has no unfinished steps. "
            "Orchestrator must pick from Ready via show then claim. "
            "Name subcommands only (not a full pi-job --task command line). "
            "Supports {owner}."
        )
    )
    blocked_slice: str = Field(
        description=(
            "Instruction packet body when the claimed slice is blocked. "
            "Not pick-next. Do not finish --slice-only. Unblock first. "
            "Name subcommands only (not a full pi-job --task command line). "
            "Supports {owner}."
        )
    )
    orchestrator: str = Field(description="Orchestrator-owned step execution guidance.")
    subagent_orchestrator: str = Field(
        description=(
            "Orchestrator dispatch guidance when the step owner is subagent. "
            "Use literal TASK_FILE / SLICE_KEY command hints (not interpolated paths)."
        )
    )
    subagent_prompt: str = Field(
        description=(
            "Subagent-facing prompt body. Supports {cursor}. "
            "Use literal TASK_FILE / SLICE_KEY command hints (not interpolated paths)."
        )
    )
    plan_todo: str = Field(description="Todo guidance appended to `pi-job plan` output.")
    missing_task_hint: str = Field(
        description="Error text when --task path is missing. Supports {task_file}."
    )
    out_of_band_edit_warning: str = Field(
        description=(
            "Stderr warning when orchestration.content_digest does not match semantic content. "
            "Supports {task_file}. Profile is the only body; Python must not hardcode the message."
        )
    )
    seed_slice_plans: str = Field(description="Preamble for SEED SLICE PLAN FILES NOW blocks after add-slice/bootstrap.")
    plan_slices_seeded_banner: str = Field(
        description=(
            "One-line banner injected into plan-slices instruction when plan.slices is "
            "already non-empty. Profile is the only body."
        )
    )
    grill_before_cursor: str = Field(
        description=(
            "Grill-first then create pattern with finish --reconcile backfill. "
            "Documented in README; referenced from setup guidance. Profile is the only body."
        )
    )
    slice_plan_stub: str = Field(
        description=(
            "Markdown body written when add-slice auto-creates a missing plan file. "
            "Supports {key}, {goal}, {depends_on}. Profile is the only body."
        )
    )
    findings_file_header: str = Field(
        description=(
            "Preamble written once when YamlTaskStore.create/append creates the "
            "layout findings file (`<stem>.plans/_findings.md`). Profile is the only "
            "body; path ownership is YamlTaskLayout / YamlTaskStore."
        )
    )
    bigpicture_stub: str = Field(
        description=(
            "Body written once as references/bigpicture.txt when layers are first "
            "registered and the file is missing. Supports {stub_marker}, {top_layer}, "
            "{bottom_layer}, {layer_names}, {layer_bands}, {bigpicture_path}. "
            "Profile is the only body; Python must not hardcode the spine shape."
        )
    )
    references_index_stub: str = Field(
        description=(
            "Body written once as references/index.md when create scaffolds a bundle "
            "and the file is missing. Profile is the only body; Python must not "
            "hardcode the concept-map shape."
        )
    )
    references_read_first: str = Field(
        description=(
            "One-line STEP coaching on bundle tasks: open references/index.md "
            "before the slice plan. Profile is the only body."
        )
    )
    status_interrupt_hint: str = Field(
        description=(
            "One-line status coaching when the saved cursor sits on an interrupt-park "
            "step (see ProfileDocument.interrupt_park_steps). Profile is the only body."
        )
    )
    investigate_interrupt: str = Field(
        description=(
            "Body printed by `pi-job investigate`. Supports {task_file}, {cursor_label}, "
            "{topic}, {pointer}, {source}, {finding_status}. Profile is the only body; "
            "Python must not hardcode the packet."
        )
    )
    maintain_header: str = Field(
        description=(
            "Heading for the keep-current inventory in plan/instruction packets. "
            "Profile is the only body."
        )
    )
    maintain_empty: str = Field(
        description=(
            "Body when orchestration.maintain is empty. "
            "Use literal TASK_FILE command hints. Profile is the only body."
        )
    )
    maintain_item: str = Field(
        description=(
            "One maintain row. Supports {uri} and {note}. Profile is the only body."
        )
    )


class LoopInstructionPacketsDocument(RootModel[dict[str, str]]):
    """Named, task-independent packets printed by `pi-job loop`."""

    root: dict[str, str] = Field(
        description="Loop packets keyed by exact CLI type name. Manager and worker packets are required."
    )

    @model_validator(mode="after")
    def validate_packets(self) -> LoopInstructionPacketsDocument:
        missing = [name for name in ("manager", "worker") if name not in self.root]
        if missing:
            raise ValueError(f"loop_packets missing required packets: {', '.join(missing)}")
        invalid_names = [
            name
            for name in self.root
            if re.fullmatch(r"[a-z][a-z0-9]*(?:-[a-z0-9]+)*", name) is None
        ]
        if invalid_names:
            rendered = ", ".join(repr(name) for name in invalid_names)
            raise ValueError(
                "loop_packets names must be lowercase CLI identifiers "
                f"(letters, digits, and single hyphens): {rendered}"
            )
        empty = [name for name, body in self.root.items() if not body.strip()]
        if empty:
            raise ValueError(f"loop_packets contains empty packet bodies: {', '.join(empty)}")
        return self


class ProfileDocument(StrictDocument):
    """Complete live execution profile loaded by every command."""

    orchestration_defaults: OrchestrationDefaultsDocument = Field(
        default_factory=OrchestrationDefaultsDocument,
        description="Task-independent defaults for the owned-cursor claim layer (e.g. staleness TTL).",
    )
    artifact_rules: dict[str, ArtifactRuleDocument] = Field(description="Artifact rules keyed by stable identifier.")
    toolbelt: dict[str, ToolbeltAidDocument] = Field(description="Planning aids keyed by stable identifier.")
    pr_template_guardrail: str = Field(description="Shared pull-request template guidance expanded into relevant rules.")
    plan_and_grill_guardrail: str = Field(description="Shared create-plan and grill-plan execution guidance.")
    sync_pipeline_instructions: str = Field(
        description=(
            "Mandatory ACTION REQUIRED body for sync output: offline read-only checklist; "
            "orchestrator must run live gh/Jira verification. Python must not duplicate a fallback body."
        )
    )
    cli_help: CliHelpDocument = Field(
        description="CLI help snippets for channel-sensitive commands. Profile is the only body; Python must not hardcode them."
    )
    loop_packets: LoopInstructionPacketsDocument = Field(
        description="Named, task-independent instruction packets selected by `pi-job loop --type NAME`."
    )
    instruction_packets: InstructionPacketsDocument = Field(
        description="Required instruction text blocks. All packet bodies live here; Python must not duplicate them."
    )
    record_channels: RecordChannelsDocument = Field(
        description="Channel catalog and blurbs. Python validates step_kinds.record_channels membership only."
    )
    interrupt_park_steps: list[str] = Field(
        description=(
            "Step keys that park the cursor for user decision (grill/clarify). "
            "status prints instruction_packets.status_interrupt_hint when the "
            "saved cursor step is in this list. Each entry must exist in step_kinds."
        )
    )
    step_kinds: dict[str, StepKindDocument] = Field(description="Step execution contracts keyed by persisted step key.")
    slice_kinds: dict[str, SliceKindDocument] = Field(description="Slice contracts keyed by slice kind.")

    @model_validator(mode="after")
    def validate_catalog_references(self) -> ProfileDocument:
        catalogs: tuple[tuple[str, Mapping[Any, Any]], ...] = (
            ("artifact_rules", self.artifact_rules),
            ("toolbelt", self.toolbelt),
            ("step_kinds", self.step_kinds),
            ("slice_kinds", self.slice_kinds),
        )
        for catalog_name, catalog in catalogs:
            mismatches = [key for key, item in catalog.items() if item.key != key]
            if mismatches:
                raise ValueError(f"{catalog_name} entries whose key field does not match: {', '.join(mismatches)}")

        known_steps = set(self.step_kinds)
        unknown_park = [step for step in self.interrupt_park_steps if step not in known_steps]
        if unknown_park:
            raise ValueError(
                "interrupt_park_steps references unknown step kinds: "
                + ", ".join(unknown_park)
            )
        for key, kind in self.slice_kinds.items():
            unknown = [step for step in [*kind.step_template, *(kind.required_steps or [])] if step not in known_steps]
            if unknown:
                raise ValueError(f"slice kind {key!r} references unknown steps: {', '.join(unknown)}")
            missing_from_template = [
                step for step in (kind.required_steps or []) if step not in kind.step_template
            ]
            if missing_from_template:
                raise ValueError(
                    f"slice kind {key!r} requires steps absent from its creation template: "
                    f"{', '.join(missing_from_template)}"
                )
        known_channel_ids = set(self.record_channels.blurbs)
        for key, step in self.step_kinds.items():
            if step.different_model_from_step and step.different_model_from_step not in known_steps:
                raise ValueError(
                    f"step kind {key!r} requires a different model from unknown step "
                    f"{step.different_model_from_step!r}"
                )
            if not step.record_channels:
                raise ValueError(f"step kind {key!r} must declare non-empty record_channels")
            unknown_channels = [channel for channel in step.record_channels if channel not in known_channel_ids]
            if unknown_channels:
                raise ValueError(
                    f"step kind {key!r} references unknown record_channels: {', '.join(unknown_channels)}"
                )
        known_kinds = set(self.slice_kinds)
        for key, aid in self.toolbelt.items():
            unknown_suits = [suit for suit in aid.suits if suit not in known_kinds]
            if unknown_suits:
                raise ValueError(
                    f"toolbelt aid {key!r} references unknown slice kinds: {', '.join(unknown_suits)}"
                )
        return self


def load_profile_contract() -> dict[str, Any]:
    overlay = resolve_profile_overlay_path()
    return _load_profile_contract_cached(_profile_cache_key(PROFILE), _profile_cache_key(overlay))


@lru_cache(maxsize=8)
def _load_profile_contract_cached(
    shipped_key: tuple[str, int],
    overlay_key: tuple[str, int],
) -> dict[str, Any]:
    from pi_job_harness.store.yaml_io import load_yaml_mapping

    data = load_yaml_mapping(PROFILE, label="execution profile")
    overlay_path = Path(overlay_key[0]) if overlay_key[0] else None
    if overlay_path is not None:
        overlay_data = load_yaml_mapping(overlay_path, label="profile overlay")
        data = merge_profile_mappings(data, overlay_data)
    try:
        profile = ProfileDocument.model_validate(data)
    except ValidationError as exc:
        extra = f" (overlay {overlay_path})" if overlay_path is not None else ""
        die(f"profile validation failed for {PROFILE}{extra}:\n{exc}")
    return profile.model_dump(mode="json", exclude_none=True)
