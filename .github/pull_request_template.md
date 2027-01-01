<!--
Use this body for the PR and for the commit message of a behaviour change.
Title: <area>: <one-line change>. Do not add a ticket key.
Source of the format: dot_agents/skills/share-with-team/SKILL.md, "Template: hybrid".
This repo is public. Do not write work names.
-->

### 1. Summary

<!-- One fact per sentence, each on its own line:
what the system did before, each result, then the boundary that remains. -->

### 2. Decision

<!-- **slug:** chosen approach. Not the rejected approach, because of the reason. -->

### 3. Where this sits

<!-- Name real systems. Mark the changed one. -->

```
A
|
v
B  <--- this PR
|
v
C  (unchanged)
```

This PR owns **B**. It does not own **C**.

### 4. Contract

<!-- A table of states, fields or errors. Delete this section when there is no such map. -->

### 5. Tests / limit

- Tests:
- Acceptance:
- Not in this PR:

## Merge Danger

**Door:** <!-- one-way or two-way -->

<!-- What a revert restores. What data the change writes, or "No data is written". -->

**Blast Radius:** <!-- the surface that changes, in a few words -->

<!-- Who sees a difference, and who does not. -->
