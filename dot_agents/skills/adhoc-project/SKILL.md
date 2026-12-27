---
name: adhoc-project
description: >-
  How to run an ad hoc project or experiment: a folder in ~/proj, a runme README
  that reruns the experiment, Babashka scripts, and small commits. Use when the
  user wants to try a tool, model, library or idea, build something from source,
  run a benchmark, or asks for a new project folder for an experiment.
license: personal
compatibility: all
metadata:
  audience: developer
---

# Ad hoc project

The goal is an experiment that the user can rerun later and read as a sequence of diffs.

## 1. One folder in `~/proj`

- Create `~/proj/<short-name>` and run `git init` before you write other files.
- Keep all project files in this folder.
- Add downloads, clones, build output and logs to `.gitignore`.
  The README steps must create them again.

## 2. A README that runs with runme

`README.md` is the documentation and the entry point.
[runme](https://runme.dev) runs its code cells by name.

- Say what the experiment is and why it exists.
- List the prerequisites.
- Give each step one named cell, with one or two sentences that say what it does.
- Add a `setup` cell that runs all setup steps in sequence.
- Add a cell that proves the result, such as a smoke test or a benchmark.
- Make each step safe to run again.
- Pin versions and commits, so that a later run gives the same result.
- Record results together with the conditions of the measurement.

A cell is one line that calls the script:

````markdown
### 1. Get the source

This step clones the source at a pinned commit.

```sh {"name":"fetch"}
bb scripts/main.clj fetch
```
````

Run each step through `runme run <name>`, not by hand.
A step that you ran only by hand is not tested.

## 3. Babashka, not Bash

- Put the logic in `scripts/<name>.clj`, with one command for each step.
- Start the file with `#!/usr/bin/env bb`.
- Use `babashka.process` to run commands and `babashka.fs` for files.
- Put settings in `config.edn`, not in the script.
- Use another language only when Babashka cannot do the work, such as numeric work on large arrays.
  Call that script from the Babashka script.

## 4. Small commits

The user reads the diffs to see what happens.

- Commit after each step that works, not at the end.
- Put one change in each commit: one step, one fix, or one result.
- Commit a failed attempt that taught something, then commit its fix.
- Say in the message what changed and why.
- When you patch external source, keep the patch as a file in `patches/`.
  Commit each change to it separately.
- Do not push or create a remote repo unless the user asks.

This skill is the user's approval for local commits in the project folder.

## Before you finish

1. Run `runme run setup` and the cell that proves the result.
2. Make sure that `git status` is clean.
3. Give the user the folder path, the commands to run, and the output of `git log --oneline`.
