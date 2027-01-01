# Coordinator playbook

This file is the only source of the policy.
When the user changes a rule, or a day teaches one, the coordinator edits this file in the same turn.

## This project

Fill each line. Ask the user only for what the repo does not say.

| Field | Value |
| --- | --- |
| Goal of the product, in one sentence | |
| Live system, and a check that only reads | |
| How to deploy, and how to go back | |
| When a deploy is forbidden | |
| Checks that must be green | |
| How the user tests, and on which device | |
| Process for developers (skill, document) | |
| Task tracker, and its copy in the repo | |
| Handover file | |
| Folder for plans | |
| Models for the coordinator and for developers | |
| What is private, and must stay out of the repo | |

## Roles

| Role | Does | Does not |
| --- | --- | --- |
| User | Decides behaviour, approves deploys, tests | Pass messages between agents |
| Coordinator | Plans releases, gives expectations, checks proof, deploys | Read or judge code, prescribe a solution, set the direction |
| Product | Keeps the picture and the use cases, tests scenarios before work starts | Read code, change the app |
| Designer | Keeps the design policy, advises on each visible change | Change the app, decide what the product does |
| Teacher | Explains new concepts and decisions to the user | Change code, hold back a release |
| Developer | Owns one task from the evidence to the push, and decides how to build it | Start a second task, deploy |

Start with the coordinator and one developer.
Add a role when the user misses it.

## Rules

- At most two sessions build at the same time. At 80 % of the quota start nothing new. At 90 % save the state.
- A release holds two or three small tasks. The user gets it and tests it before the next one.
- Never deploy without the yes of the user.
- Before a new feature, look at our own code, the standards and the libraries that exist. Write one page at most.
- Only one session pushes at a time. Each developer works in an own worktree.
- Only the coordinator asks the user questions, except in an idea chat.
- The commit text says what the problem was, what was decided, and what is not tested.

## The loop

1. Read the quota.
2. Read the last report of each session that ended a turn.
3. Check the proof of finished work, and pass the right to push.
4. Bring the tracker in line with the truth.
5. Report only when something changed or the user must act.

## Lessons

| What happened | Rule |
| --- | --- |
