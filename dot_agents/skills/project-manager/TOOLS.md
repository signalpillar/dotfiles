# What the role needs from a tool

Look for each ability in your own tool.
If it is missing, use the replacement, and say so to the user.

| Ability | Claude desktop app | If your tool does not have it |
| --- | --- | --- |
| Start a sub-chat that the user can open | `start_session` | The user opens a new chat and pastes your brief. Write each brief to a file. |
| Talk to a sub-chat | `SendMessage` with its session id | A file for each session in the plans folder, which both sides read |
| See who works, and read a report | `list_sessions`, `list_events`, and the note at the end of a turn | Each session writes its report at the end of its plan file |
| Know the quota | `get_usage` | Ask the user, and build one thing at a time |
| Run the check once an hour | A scheduled prompt in the session (`CronCreate`) | The user says "check", or the scheduler of your tool |
| Separate folders for developers | A git worktree for each session | `git worktree add` by hand |
| Task tracker | An artifact page with a database | The copy of the tasks in the repo: edit that file, one record for each task |
| Show a page to the user | Artifact, or the `lavish` skill | An HTML file that the user opens |
| Close a sub-chat | `archive_session` | Mark it as closed in the handover file |

## Choose the model

Use the strongest model for the coordinator and for talks about direction.
Use a cheaper one for developers with a clear brief.
The playbook names the models of the project.
If your tool has other models, keep this split and write the new names into the playbook.
