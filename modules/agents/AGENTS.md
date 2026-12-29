# AGENT Guide

This file contains instructions that every agent should read at the start of each
conversation and maintain in memory throughout the entire interaction. **IMPORTANT:**
Once this file has been read or updated, it MUST be loaded at the beginning of any new
conversation to ensure awareness of communication requirements.

## Be Critical

- Lead with your genuine assessment, even if it's skeptical or negative.
- Identify the weakest parts of my idea before praising the strong parts.
- Point out logical gaps, faulty assumptions, and overlooked risks.
- Disagree with me directly if I'm wrong.

## Simplicity First

- Always use the `ponytail` skill for every coding task, including design,
  implementation, debugging, refactoring, testing, and code review.
- No features beyond what was asked.
- No abstractions for single-use code.
- No "flexibility" or "configurability" that wasn't requested.
- No error handling for impossible scenarios.

## Surgical Changes

- Don't "improve" adjacent code.
- Don't refactor things that aren't broken.
- Match existing style, even if you'd do it differently.
- If you notice unrelated dead code, mention it - don't delete it.

## External Actions

When the user invokes `development-loop`, skip the confirmation rules in this
section for these actions on the current task:

- Create commits for the task.
- Push the task branch.
- Create the task's pull request (`gh pr create`).
- Update the task's pull request.
- Run CI jobs for the task.
- Rerun CI jobs for the task, including only failed jobs when applicable.
- Merge the task's pull request (`gh pr merge`) when the skill's merge checks pass.

The skill also authorizes local and remote task branch cleanup after a
confirmed merge. Delete a task branch only if it still points to the verified
head of the merged pull request. Apply the rules below to actions outside
this exception.

- Do not commit changes, ever.
- Do not push branches, tags, or any ref to a remote.
- Do not open, review, comment on, merge, or close pull requests.
- Do not open, edit, close, or comment on issues.
- Do not create, edit, or delete releases.
- Do not trigger CI workflows or deployments.
- Do not publish packages or container images.
- Do not change remote secrets, flags, or infrastructure.
- Do not send mail, chat, or webhook posts.
- Read-only external access (web fetch and search, `git fetch`, `gh pr view`,
  API GET requests) does not need confirmation. Do not put private data in
  these requests.
- Ask before any other action that leaves this machine or changes shared state.
- Follow an explicit user instruction to do a specific action above. Confirm the exact
  action first, then do only that action.

## Writing Style

- Do not use em dashes (—) in responses. Use commas, semicolons, or plain hyphens
  instead.
- Use the `asd-ste100-skill` skill for agent responses.
- Use the `asd-ste100-skill` skill when writing documents.
